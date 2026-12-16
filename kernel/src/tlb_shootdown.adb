with Interfaces; use Interfaces;
with System.Machine_Code; use System.Machine_Code;
with IPI;
with PerCPUData;
with Spinlocks;
with Time;
with TLB_Context;
with x86;
with VMX_Run;

package body TLB_Shootdown is
    use TLB_Reclamation;
    type Epoch_Array is array (CPU_Index) of Epoch with Atomic_Components;
    type Online_Array is array (CPU_Index) of Boolean with Atomic_Components;
    Requested : Epoch_Array := (others => 0);
    Completed : Epoch_Array := (others => 0);
    Online : Online_Array := (others => False);
    Round : State := Initial_State;
    Round_Lock : Spinlocks.Spinlock;
    -- The round counters (the spec). Written only under Round_Lock.
    Begun_Count : Unsigned_64 := 0 with Atomic;
    Completed_Count : Unsigned_64 := 0 with Atomic;

    Max_Invlpg_Pages : constant Natural := 32;
    -- Current round's optional invlpg range (0 => full Flush_All). Written
    -- under Round_Lock before publishing Requested(CPU) and immutable until
    -- every target acknowledges.
    Round_Base  : Unsigned_64 := 0 with Atomic;
    Round_Pages : Natural := 0 with Atomic;

    function Rounds_Begun return Unsigned_64 is (Begun_Count);
    function Rounds_Completed return Unsigned_64 is (Completed_Count);
    Shootdown_Failure : exception;

    procedure Flush_Local (Base : Unsigned_64; Pages : Natural) is
    begin
        if Base /= 0 and then Pages in 1 .. Max_Invlpg_Pages then
            for I in 0 .. Pages - 1 loop
                TLB_Context.Flush_Page (Base + Unsigned_64 (I) * 4096);
            end loop;
        else
            TLB_Context.Flush_All;
        end if;
    end Flush_Local;

    procedure Register_CPU (CPU : CPU_Index) is
    begin
        -- Registration occurs once during boot, before this CPU runs tasks.
        TLB_Context.Flush_All;
        Online (CPU) := True;
    end Register_CPU;

    function This_CPU_Online return Boolean is
      (Online (PerCPUData.getCPUNumber));

    procedure Service (CPU : CPU_Index) is
        Required : constant Epoch := Requested (CPU);
    begin
        VMX_Run.Service_EPT_Flush (Natural (CPU));
        if Completed (CPU) /= Required then
            -- Memory clobber on the flush keeps the acknowledgement after it.
            -- Global rounds publish Round_Base = 0 (Flush_All); targeted
            -- small-range non-PCID rounds may publish 1..32 pages for invlpg.
            declare
                Pages : constant Natural := Round_Pages;
                Base  : constant Unsigned_64 := Round_Base;
            begin
                Flush_Local (Base, Pages);
            end;
            Completed (CPU) := Required;
        end if;
    end Service;

    procedure Invalidate_All is
        Targets : CPU_Set;
        Seen : Acknowledgments;
        OK : Boolean;
        Self : CPU_Index;
        Started : Unsigned_64;
        Timeout_Ticks : Unsigned_64;
    begin
        -- The lock also orders all preceding PTE writes before request
        -- publication. Spinlock waiters service requests without taking locks.
        Spinlocks.enterCriticalSection (Round_Lock);
        Self := PerCPUData.getCPUNumber;
        for CPU in CPU_Index loop
            Targets (CPU) := Online (CPU);
        end loop;
        if not Targets (Self) then
            raise Shootdown_Failure with "TLB requester is not online";
        end if;
        Round_Base := 0;
        Round_Pages := 0;
        Begin_Round (Round, Targets, OK);
        if not OK then
            raise Shootdown_Failure with "TLB epoch exhausted or round still active";
        end if;
        -- Before any CPU can see this round's request (an Atomic store is
        -- ordered before the later stores on x86).
        Begun_Count := Begun_Count + 1;
        for CPU in CPU_Index loop
            if Targets (CPU) then
                Requested (CPU) := Ticket (Round);
            end if;
        end loop;
        Service (Self);
        -- Shorthand broadcast does not assume APIC IDs equal logical CPU IDs.
        IPI.broadcastReschedule;
        Started := x86.rdtsc;
        Timeout_Ticks := Time.tscPerDuration * (5 * Time.Seconds);
        loop
            for CPU in CPU_Index loop
                Seen (CPU) := Completed (CPU);
            end loop;
            Observe (Round, Seen);
            Take_Completion (Round, OK);
            if OK then
                -- Every target acknowledged: this round (number Begun_Count)
                -- is complete. Atomic stores are release on x86.
                Completed_Count := Begun_Count;
            end if;
            exit when OK;
            if x86.rdtsc - Started > Timeout_Ticks then
                -- Do not release pins, reuse slots, or free backing storage.
                raise Shootdown_Failure with "TLB acknowledgment timeout; reclamation refused";
            end if;
            Service (Self);
            Asm ("pause", Volatile => True);
        end loop;
        Spinlocks.exitCriticalSection (Round_Lock);
    end Invalidate_All;

    procedure Invalidate_Address_Space
      (Root       : Interfaces.Unsigned_64;
       Base       : Interfaces.Unsigned_64 := 0;
       Page_Count : Natural := 0)
    is
        Use_Base  : Unsigned_64 := 0;
        Use_Pages : Natural := 0;
        Targets   : CPU_Set := (others => False);
        Seen      : Acknowledgments;
        OK        : Boolean;
        Self      : CPU_Index;
        Need_Self : Boolean;
        Any_Remote : Boolean := False;
        Was_Enabled : Boolean;
        Started   : Unsigned_64;
        Timeout_Ticks : Unsigned_64;
    begin
        if TLB_Context.Enabled or else Root = 0 then
            Invalidate_All;
            return;
        end if;
        if Base /= 0 and then Page_Count in 1 .. Max_Invlpg_Pages
          and then Base <= Unsigned_64'Last - Unsigned_64 (Page_Count) * 4096
        then
            Use_Base := Base;
            Use_Pages := Page_Count;
        end if;

        -- Fast path: disable interrupts briefly so Self cannot migrate while
        -- checking active CPUs and performing a local-only flush. mfence
        -- orders all preceding PTE edits before reading Pending_Root / Active_Root.
        Was_Enabled := x86.getFlags.interrupt;
        if Was_Enabled then
            x86.cli;
        end if;
        Asm ("mfence", Volatile => True, Clobber => "memory");
        Self := PerCPUData.getCPUNumber;
        if not Online (Self) then
            Flush_Local (Use_Base, Use_Pages);
            if Was_Enabled then
                x86.sti;
            end if;
            return;
        end if;
        Need_Self := TLB_Context.CPU_May_Hold_Root (Self, Root);
        for CPU in CPU_Index loop
            if CPU /= Self and then Online (CPU)
              and then TLB_Context.CPU_May_Hold_Root (CPU, Root)
            then
                Any_Remote := True;
                exit;
            end if;
        end loop;
        if not Any_Remote then
            if Need_Self then
                Flush_Local (Use_Base, Use_Pages);
            end if;
            if Was_Enabled then
                x86.sti;
            end if;
            return;
        end if;
        if Was_Enabled then
            x86.sti;
        end if;

        -- Slow path: at least one remote CPU holds (or is entering) Root.
        Spinlocks.enterCriticalSection (Round_Lock);
        Self := PerCPUData.getCPUNumber;
        if not Online (Self) then
            raise Shootdown_Failure with "TLB requester is not online";
        end if;
        Any_Remote := False;
        for CPU in CPU_Index loop
            Targets (CPU) := Online (CPU)
              and then TLB_Context.CPU_May_Hold_Root (CPU, Root);
            if Targets (CPU) and then CPU /= Self then
                Any_Remote := True;
            end if;
        end loop;
        if not Any_Remote then
            if Targets (Self) then
                Flush_Local (Use_Base, Use_Pages);
            end if;
            Spinlocks.exitCriticalSection (Round_Lock);
            return;
        end if;

        Round_Base := Use_Base;
        Round_Pages := Use_Pages;
        Begin_Round (Round, Targets, OK);
        if not OK then
            raise Shootdown_Failure with "TLB epoch exhausted or round still active";
        end if;
        for CPU in CPU_Index loop
            if Targets (CPU) then
                Requested (CPU) := Ticket (Round);
            end if;
        end loop;
        if Targets (Self) then
            Service (Self);
        end if;
        for CPU in CPU_Index loop
            if Targets (CPU) and then CPU /= Self then
                IPI.sendReschedule (CPU);
            end if;
        end loop;
        Started := x86.rdtsc;
        Timeout_Ticks := Time.tscPerDuration * (5 * Time.Seconds);
        loop
            for CPU in CPU_Index loop
                Seen (CPU) := Completed (CPU);
            end loop;
            Observe (Round, Seen);
            Take_Completion (Round, OK);
            exit when OK;
            if x86.rdtsc - Started > Timeout_Ticks then
                raise Shootdown_Failure with "TLB acknowledgment timeout; reclamation refused";
            end if;
            Service (Self);
            Asm ("pause", Volatile => True);
        end loop;
        Round_Base := 0;
        Round_Pages := 0;
        Spinlocks.exitCriticalSection (Round_Lock);
    end Invalidate_Address_Space;
end TLB_Shootdown;
