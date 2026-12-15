-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Hardware-broadcast AArch64 SMP TLB Shootdown (tlbi *is + dsb ish)
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System.Machine_Code; use System.Machine_Code;
with PerCPUData;
with Spinlocks;
with TLB_Context;

package body TLB_Shootdown is
    use TLB_Reclamation;

    type Online_Array is array (CPU_Index) of Boolean with Atomic_Components;
    Online          : Online_Array := [others => False];
    Round_Lock      : Spinlocks.Spinlock;
    Begun_Count     : Unsigned_64 := 0 with Atomic;
    Completed_Count : Unsigned_64 := 0 with Atomic;

    Max_VA_Pages : constant Natural := 32;

    function Rounds_Begun return Unsigned_64 is (Begun_Count);
    function Rounds_Completed return Unsigned_64 is (Completed_Count);

    procedure Hardware_Broadcast_All with Inline is
    begin
        Asm ("dsb ishst" & ASCII.LF & ASCII.HT &
             "tlbi vmalle1is" & ASCII.LF & ASCII.HT &
             "dsb ish" & ASCII.LF & ASCII.HT &
             "isb",
             Volatile => True,
             Clobber  => "memory");
    end Hardware_Broadcast_All;

    procedure Hardware_Broadcast_Page (Virtual : Unsigned_64) with Inline is
        VA_Page : constant Unsigned_64 :=
            Shift_Right (Virtual, 12) and 16#0000_0FFF_FFFF_FFFF#;
    begin
        Asm ("tlbi vaae1is, %0",
             Inputs   => Unsigned_64'Asm_Input ("r", VA_Page),
             Volatile => True,
             Clobber  => "memory");
    end Hardware_Broadcast_Page;

    procedure Register_CPU (CPU : CPU_Index) is
    begin
        TLB_Context.Flush_All;
        Online (CPU) := True;
    end Register_CPU;

    function This_CPU_Online return Boolean is
        TPIDR : Unsigned_64;
    begin
        Asm ("mrs %0, tpidr_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", TPIDR),
             Volatile => True);
        if TPIDR = 0 then
            return False;
        end if;
        return Online (PerCPUData.getCPUNumber);
    end This_CPU_Online;

    procedure Service (CPU : CPU_Index) is
        pragma Unreferenced (CPU);
    begin
        -- AArch64 inner-shareable TLBIs broadcast in hardware; no IPI service needed.
        null;
    end Service;

    procedure Invalidate_All is
    begin
        Spinlocks.enterCriticalSection (Round_Lock);
        Begun_Count := Begun_Count + 1;
        Hardware_Broadcast_All;
        Completed_Count := Begun_Count;
        Spinlocks.exitCriticalSection (Round_Lock);
    end Invalidate_All;

    procedure Invalidate_Address_Space
      (Root       : Interfaces.Unsigned_64;
       Base       : Interfaces.Unsigned_64 := 0;
       Page_Count : Natural := 0)
    is
    begin
        if Root = 0 then
            Invalidate_All;
            return;
        end if;

        if Base /= 0 and then Page_Count in 1 .. Max_VA_Pages
          and then Base <= Unsigned_64'Last - Unsigned_64 (Page_Count) * 4096
        then
            Asm ("dsb ishst", Volatile => True, Clobber => "memory");
            for I in 0 .. Page_Count - 1 loop
                Hardware_Broadcast_Page (Base + Unsigned_64 (I) * 4096);
            end loop;
            Asm ("dsb ish" & ASCII.LF & ASCII.HT & "isb",
                 Volatile => True,
                 Clobber  => "memory");
        else
            Hardware_Broadcast_All;
        end if;
    end Invalidate_Address_Space;

end TLB_Shootdown;
