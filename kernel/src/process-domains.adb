-------------------------------------------------------------------------------
--  CuBit OS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Kernel Trust Domains runtime implementation (CTX-001).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capability_ABI;
with Config;
with CPU_Topology;
with CPU_Topology.Boot;
with cpuid;
with Domain_ABI;
with Image_Shares;
with Image_Share_Policy;
with Process.Created_Endpoints;
with Process.Memory_Objects;
with Process.Notifications;
with Process_Capabilities;
with Process_Launch;
with Spinlocks;
with TLB_Context;
with x86;

package body Process.Domains is
   package Caps renames Capabilities;
   package DA   renames Domain_ABI;
   package DI   renames Domain_Identities;
   package TD   renames Trust_Domains;

   use type Caps.CapabilityType;
   use type DI.Domain_Identity;
   use type DI.Slot;
   use type DA.Create_Flags;
   use type Process_Launch.Launch_Phase;
   use type TD.Domain_Slot_Or_None;
   use type TD.Domain_State;
   use type TD.Create_Result;
   use type TD.Reclaim_Result;
   use type TD.Unfreeze_Result;
   use type TD.Endpoint_Kind;
   use type TD.Transfer_Result;
   use type TD.Domain_Epoch;

   --  64 KiB static buffer for software L1D cache-line eviction when CPUID
   --  lacks Intel IA32_FLUSH_CMD (e.g. AMD CPUs / KVM without L1D_FLUSH).
   type L1D_Evict_Buf is array (0 .. 1023) of Unsigned_64 with Volatile_Components;
   L1D_Scrub_Scratch : constant L1D_Evict_Buf := [others => 0] with Alignment => 64;

   procedure Do_Hardware_Scrub (Need_L1D : Boolean) is
      Sink : Unsigned_64 := 0 with Volatile;
   begin
      if cpuid.Has_IBPB then
         x86.wrmsr (x86.MSRs.PRED_CMD, x86.MSRs.PRED_CMD_FLAG_IBPB);
      end if;
      if cpuid.leaf7edx.hasMD_CLEAR then
         x86.verwScrub;
      end if;
      if Need_L1D then
         if cpuid.leaf7edx.hasL1DFLUSH then
            x86.wrmsr (x86.MSRs.FLUSH_CMD, x86.MSRs.L1D_FLUSH);
         else
            --  Touch one 64-byte cache line per step across 64 KiB (2x typical
            --  32 KiB L1D) to evict Shielded lines when hardware MSR is absent.
            for Pass in 1 .. 2 loop
               for Idx in 0 .. 127 loop
                  Sink := Sink xor L1D_Scrub_Scratch (Idx * 8);
               end loop;
            end loop;
         end if;
      end if;
      --  Drop all PCID TLB translations on this CPU across Shielded boundaries.
      TLB_Context.Flush_All;
   end Do_Hardware_Scrub;

   --  Check under Process.lock whether any live process still references slot S.
   function Has_Live_Processes_Locked (S : TD.Domain_Slot) return Boolean is
   begin
      for Pid in ProctabRange loop
         if not Process_Table.Is_Absent (Process_Table.Lookup (Pid))
           and then proctab (Pid).admitted
           and then proctab (Pid).domainSlot = S
         then
            return True;
         end if;
      end loop;
      return False;
   end Has_Live_Processes_Locked;

   domainLockName : aliased String := "domains";
   domainLock     : Spinlocks.Spinlock;
   domainTable    : TD.Domain_Table;

   --  Per-CPU Shielded Switch_Controller typestate & SMT core-scheduling state
   --  (all guarded by leaf domainLock).
   subtype CPU_Range is Natural range 0 .. Config.MAX_CPUS - 1;
   cpuSwitchStates   : array (CPU_Range) of TD.CPU_Switch_State :=
     [others => TD.Initial_Switch_State];
   cpuRunningDomains : array (CPU_Range) of TD.Domain_Slot_Or_None :=
     [others => TD.No_Domain_Slot];
   cpuSibling        : array (CPU_Range) of Integer := [others => -1];
   cpuWaitingSibling : array (CPU_Range) of Boolean := [others => False];
   smtSiblingCount   : Unsigned_8 := 0;
   shieldedScrubCount : Unsigned_64 := 0;
   shieldedL1DCount   : Unsigned_64 := 0;
   smtDeferCount      : Unsigned_32 := 0;

   procedure Setup (System_Shielded : Boolean := False) is
   begin
      Spinlocks.Initialize (domainLock, domainLockName'Access);
      TD.Init_Table (domainTable, System_Shielded => System_Shielded);
      cpuSwitchStates := [others => TD.Initial_Switch_State];
      cpuRunningDomains := [others => TD.No_Domain_Slot];
      cpuSibling := [others => -1];
      cpuWaitingSibling := [others => False];
      smtSiblingCount := 0;
      shieldedScrubCount := 0;
      shieldedL1DCount := 0;
      smtDeferCount := 0;
   end Setup;

   procedure Refresh_SMT_Topology is
      Total : constant Natural :=
        Natural'Min (Natural (CPU_Topology.Count (CPU_Topology.Boot.CPUs)), Config.MAX_CPUS);
      Shift : constant Natural := cpuid.smtShift;
      Pairs : Unsigned_8 := 0;
   begin
      Spinlocks.enterCriticalSection (domainLock);
      cpuSibling := [others => -1];
      cpuWaitingSibling := [others => False];
      if Shift in 1 .. 7 and then Total > 1 then
         for I in 0 .. Total - 1 loop
            declare
               Core_I : constant Unsigned_8 :=
                 Shift_Right (CPU_Topology.Destination (CPU_Topology.Boot.CPUs, I), Shift);
            begin
               for J in 0 .. Total - 1 loop
                  if J /= I then
                     declare
                        Core_J : constant Unsigned_8 :=
                          Shift_Right (CPU_Topology.Destination (CPU_Topology.Boot.CPUs, J), Shift);
                     begin
                        if Core_I = Core_J then
                           cpuSibling (I) := J;
                           if I < J and then Pairs < Unsigned_8'Last then
                              Pairs := Pairs + 1;
                           end if;
                           exit;
                        end if;
                     end;
                  end if;
               end loop;
            end;
         end loop;
      end if;
      smtSiblingCount := Pairs;
      Spinlocks.exitCriticalSection (domainLock);
   end Refresh_SMT_Topology;

   function Can_Schedule_On_CPU (CPU : Natural; PID : ProcessID) return Boolean is
      Next_Slot : TD.Domain_Slot;
      Sib       : Integer;
      Sib_Dom   : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
      Allowed   : Boolean := True;
   begin
      if CPU > CPU_Range'Last or else PID = NO_PROCESS then
         return True;
      end if;
      Next_Slot := proctab (PID).domainSlot;
      Spinlocks.enterCriticalSection (domainLock);
      Sib := cpuSibling (CPU);
      if Sib >= 0 and then Sib <= CPU_Range'Last then
         Sib_Dom := cpuRunningDomains (Sib);
         Allowed := TD.Can_Coschedule_Siblings (domainTable, Next_Slot, Sib_Dom);
         if not Allowed then
            cpuWaitingSibling (CPU) := True;
            if smtDeferCount < Unsigned_32'Last then
               smtDeferCount := smtDeferCount + 1;
            end if;
         end if;
      end if;
      Spinlocks.exitCriticalSection (domainLock);
      return Allowed;
   end Can_Schedule_On_CPU;

   procedure Prepare_CPU_Switch
     (CPU          : Natural;
      Next_PID     : ProcessID;
      Wake_Sibling : out Integer)
   is
      Next_Slot  : TD.Domain_Slot;
      Prev_Slot  : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
      Prev_Shld  : Boolean := False;
      Next_Shld  : Boolean := False;
      Need_Scrub : Boolean := False;
      Need_L1D   : Boolean := False;
      Next_Act   : Boolean := False;
      Sib        : Integer := -1;
   begin
      Wake_Sibling := -1;
      if CPU > CPU_Range'Last or else Next_PID = NO_PROCESS then
         return;
      end if;
      Next_Slot := proctab (Next_PID).domainSlot;

      Spinlocks.enterCriticalSection (domainLock);
      Prev_Slot := TD.Current_Domain (cpuSwitchStates (CPU));
      Prev_Shld :=
        Prev_Slot /= TD.No_Domain_Slot
        and then domainTable.Domains (Prev_Slot).Shielded;
      Next_Act := domainTable.Domains (Next_Slot).State = TD.Active;
      Next_Shld := domainTable.Domains (Next_Slot).Shielded;
      if not Next_Act then
         --  Even if Next_Slot became Frozen/Revoking concurrently, scrub BEFORE
         --  releasing the core or waking an SMT sibling (SEC-027.6 H5).
         if Prev_Shld and then Prev_Slot /= Next_Slot then
            Need_Scrub := True;
            Need_L1D := True;
         end if;
         Spinlocks.exitCriticalSection (domainLock);
         if Need_Scrub then
            Do_Hardware_Scrub (Need_L1D => Need_L1D);
         end if;
         Spinlocks.enterCriticalSection (domainLock);
         if Need_Scrub then
            cpuSwitchStates (CPU) := TD.Initial_Switch_State;
            shieldedScrubCount := shieldedScrubCount + 1;
            if Need_L1D then
               shieldedL1DCount := shieldedL1DCount + 1;
            end if;
         end if;
         cpuRunningDomains (CPU) := TD.No_Domain_Slot;
         Sib := cpuSibling (CPU);
         if Prev_Shld and then Sib >= 0 and then Sib <= CPU_Range'Last
           and then cpuWaitingSibling (Sib)
         then
            cpuWaitingSibling (Sib) := False;
            Wake_Sibling := Sib;
         end if;
         Spinlocks.exitCriticalSection (domainLock);
         return;
      end if;

      if TD.Switch_In_Progress (cpuSwitchStates (CPU)) then
         cpuSwitchStates (CPU) := TD.Initial_Switch_State;
      end if;
      TD.Begin_Switch (domainTable, cpuSwitchStates (CPU), Next_Slot);
      Need_Scrub := not TD.Scrub_Satisfied (cpuSwitchStates (CPU));
      Need_L1D := not TD.L1D_Flush_Satisfied (cpuSwitchStates (CPU));
      Spinlocks.exitCriticalSection (domainLock);

      --  Execute CPU-local microarchitectural + TLB scrubs outside domainLock.
      if Need_Scrub then
         Do_Hardware_Scrub (Need_L1D => Need_L1D);
      end if;

      Spinlocks.enterCriticalSection (domainLock);
      if Need_Scrub and then TD.Switch_In_Progress (cpuSwitchStates (CPU)) then
         TD.Record_Scrub_Done (cpuSwitchStates (CPU), Did_L1D_Flush => Need_L1D);
         shieldedScrubCount := shieldedScrubCount + 1;
         if Need_L1D then
            shieldedL1DCount := shieldedL1DCount + 1;
         end if;
      end if;
      if TD.Switch_In_Progress (cpuSwitchStates (CPU)) then
         declare
            Pend    : constant TD.Domain_Slot_Or_None := TD.Pending_Next (cpuSwitchStates (CPU));
            Sib_Dom : TD.Domain_Slot_Or_None;
         begin
            Sib := cpuSibling (CPU);
            Sib_Dom :=
              (if Sib >= 0 and then Sib <= CPU_Range'Last
               then cpuRunningDomains (Sib)
               else TD.No_Domain_Slot);
            if Pend /= TD.No_Domain_Slot
              and then domainTable.Domains (Pend).State = TD.Active
              and then TD.Can_Coschedule_Siblings (domainTable, Pend, Sib_Dom)
              and then (not TD.Should_Scrub_Switch
                              (domainTable, TD.Current_Domain (cpuSwitchStates (CPU)), Pend)
                        or else TD.Scrub_Satisfied (cpuSwitchStates (CPU)))
              and then (not TD.Should_Flush_L1D
                              (domainTable, TD.Current_Domain (cpuSwitchStates (CPU)), Pend)
                        or else TD.L1D_Flush_Satisfied (cpuSwitchStates (CPU)))
            then
               TD.Commit_Switch (domainTable, cpuSwitchStates (CPU), Sib_Dom);
               cpuRunningDomains (CPU) := Pend;
            else
               --  Keep cpuRunningDomains(CPU) accurate (Next_Slot) and preserve
               --  sticky Current_Domain so no scrub or sibling check is lost.
               cpuRunningDomains (CPU) := Next_Slot;
            end if;
            if Prev_Shld and then not Next_Shld
              and then Sib >= 0 and then Sib <= CPU_Range'Last
              and then cpuWaitingSibling (Sib)
            then
               cpuWaitingSibling (Sib) := False;
               Wake_Sibling := Sib;
            end if;
         end;
      end if;
      Spinlocks.exitCriticalSection (domainLock);
   end Prepare_CPU_Switch;

   procedure Note_CPU_Idle (CPU : Natural; Wake_Sibling : out Integer) is
      Sib       : Integer;
      Prev_Slot : TD.Domain_Slot_Or_None;
      Prev_Shld : Boolean := False;
   begin
      Wake_Sibling := -1;
      if CPU > CPU_Range'Last then
         return;
      end if;
      Spinlocks.enterCriticalSection (domainLock);
      Prev_Slot := TD.Current_Domain (cpuSwitchStates (CPU));
      Prev_Shld :=
        Prev_Slot /= TD.No_Domain_Slot
        and then domainTable.Domains (Prev_Slot).Shielded;
      if Prev_Shld then
         --  SEC-027.6 (H5): Scrub microarchitectural + L1D + TLB state BEFORE
         --  clearing cpuRunningDomains or waking the SMT sibling!
         Spinlocks.exitCriticalSection (domainLock);
         Do_Hardware_Scrub (Need_L1D => True);
         Spinlocks.enterCriticalSection (domainLock);
         cpuSwitchStates (CPU) := TD.Initial_Switch_State;
         shieldedScrubCount := shieldedScrubCount + 1;
         shieldedL1DCount := shieldedL1DCount + 1;
      end if;
      cpuRunningDomains (CPU) := TD.No_Domain_Slot;
      Sib := cpuSibling (CPU);
      if Sib >= 0 and then Sib <= CPU_Range'Last and then cpuWaitingSibling (Sib) then
         cpuWaitingSibling (Sib) := False;
         Wake_Sibling := Sib;
      end if;
      Spinlocks.exitCriticalSection (domainLock);
   end Note_CPU_Idle;

   function Identity_Of (PID : ProcessID) return DI.Domain_Identity is
   begin
      if PID = NO_PROCESS then
         return DI.No_Domain;
      end if;
      return proctab (PID).domainId;
   end Identity_Of;

   function Slot_Of (PID : ProcessID) return TD.Domain_Slot is
   begin
      if PID = NO_PROCESS then
         return TD.System_Domain_Slot;
      end if;
      return proctab (PID).domainSlot;
   end Slot_Of;

   function Current_Epoch (S : TD.Domain_Slot) return TD.Domain_Epoch is
      E : TD.Domain_Epoch;
   begin
      Spinlocks.enterCriticalSection (domainLock);
      E := domainTable.Domains (S).Epoch;
      Spinlocks.exitCriticalSection (domainLock);
      return E;
   end Current_Epoch;

   function Is_Shielded (PID : ProcessID) return Boolean is
      Slot : TD.Domain_Slot;
      Shld : Boolean;
   begin
      if PID = NO_PROCESS then
         return False;
      end if;
      Slot := proctab (PID).domainSlot;
      Spinlocks.enterCriticalSection (domainLock);
      Shld := domainTable.Domains (Slot).Shielded;
      Spinlocks.exitCriticalSection (domainLock);
      return Shld;
   end Is_Shielded;

   function Is_Domain_Live
     (S : TD.Domain_Slot;
      E : TD.Domain_Epoch) return Boolean
   is
      Live : Boolean;
   begin
      Spinlocks.enterCriticalSection (domainLock);
      Live :=
        domainTable.Domains (S).State in TD.Active | TD.Frozen
        and then domainTable.Domains (S).Epoch = E;
      Spinlocks.exitCriticalSection (domainLock);
      return Live;
   end Is_Domain_Live;

   function Is_Frozen (S : TD.Domain_Slot) return Boolean is
      F : Boolean;
   begin
      Spinlocks.enterCriticalSection (domainLock);
      F := domainTable.Domains (S).State = TD.Frozen;
      Spinlocks.exitCriticalSection (domainLock);
      return F;
   end Is_Frozen;

   function Can_Call_Endpoint
     (Caller_Slot     : TD.Domain_Slot;
      Ep_Owner        : TD.Domain_Slot;
      Ep_Epoch        : TD.Domain_Epoch;
      Ep_Kind         : TD.Endpoint_Kind;
      Ep_Bridge_Peer  : TD.Domain_Slot_Or_None;
      Ep_Bridge_Epoch : TD.Domain_Epoch := 1) return Boolean
   is
      Ep : constant TD.Endpoint_Descriptor :=
        (Owner_Domain      => Ep_Owner,
         Owner_Epoch       => Ep_Epoch,
         Kind              => Ep_Kind,
         Bridge_Peer       => Ep_Bridge_Peer,
         Bridge_Peer_Epoch => Ep_Bridge_Epoch);
      Allowed : Boolean;
   begin
      Spinlocks.enterCriticalSection (domainLock);
      Allowed := TD.Can_Call_Endpoint (domainTable, Caller_Slot, Ep);
      Spinlocks.exitCriticalSection (domainLock);
      return Allowed;
   end Can_Call_Endpoint;

   function Can_Transfer_Endpoint
     (Sender_Slot     : TD.Domain_Slot;
      Receiver_Slot   : TD.Domain_Slot;
      Ep_Owner        : TD.Domain_Slot;
      Ep_Epoch        : TD.Domain_Epoch;
      Ep_Kind         : TD.Endpoint_Kind;
      Ep_Bridge_Peer  : TD.Domain_Slot_Or_None;
      Ep_Bridge_Epoch : TD.Domain_Epoch := 1) return Boolean
   is
      Ep : constant TD.Endpoint_Descriptor :=
        (Owner_Domain      => Ep_Owner,
         Owner_Epoch       => Ep_Epoch,
         Kind              => Ep_Kind,
         Bridge_Peer       => Ep_Bridge_Peer,
         Bridge_Peer_Epoch => Ep_Bridge_Epoch);
      Allowed : Boolean;
   begin
      if Sender_Slot = Receiver_Slot then
         return True;
      end if;
      Spinlocks.enterCriticalSection (domainLock);
      Allowed :=
        domainTable.Domains (Sender_Slot).State = TD.Active
        and then TD.Endpoint_Live (domainTable, Ep)
        and then domainTable.Domains (Receiver_Slot).State = TD.Active
        and then (Ep_Owner = Receiver_Slot
                  or else Ep_Kind = TD.Broker_Endpoint
                  or else (Ep_Kind = TD.Bridge_Endpoint
                           and then Ep_Bridge_Peer = Receiver_Slot
                           and then Ep_Bridge_Epoch = domainTable.Domains (Receiver_Slot).Epoch));
      Spinlocks.exitCriticalSection (domainLock);
      return Allowed;
   end Can_Transfer_Endpoint;

   procedure Check_Memory_Transfer
     (Sender_Slot      : TD.Domain_Slot;
      Receiver_Slot    : TD.Domain_Slot;
      Ep_Owner         : TD.Domain_Slot;
      Ep_Epoch         : TD.Domain_Epoch;
      Ep_Kind          : TD.Endpoint_Kind;
      Ep_Bridge_Peer   : TD.Domain_Slot_Or_None;
      Direction        : TD.Flow_Direction;
      Mode             : TD.Cap_Transfer_Mode;
      Mem_Owner        : TD.Domain_Slot;
      Mem_Epoch        : TD.Domain_Epoch;
      Sealed_Export_RO : Boolean;
      Src_Rights       : Caps.CapabilityRights;
      Requested_Rights : Caps.CapabilityRights;
      Effective_Rights : out Caps.CapabilityRights;
      Result           : out TD.Transfer_Result;
      Ep_Bridge_Epoch  : TD.Domain_Epoch := 1)
   is
      Ep : constant TD.Endpoint_Descriptor :=
        (Owner_Domain      => Ep_Owner,
         Owner_Epoch       => Ep_Epoch,
         Kind              => Ep_Kind,
         Bridge_Peer       => Ep_Bridge_Peer,
         Bridge_Peer_Epoch => Ep_Bridge_Epoch);
      Src : constant TD.Memory_Cap :=
        (Valid            => True,
         Owner_Domain     => Mem_Owner,
         Owner_Epoch      => Mem_Epoch,
         Sealed_Export_RO => Sealed_Export_RO,
         Rights           => Src_Rights);
      Dst : TD.Memory_Cap;
   begin
      Effective_Rights := Caps.NO_RIGHTS;
      if not TD.Membrane_Cap_Valid (Src, Sender_Slot) then
         Result := TD.Third_Domain_Smuggle;
         return;
      end if;
      Spinlocks.enterCriticalSection (domainLock);
      TD.Transfer_Memory_Cap
        (T               => domainTable,
         Sender_Domain   => Sender_Slot,
         Receiver_Domain => Receiver_Slot,
         Ep              => Ep,
         Direction       => Direction,
         Mode            => Mode,
         Src             => Src,
         Requested       => Requested_Rights,
         Dst             => Dst,
         Result          => Result);
      Spinlocks.exitCriticalSection (domainLock);
      if Result = TD.Transferred then
         Effective_Rights := Dst.Rights;
      end if;
   end Check_Memory_Transfer;

   --  Resolve an external Domain_Identity word under domainLock.
   procedure Resolve_Locked
     (Word  : Unsigned_64;
      Slot  : out TD.Domain_Slot_Or_None;
      Found : out Boolean)
   is
      Id : constant DI.Domain_Identity := DI.From_Word (Word);
      S  : constant DI.Slot := DI.Slot_Of (Id);
   begin
      Slot := TD.No_Domain_Slot;
      Found := False;
      if Id = DI.No_Domain
        or else S < DI.Slot (TD.Domain_Slot'First)
        or else S > DI.Slot (TD.Domain_Slot'Last)
      then
         return;
      end if;
      declare
         Idx : constant TD.Domain_Slot := TD.Domain_Slot (S);
      begin
         if domainTable.Domains (Idx).State /= TD.Unused
           and then domainTable.Domains (Idx).Identity = Id
         then
            Slot := Idx;
            Found := True;
         end if;
      end;
   end Resolve_Locked;

   function To_Wire_State (S : TD.Domain_State) return DA.Wire_Domain_State is
     (case S is
         when TD.Unused   => DA.State_Unused,
         when TD.Active   => DA.State_Active,
         when TD.Frozen   => DA.State_Frozen,
         when TD.Revoking => DA.State_Revoking,
         when TD.Dead     => DA.State_Dead);

   procedure Call
     (Caller  : ProcessID;
      Cap     : Caps.Capability;
      Request : Message;
      Reply   : out Message)
   is
      procedure Answer
        (O  : DA.Outcome;
         W1 : Unsigned_64 := 0;
         W2 : Unsigned_64 := 0;
         W3 : Unsigned_64 := 0)
      is
      begin
         Reply :=
           (tag          => (label    => Request.tag.label,
                             length   => 4,
                             protocol => 0,
                             ipc      => Capability_ABI.No_IPC_Flags,
                             reserved => 0),
            authorityTag => 0,
            words        => [DA.Outcome_Word (O), W1, W2, W3],
            senderDomain => DI.System_Domain);
      end Answer;
   begin
      case Request.tag.label is
         when DA.Create_Label =>
            if not Cap.rights (Caps.RIGHT_WRITE) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Parent_Word : constant Unsigned_64 := Request.words (0);
               Flags       : constant DA.Create_Flags := DA.Create_Flags (Request.words (1));
               Shielded    : constant Boolean := (Flags and DA.Flag_Shielded) /= 0;
               Parent_Slot : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Found       : Boolean := True;
               Free_Slot   : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Res         : TD.Create_Result := TD.Slot_Busy;
               New_Id      : DI.Domain_Identity := DI.No_Domain;
            begin
               if (Flags and not DA.Flag_Shielded) /= 0 then
                  Answer (DA.Invalid_Target);
                  return;
               end if;
               Spinlocks.enterCriticalSection (domainLock);
               if Parent_Word /= 0 then
                  Resolve_Locked (Parent_Word, Parent_Slot, Found);
               end if;
               if Found then
                  for S in TD.Domain_Slot'First + 1 .. TD.Domain_Slot'Last loop
                     if domainTable.Domains (S).State = TD.Unused then
                        Free_Slot := S;
                        exit;
                     end if;
                  end loop;
                  --  TD-8 + SEC-027.6 (C10): If no Unused slot remains, reclaim
                  --  Dead leaf slots bottom-up ONLY when zero live processes
                  --  remain bound to that slot (strict lock order: Process.lock
                  --  before leaf domainLock).
                  if Free_Slot = TD.No_Domain_Slot then
                     Spinlocks.exitCriticalSection (domainLock);
                     Spinlocks.enterCriticalSection (lock);
                     Spinlocks.enterCriticalSection (domainLock);
                     if Parent_Word /= 0 then
                        Resolve_Locked (Parent_Word, Parent_Slot, Found);
                     end if;
                     if Found then
                        for Pass in 1 .. TD.Max_Depth + 1 loop
                           declare
                              Rec_Res : TD.Reclaim_Result;
                           begin
                              for S in TD.Domain_Slot'First + 1 .. TD.Domain_Slot'Last loop
                                 if domainTable.Domains (S).State = TD.Dead
                                   and then not Has_Live_Processes_Locked (S)
                                 then
                                    TD.Reclaim_Dead_Slot (domainTable, S, Rec_Res);
                                    if Rec_Res = TD.Reclaimed and then Free_Slot = TD.No_Domain_Slot then
                                       Free_Slot := S;
                                    end if;
                                 end if;
                              end loop;
                           end;
                           exit when Free_Slot /= TD.No_Domain_Slot;
                        end loop;
                        if Free_Slot /= TD.No_Domain_Slot then
                           TD.Create_Domain
                             (T           => domainTable,
                              Target_Slot => Free_Slot,
                              Parent      => Parent_Slot,
                              Shielded    => Shielded,
                              Result      => Res,
                              Id          => New_Id);
                        end if;
                     end if;
                     Spinlocks.exitCriticalSection (domainLock);
                     Spinlocks.exitCriticalSection (lock);
                  else
                     TD.Create_Domain
                       (T           => domainTable,
                        Target_Slot => Free_Slot,
                        Parent      => Parent_Slot,
                        Shielded    => Shielded,
                        Result      => Res,
                        Id          => New_Id);
                     Spinlocks.exitCriticalSection (domainLock);
                  end if;
               else
                  Spinlocks.exitCriticalSection (domainLock);
               end if;

               if not Found then
                  Answer (DA.Parent_Invalid);
               elsif Free_Slot = TD.No_Domain_Slot then
                  Answer (DA.Domain_Full);
               else
                  case Res is
                     when TD.Created              => Answer (DA.Done, DI.To_Word (New_Id));
                     when TD.Slot_Busy            => Answer (DA.Domain_Full);
                     when TD.Parent_Invalid       => Answer (DA.Parent_Invalid);
                     when TD.Depth_Exceeded       => Answer (DA.Depth_Exceeded);
                     when TD.Shield_Downgrade     => Answer (DA.Shield_Downgrade);
                     when TD.Generation_Exhausted => Answer (DA.Generation_Exhausted);
                  end case;
               end if;
            end;

         when DA.Bind_Process_Label =>
            if not Cap.rights (Caps.RIGHT_WRITE) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Proc_Handle : constant Unsigned_64 := Request.words (0);
               Dom_Word    : constant Unsigned_64 := Request.words (1);
               Found_Cap   : Process_Capabilities.Found;
               Target_PID  : ProcessID := NO_PROCESS;
               Target_Gen  : Caps.Generation := 0;
               Target_Slot : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Dom_Found   : Boolean := False;
               Dom_Active  : Boolean := False;
               Dom_Epoch   : TD.Domain_Epoch := 1;
               Dom_Id      : DI.Domain_Identity := DI.No_Domain;
               Bound       : Boolean := False;
               Started     : Boolean := False;
            begin
               Spinlocks.enterCriticalSection (tableLock (Caller));
               Found_Cap := Process_Capabilities.Find_Any (proctab (Caller).caps, Proc_Handle);
               Spinlocks.exitCriticalSection (tableLock (Caller));
               if not Found_Cap.OK
                 or else Found_Cap.Cap.capType /= Caps.CAP_PROCESS
                 or else not Found_Cap.Cap.rights (Caps.RIGHT_WRITE)
                 or else Found_Cap.Cap.object.ref = 0
                 or else Found_Cap.Cap.object.ref > Unsigned_64 (ProcessID'Last)
               then
                  Answer (DA.Invalid_Target);
                  return;
               end if;
               Target_PID := ProcessID (Found_Cap.Cap.object.ref);
               Target_Gen := Found_Cap.Cap.gen;

               --  Acquire Process.lock before leaf domainLock to prevent
               --  concurrent Freeze/Revoke TOCTOU during process binding.
               declare
                  use type Image_Shares.Share;
                  Old_Share     : Image_Shares.Share := Image_Shares.No_Share;
                  New_Share     : Image_Shares.Share := Image_Shares.No_Share;
                  Retained_Old  : Boolean := False;
                  Dom_Shielded  : Boolean := False;
                  Rebind_OK     : Boolean := False;
                  Release_Old   : Image_Shares.Share := Image_Shares.No_Share;
                  Target_Scope  : Image_Share_Policy.Isolation_Scope :=
                    Image_Share_Policy.System_Scope;
               begin
                  Spinlocks.enterCriticalSection (lock);
                  Spinlocks.enterCriticalSection (domainLock);
                  Resolve_Locked (Dom_Word, Target_Slot, Dom_Found);
                  if Dom_Found and then Target_Slot /= TD.No_Domain_Slot then
                     Dom_Active := domainTable.Domains (Target_Slot).State = TD.Active;
                     Dom_Epoch := domainTable.Domains (Target_Slot).Epoch;
                     Dom_Id := domainTable.Domains (Target_Slot).Identity;
                     Dom_Shielded := domainTable.Domains (Target_Slot).Shielded;
                  end if;
                  Spinlocks.exitCriticalSection (domainLock);

                  if Dom_Found and then Dom_Active then
                     if isLive (Target_PID, Target_Gen) then
                        if proctab (Target_PID).launch /= Process_Launch.Unstarted then
                           Started := True;
                        elsif Target_Slot /= TD.System_Domain_Slot
                          and then proctab (Target_PID).imageShare /= Image_Shares.No_Share
                          and then not Image_Shares.Matches_Scope
                                         (proctab (Target_PID).imageShare,
                                          Image_Share_Policy.Isolation_Scope (DI.To_Word (Dom_Id)))
                        then
                           Old_Share := proctab (Target_PID).imageShare;
                           Image_Shares.Retain (Old_Share, Retained_Old);
                        else
                           proctab (Target_PID).domainSlot := Target_Slot;
                           proctab (Target_PID).domainId := Dom_Id;
                           Bound := True;
                        end if;
                     end if;
                  end if;
                  Spinlocks.exitCriticalSection (lock);

                  --  KERN-006 layer 2: isolate shared read-only code/rodata
                  --  frames per Trust Domain before the unstarted process
                  --  maps any PTEs, blocking cross-domain Flush+Reload.
                  if Retained_Old and then Old_Share /= Image_Shares.No_Share then
                     Target_Scope := Image_Share_Policy.Isolation_Scope (DI.To_Word (Dom_Id));
                     Image_Shares.Rebind_Scope (Old_Share, Target_Scope, New_Share, Rebind_OK);
                     Image_Shares.Release (Old_Share);

                     if not Rebind_OK and then Dom_Shielded then
                        Answer (DA.Policy_Conflict);
                        return;
                     end if;

                     Spinlocks.enterCriticalSection (lock);
                     Spinlocks.enterCriticalSection (domainLock);
                     Dom_Active :=
                       Target_Slot /= TD.No_Domain_Slot
                       and then domainTable.Domains (Target_Slot).State = TD.Active
                       and then domainTable.Domains (Target_Slot).Identity = Dom_Id
                       and then domainTable.Domains (Target_Slot).Epoch = Dom_Epoch;
                     Spinlocks.exitCriticalSection (domainLock);

                     if Dom_Active and then isLive (Target_PID, Target_Gen) then
                        if proctab (Target_PID).launch /= Process_Launch.Unstarted then
                           Started := True;
                        else
                           if Rebind_OK and then proctab (Target_PID).imageShare = Old_Share then
                              proctab (Target_PID).imageShare := New_Share;
                              Release_Old := Old_Share;
                              New_Share := Image_Shares.No_Share;
                           end if;
                           proctab (Target_PID).domainSlot := Target_Slot;
                           proctab (Target_PID).domainId := Dom_Id;
                           Bound := True;
                        end if;
                     end if;
                     Spinlocks.exitCriticalSection (lock);

                     if Release_Old /= Image_Shares.No_Share then
                        Image_Shares.Release (Release_Old);
                     end if;
                     if New_Share /= Image_Shares.No_Share then
                        Image_Shares.Release (New_Share);
                     end if;
                  end if;
               end;

               if not Dom_Found or else not Dom_Active then
                  Answer (DA.Invalid_Domain);
                  return;
               end if;

               if Started then
                  Answer (DA.Already_Started);
               elsif not Bound then
                  Answer (DA.Invalid_Target);
               else
                  Created_Endpoints.Rehome_Own_Endpoint
                    (Target_PID, Target_Slot, Dom_Epoch);
                  Answer (DA.Done, DI.To_Word (Dom_Id));
               end if;
            end;

         when DA.Freeze_Label =>
            if not Cap.rights (Caps.RIGHT_WRITE) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Target_Slot : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Found       : Boolean := False;
               Can_Freeze  : Boolean := False;
               Affected    : TD.Subtree_Mask := [others => False];
            begin
               Spinlocks.enterCriticalSection (domainLock);
               Resolve_Locked (Request.words (0), Target_Slot, Found);
               if Found
                 and then Target_Slot /= TD.No_Domain_Slot
                 and then Target_Slot /= TD.System_Domain_Slot
                 and then domainTable.Domains (Target_Slot).State in TD.Active | TD.Frozen
               then
                  Can_Freeze := True;
                  TD.Freeze_Subtree (domainTable, Target_Slot, Affected);
               end if;
               Spinlocks.exitCriticalSection (domainLock);

               if not Can_Freeze then
                  Answer (DA.Invalid_Domain);
                  return;
               end if;
               freezeDomainProcesses (Affected);
               Answer (DA.Done);
            end;

         when DA.Unfreeze_Label =>
            if not Cap.rights (Caps.RIGHT_WRITE) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Target_Slot : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Found       : Boolean := False;
               Res         : TD.Unfreeze_Result := TD.Not_Frozen;
            begin
               Spinlocks.enterCriticalSection (domainLock);
               Resolve_Locked (Request.words (0), Target_Slot, Found);
               if Found and then Target_Slot /= TD.No_Domain_Slot then
                  TD.Unfreeze_Domain (domainTable, Target_Slot, Res);
               end if;
               Spinlocks.exitCriticalSection (domainLock);

               if not Found then
                  Answer (DA.Invalid_Domain);
               else
                  case Res is
                     when TD.Unfrozen =>
                        unfreezeDomainProcesses (Target_Slot);
                        Answer (DA.Done);
                     when TD.Not_Frozen =>
                        Answer (DA.Not_Frozen);
                     when TD.Parent_Not_Active =>
                        Answer (DA.Parent_Not_Active);
                  end case;
               end if;
            end;

         when DA.Revoke_Label =>
            if not Cap.rights (Caps.RIGHT_WRITE) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Target_Slot : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Found       : Boolean := False;
               Can_Revoke  : Boolean := False;
               Affected    : TD.Subtree_Mask := [others => False];
            begin
               Spinlocks.enterCriticalSection (domainLock);
               Resolve_Locked (Request.words (0), Target_Slot, Found);
               if Found
                 and then Target_Slot /= TD.No_Domain_Slot
                 and then Target_Slot /= TD.System_Domain_Slot
                 and then domainTable.Domains (Target_Slot).State in TD.Active | TD.Frozen
               then
                  Can_Revoke := True;
                  TD.Begin_Revoke_Subtree (domainTable, Target_Slot, Affected);
               end if;
               Spinlocks.exitCriticalSection (domainLock);

               if not Can_Revoke then
                  Answer (DA.Invalid_Domain);
                  return;
               end if;

               --  1. Invalidate & wake blocked callers on all endpoints owned
               --     by domains in Affected (and bridges targeting Affected).
               Created_Endpoints.Revoke_Domain_Endpoints (Affected);
               --  1b. Revoke notifications owned by domains in Affected.
               Notifications.Revoke_Domain_Notifications (Affected);
               --  2. Forcibly end every CAP_MEMORY owned by domains in
               --     Affected (overriding broker adoption!) and mark all
               --     attached mappings for swap/clear + TLB shootdown.
               Memory_Objects.End_Domain_Objects (Caller, Affected);
               --  3. Kill every live process in Affected.
               killDomainProcesses (Affected);
               --  4. Mark Revoking slots Dead and purge any idle cached shared
               --     images scoped to each revoked domain (one slot at a time
               --     to avoid putting a 1 KiB array on the 4 KiB kernel stack).
               for S in TD.Domain_Slot loop
                  if Affected (S) then
                     declare
                        Revoked_Id : DI.Domain_Identity := DI.No_Domain;
                     begin
                        Spinlocks.enterCriticalSection (domainLock);
                        if domainTable.Domains (S).State = TD.Revoking then
                           Revoked_Id := domainTable.Domains (S).Identity;
                           TD.Finish_Revoke (domainTable, S);
                        end if;
                        Spinlocks.exitCriticalSection (domainLock);
                        if Revoked_Id /= DI.No_Domain then
                           Image_Shares.Purge_Scope
                             (Image_Share_Policy.Isolation_Scope (DI.To_Word (Revoked_Id)));
                        end if;
                     end;
                  end if;
               end loop;
               Answer (DA.Done);
            end;

         when DA.Mark_Broker_Label | DA.Create_Bridge_Label =>
            if not Cap.rights (Caps.RIGHT_WRITE) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Ep_Handle : constant Unsigned_64 := Request.words (0);
               Peer_Word : constant Unsigned_64 := Request.words (1);
               Found_Cap : Process_Capabilities.Found;
               Peer_Slot  : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Peer_OK    : Boolean := True;
               Pol_Result : Created_Endpoints.Policy_Update_Result :=
                 Created_Endpoints.Policy_Invalid_Endpoint;
            begin
               Spinlocks.enterCriticalSection (tableLock (Caller));
               Found_Cap := Process_Capabilities.Find_Any (proctab (Caller).caps, Ep_Handle);
               Spinlocks.exitCriticalSection (tableLock (Caller));
               if not Found_Cap.OK
                 or else Found_Cap.Cap.capType not in Caps.CAP_ENDPOINT | Caps.CAP_ENDPOINT_RECV
               then
                  Answer (DA.Invalid_Endpoint);
                  return;
               end if;

               if Request.tag.label = DA.Create_Bridge_Label then
                  declare
                     Peer_Epoch : TD.Domain_Epoch := 1;
                  begin
                     Spinlocks.enterCriticalSection (domainLock);
                     Resolve_Locked (Peer_Word, Peer_Slot, Peer_OK);
                     if Peer_OK and then Peer_Slot /= TD.No_Domain_Slot then
                        Peer_OK := domainTable.Domains (Peer_Slot).State = TD.Active;
                        Peer_Epoch := domainTable.Domains (Peer_Slot).Epoch;
                     end if;
                     Spinlocks.exitCriticalSection (domainLock);
                     if not Peer_OK or else Peer_Slot = TD.No_Domain_Slot then
                        Answer (DA.Invalid_Domain);
                        return;
                     end if;
                     Created_Endpoints.Set_Domain_Policy
                       (Ep_Id             => Found_Cap.Cap.object.ref,
                        Ep_Gen            => Found_Cap.Cap.gen,
                        Kind              => TD.Bridge_Endpoint,
                        Bridge_Peer       => Peer_Slot,
                        Result            => Pol_Result,
                        Bridge_Peer_Epoch => Peer_Epoch);
                  end;
               else
                  Created_Endpoints.Set_Domain_Policy
                    (Ep_Id       => Found_Cap.Cap.object.ref,
                     Ep_Gen      => Found_Cap.Cap.gen,
                     Kind        => TD.Broker_Endpoint,
                     Bridge_Peer => TD.No_Domain_Slot,
                     Result      => Pol_Result);
               end if;

               case Pol_Result is
                  when Created_Endpoints.Policy_Updated =>
                     Answer (DA.Done);
                  when Created_Endpoints.Policy_Conflict =>
                     Answer (DA.Policy_Conflict);
                  when Created_Endpoints.Policy_Invalid_Endpoint =>
                     Answer (DA.Invalid_Endpoint);
               end case;
            end;

         when DA.Inspect_Label =>
            if not Cap.rights (Caps.RIGHT_READ) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Req_Word    : constant Unsigned_64 := Request.words (0);
               Target_Slot : TD.Domain_Slot_Or_None := TD.No_Domain_Slot;
               Found       : Boolean := False;
               Rec         : TD.Domain_Record;
               Parent_Id   : DI.Domain_Identity := DI.No_Domain;
            begin
               Spinlocks.enterCriticalSection (domainLock);
               if Req_Word = 0 then
                  Target_Slot := proctab (Caller).domainSlot;
                  Found := domainTable.Domains (Target_Slot).State /= TD.Unused;
               else
                  Resolve_Locked (Req_Word, Target_Slot, Found);
               end if;
               if Found and then Target_Slot /= TD.No_Domain_Slot then
                  Rec := domainTable.Domains (Target_Slot);
                  if Rec.Parent /= TD.No_Domain_Slot then
                     Parent_Id := domainTable.Domains (Rec.Parent).Identity;
                  end if;
               end if;
               Spinlocks.exitCriticalSection (domainLock);

               if not Found then
                  Answer (DA.Invalid_Domain);
               else
                  Answer
                    (DA.Done,
                     W1 => DI.To_Word (Rec.Identity),
                     W2 => DA.Pack_Inspect
                             ((State    => To_Wire_State (Rec.State),
                               Shielded => Rec.Shielded,
                               Depth    => DA.Wire_Depth (Rec.Depth),
                               Epoch    => DA.Domain_Epoch (Rec.Epoch))),
                     W3 => DI.To_Word (Parent_Id));
               end if;
            end;

         when DA.Stats_Label =>
            if not Cap.rights (Caps.RIGHT_READ) then
               Answer (DA.Not_Authorized);
               return;
            end if;
            declare
               Scrubs : Unsigned_64;
               L1Ds   : Unsigned_64;
               Pairs  : Unsigned_8;
               Defers : Unsigned_32;
            begin
               Spinlocks.enterCriticalSection (domainLock);
               Scrubs := shieldedScrubCount;
               L1Ds := shieldedL1DCount;
               Pairs := smtSiblingCount;
               Defers := smtDeferCount;
               Spinlocks.exitCriticalSection (domainLock);
               Answer
                 (DA.Done,
                  W1 => Scrubs,
                  W2 => L1Ds,
                  W3 => DA.Pack_Stats_Caps
                          ((Has_IBPB      => cpuid.Has_IBPB,
                            Has_MD_CLEAR  => cpuid.leaf7edx.hasMD_CLEAR,
                            Has_L1D_FLUSH => cpuid.leaf7edx.hasL1DFLUSH,
                            SMT_Siblings  => DA.SMT_Sibling_Count (Pairs),
                            SMT_Defers    => DA.SMT_Defer_Count (Defers))));
            end;

         when others =>
            Answer (DA.Invalid_Label);
      end case;
   end Call;

   procedure Ensure_Image_Scope (PID : ProcessID; OK : out Boolean) is
      use type Image_Shares.Share;
      Old_Share    : Image_Shares.Share := Image_Shares.No_Share;
      New_Share    : Image_Shares.Share := Image_Shares.No_Share;
      Release_Old  : Image_Shares.Share := Image_Shares.No_Share;
      Retained_Old : Boolean := False;
      Rebind_OK    : Boolean := False;
      Dom_Shielded : Boolean := False;
      Target_Scope : Image_Share_Policy.Isolation_Scope := Image_Share_Policy.System_Scope;
      Target_Gen   : Capabilities.Generation := 0;
      Dom_Id       : DI.Domain_Identity := DI.System_Domain;
      Dom_Slot     : TD.Domain_Slot := TD.System_Domain_Slot;
   begin
      OK := True;
      if PID = NO_PROCESS then
         return;
      end if;

      Spinlocks.enterCriticalSection (lock);
      if proctab (PID).admitted
        and then proctab (PID).launch = Process_Launch.Unstarted
        and then proctab (PID).imageShare /= Image_Shares.No_Share
      then
         Dom_Slot := proctab (PID).domainSlot;
         Dom_Id := proctab (PID).domainId;
         Target_Scope := (if Dom_Slot = TD.System_Domain_Slot
                          then Image_Share_Policy.System_Scope
                          else Image_Share_Policy.Isolation_Scope (DI.To_Word (Dom_Id)));
         if not Image_Shares.Matches_Scope (proctab (PID).imageShare, Target_Scope) then
            Old_Share := proctab (PID).imageShare;
            Target_Gen := generationOf (PID);
            Spinlocks.enterCriticalSection (domainLock);
            Dom_Shielded := domainTable.Domains (Dom_Slot).Shielded;
            Spinlocks.exitCriticalSection (domainLock);
            Image_Shares.Retain (Old_Share, Retained_Old);
         end if;
      end if;
      Spinlocks.exitCriticalSection (lock);

      if not Retained_Old or else Old_Share = Image_Shares.No_Share then
         return;
      end if;

      Image_Shares.Rebind_Scope (Old_Share, Target_Scope, New_Share, Rebind_OK);
      Image_Shares.Release (Old_Share);

      if not Rebind_OK then
         OK := not Dom_Shielded;
         return;
      end if;

      Spinlocks.enterCriticalSection (lock);
      if isLive (PID, Target_Gen)
        and then proctab (PID).launch = Process_Launch.Unstarted
        and then proctab (PID).imageShare = Old_Share
      then
         proctab (PID).imageShare := New_Share;
         Release_Old := Old_Share;
         New_Share := Image_Shares.No_Share;
      end if;
      Spinlocks.exitCriticalSection (lock);

      if Release_Old /= Image_Shares.No_Share then
         Image_Shares.Release (Release_Old);
      end if;
      if New_Share /= Image_Shares.No_Share then
         Image_Shares.Release (New_Share);
      end if;
   end Ensure_Image_Scope;

   type Domains_Wire is record
      W_Table        : TD.Domain_Table;
      W_Scrub_Count  : Unsigned_64;
      W_L1D_Count    : Unsigned_64;
      W_SMT_Defers   : Unsigned_32;
   end record;

   function Hot_Swap_State_Bytes return Unsigned_64 is
     (Unsigned_64 (Domains_Wire'Size / System.Storage_Unit));

   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64)
   is
      Need : constant Unsigned_64 := Hot_Swap_State_Bytes;
   begin
      Written := 0;
      if Dest = System.Null_Address or else Max_Bytes < Need then
         return;
      end if;
      declare
         Wire : Domains_Wire with Import, Address => Dest;
      begin
         Wire.W_Table       := domainTable;
         Wire.W_Scrub_Count := shieldedScrubCount;
         Wire.W_L1D_Count   := shieldedL1DCount;
         Wire.W_SMT_Defers  := smtDeferCount;
      end;
      Written := Need;
   end Export_Hot_Swap_State;

   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean)
   is
   begin
      OK := False;
      if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
         return;
      end if;
      Spinlocks.Initialize (domainLock, domainLockName'Access);
      declare
         Wire : Domains_Wire with Import, Address => Src;
      begin
         domainTable        := Wire.W_Table;
         shieldedScrubCount := Wire.W_Scrub_Count;
         shieldedL1DCount   := Wire.W_L1D_Count;
         smtDeferCount      := Wire.W_SMT_Defers;
      end;
      cpuSwitchStates   := [others => TD.Initial_Switch_State];
      cpuRunningDomains := [others => TD.No_Domain_Slot];
      Refresh_SMT_Topology;
      OK := True;
   end Adopt_Hot_Swap_State;

end Process.Domains;
