-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- SPARK step model of Rev 2b meetings at a created endpoint E (Cutover E1):
-- two callers, two receivers of one process, dedicated E.Receivers links +
-- MEETING claim state vs IRQ-safe bound-notification Ring (CRITICAL-1),
-- handle-refusal rollback vs Bound_Pending, static ipcLocks(3b) + claimThread
-- Reap_Caller (CRITICAL-2), chunked Drain + Release_Id, and cleanThread
-- Wait -> Slot teardown (receive rights do not move, so no receiving mark).
--
-- @description
-- Broken variants (every one must break Invariant or end badly):
--   * Slot_First: cleanThread clears R.Slot before cancelling E.Receivers;
--   * Install_Outside_Hold: E released between Scan_Pick and Meet_Install;
--   * Ring_No_Claim (CRITICAL-1): Scan_Pick picks an R_Bound_Woken receiver
--     without checking RECEIVING under Process.lock(6) -> Double_Delivered;
--   * Rollback_Drops_Ring (CRITICAL-1): Meet_Refuse re-blocks R into R_Queued
--     ignoring R.Bound_Pending -> lost bound notification wake;
--   * Ready_Reaped_Caller (CRITICAL-2): Reply/Drain/Slot_Pass readies a
--     Reaped caller without checking Process.lock(6) -> Ready_While_Reaped;
--   * Split_Join: caller checks E empty in one hold and joins in another;
--   * Drain_Skips_Receivers: drain wakes callers only;
--   * Release_Early: E's id released before drain empties E;
--   * No_Caller_Cancel: killed caller left in E.Callers.
-------------------------------------------------------------------------------
pragma Ada_2022;

package Created_Meet with SPARK_Mode is

   type Breakage is
     (None,
      Slot_First,
      Install_Outside_Hold,
      Ring_No_Claim,
      Rollback_Drops_Ring,
      Ready_Reaped_Caller,
      Split_Join,
      Drain_Skips_Receivers,
      Release_Early,
      No_Caller_Cancel);

   Callers_Modelled   : constant := 2;
   Receivers_Modelled : constant := 2;

   type Caller_Or_None is range 0 .. Callers_Modelled;
   subtype Caller_Index is Caller_Or_None range 1 .. Callers_Modelled;
   No_Caller : constant Caller_Or_None := 0;

   type Receiver_Or_None is range 0 .. Receivers_Modelled;
   subtype Receiver_Index is Receiver_Or_None range 1 .. Receivers_Modelled;
   No_Receiver : constant Receiver_Or_None := 0;

   type Caller_Phase is
     (C_Idle, C_Checked, C_Scanning, C_In_Meet, C_Queued, C_Awaiting, C_Done, C_Gone);

   --  R_Queued: blocked in E.Receivers (state = RECEIVING).
   --  R_Bound_Woken: woken by Bound_Ring under Process.lock(6) ONLY, still
   --    linked in E.Receivers until Bound_Detach or caller Scan_Skip.
   --  R_Picked: exclusively claimed (state = MEETING) under E(3)->Process.lock(6)
   --    and detached from E.Receivers.
   type Receiver_Phase is
     (R_Idle, R_Queued, R_Bound_Woken, R_Picked, R_Serving, R_Done, R_Gone);

   subtype Count is Natural range 0 .. 2;

   type Caller is record
      Phase              : Caller_Phase := C_Idle;
      Answers            : Count := 0;
      Killed             : Boolean := False;
      Reaped             : Boolean := False;     --  claimThread under Process.lock(6)
      Cleaned            : Boolean := False;     --  cleanThread Pass 1 (E(3))
      Ready_While_Reaped : Boolean := False;     --  CRITICAL-2 detector
      Partner            : Receiver_Or_None := No_Receiver;
      Held_At            : Receiver_Or_None := No_Receiver;
   end record;

   type Receiver is record
      Phase            : Receiver_Phase := R_Idle;
      Slot             : Caller_Or_None := No_Caller;
      Bound_Pending    : Boolean := False;
      Double_Delivered : Boolean := False;       --  CRITICAL-1 detector
      Wait_Cleaned     : Boolean := False;       --  cleanThread Pass 1 (E(3))
      Slot_Cleaned     : Boolean := False;       --  cleanThread Pass 2 (C.ipcLock)
   end record;

   type Caller_Array is array (Caller_Index) of Caller;
   type Receiver_Array is array (Receiver_Index) of Receiver;

   type State is record
      C           : Caller_Array;
      R           : Receiver_Array;
      R_Killed    : Boolean := False;
      Released    : Boolean := False;            --  Release_Held ended E
      Ended       : Boolean := False;
      Holder      : Caller_Or_None := No_Caller; --  caller holding E(3)
      Id_Released : Boolean := False;
   end record;

   Initial : constant State :=
     (C => [others => (others => <>)], R => [others => (others => <>)], others => <>);

   function Bit (B : Boolean) return Natural is (if B then 1 else 0);

   function In_E_Receivers (R : Receiver) return Boolean is
     (R.Phase in R_Queued | R_Bound_Woken);

   function Any_Caller_Queued (S : State) return Boolean is
     (for some K in Caller_Index => S.C (K).Phase = C_Queued);
   function Any_Receiver_Queued (S : State) return Boolean is
     (for some J in Receiver_Index => S.R (J).Phase = R_Queued);
   function Any_Receiver_In_E (S : State) return Boolean is
     (for some J in Receiver_Index => In_E_Receivers (S.R (J)));

   function Holds_Authority (S : State; K : Caller_Index) return Boolean is
     (S.C (K).Held_At /= No_Receiver
      and then S.R (S.C (K).Held_At).Slot = K);

   function E_Free (S : State) return Boolean is (S.Holder = No_Caller);

   function Fully_Cleaned (R : Receiver) return Boolean is
     (R.Wait_Cleaned and then R.Slot_Cleaned);

   --  Core safety invariants (checked in EVERY mode).
   function Counts_Ok (S : State) return Boolean is
     ((for all K in Caller_Index =>
         S.C (K).Answers <= 1
         and then S.C (K).Answers = Bit (S.C (K).Phase = C_Done)
         and then not S.C (K).Ready_While_Reaped)
      and then
      (for all J in Receiver_Index =>
         not S.R (J).Double_Delivered));

   function No_Lost_Meeting (S : State) return Boolean is
     (not (Any_Caller_Queued (S) and then Any_Receiver_Queued (S)));

   function No_Lost_Bound_Ring (S : State) return Boolean is
     (for all J in Receiver_Index =>
        (if S.R (J).Phase = R_Queued then not S.R (J).Bound_Pending));

   function Authorities_Held (S : State) return Boolean is
     (for all K in Caller_Index =>
        (if S.C (K).Phase = C_Awaiting and then not S.C (K).Killed
         then Holds_Authority (S, K)));

   function Waits_Ok (S : State) return Boolean is
     (No_Lost_Meeting (S) and then No_Lost_Bound_Ring (S) and then Authorities_Held (S));

   function Teardown_Ok (S : State) return Boolean is
     ((for all J in Receiver_Index =>
         (if S.R (J).Slot_Cleaned then S.R (J).Slot = No_Caller)
         and then (if S.R (J).Wait_Cleaned then not In_E_Receivers (S.R (J)))
         and then (if S.R (J).Phase = R_Gone then S.R_Killed))
      and then
      (for all K in Caller_Index =>
         (if S.C (K).Cleaned then S.C (K).Phase /= C_Queued)
         and then (if S.C (K).Phase = C_Gone then S.C (K).Killed)));

   function Release_Ok (S : State) return Boolean is
     (if S.Id_Released then not Any_Caller_Queued (S) and then not Any_Receiver_In_E (S));

   function Invariant (S : State) return Boolean is
     (Counts_Ok (S) and then Waits_Ok (S) and then Teardown_Ok (S) and then Release_Ok (S));

   --  Inductive structural invariant for Mode = None.
   function Hold_Ok (S : State) return Boolean is
     ((if S.Holder /= No_Caller then S.C (S.Holder).Phase in C_Scanning | C_In_Meet)
      and then (if S.Id_Released then S.Ended));

   function Callers_Ok (S : State) return Boolean is
     (for all K in Caller_Index =>
        (if S.C (K).Phase in C_Scanning | C_In_Meet
         then S.Holder = K and then not S.C (K).Killed and then not S.Ended)
        and then (S.C (K).Phase = C_In_Meet) = (S.C (K).Partner /= No_Receiver)
        and then (if S.C (K).Partner /= No_Receiver
                  then S.R (S.C (K).Partner).Phase = R_Picked)
        and then S.C (K).Phase /= C_Checked
        and then (if S.C (K).Cleaned then S.C (K).Killed)
        and then (if S.C (K).Reaped then S.C (K).Killed));

   function Picked_Ok (S : State) return Boolean is
     (for all J in Receiver_Index =>
        (if S.R (J).Phase = R_Picked
         then S.Holder /= No_Caller and then S.C (S.Holder).Partner = J
              and then not Any_Caller_Queued (S)));

   function Holder_Ok (S : State) return Boolean is
     (Hold_Ok (S) and then Callers_Ok (S) and then Picked_Ok (S));

   function Receivers_Ok (S : State) return Boolean is
     (for all J in Receiver_Index =>
        (if S.R (J).Wait_Cleaned then S.R_Killed and then S.R (J).Phase /= R_Picked)
        and then (if S.R (J).Slot_Cleaned then S.R (J).Wait_Cleaned)
        and then (if S.Released then Fully_Cleaned (S.R (J)))
        and then (if S.R (J).Slot /= No_Caller then S.R (J).Phase = R_Serving)
        and then (if S.R (J).Phase = R_Idle then S.R (J).Slot = No_Caller));

   function Structure (S : State) return Boolean is
     (Holder_Ok (S) and then Receivers_Ok (S));

   type Action is
     (Call, Scan_Skip, Scan_Pick, Scan_Join, Join,
      Meet_Install, Meet_Refuse,
      Receive, Receive_Take, Bound_Ring, Bound_Detach, Reply,
      Expire_Caller, Expire_Receiver,
      Close, Drain_Caller, Drain_Receiver, Release_Id,
      Kill_Receivers, Clean_Receiver, Release_Pass,
      Kill_Caller, Reap_Caller, Clean_Caller);

   type Move is record
      Kind : Action := Call;
      K    : Caller_Index := Caller_Index'First;
      J    : Receiver_Index := Receiver_Index'First;
   end record;

   type Pass is (Wait_Pass, Slot_Pass, No_Pass);
   function Next_Pass (R : Receiver; Mode : Breakage) return Pass is
     (if Mode = Slot_First and then not R.Slot_Cleaned then Slot_Pass
      elsif not R.Wait_Cleaned then Wait_Pass
      elsif not R.Slot_Cleaned then Slot_Pass
      else No_Pass);

   function Teardown_Turn (S : State; J : Receiver_Index) return Boolean is
     (not Fully_Cleaned (S.R (J))
      and then (for all I in Receiver_Index => (if I < J then Fully_Cleaned (S.R (I)))));

   function Enabled (S : State; M : Move; Mode : Breakage; Deadlines : Boolean)
     return Boolean is
     (case M.Kind is
        when Call =>
          S.C (M.K).Phase = C_Idle and then not S.C (M.K).Killed and then E_Free (S),
        when Scan_Skip =>
          --  Skip a receiver that is killed or already woken by Bound_Ring.
          S.C (M.K).Phase = C_Scanning and then In_E_Receivers (S.R (M.J))
          and then (S.R_Killed or else S.R (M.J).Phase = R_Bound_Woken),
        when Scan_Pick =>
          S.C (M.K).Phase = C_Scanning
          and then not S.R_Killed
          and then (S.R (M.J).Phase = R_Queued
                    or else (Mode = Ring_No_Claim and then S.R (M.J).Phase = R_Bound_Woken)),
        when Scan_Join =>
          S.C (M.K).Phase = C_Scanning and then not Any_Receiver_In_E (S),
        when Join =>
          S.C (M.K).Phase = C_Checked and then not S.C (M.K).Killed and then E_Free (S),
        when Meet_Install =>
          S.C (M.K).Phase = C_In_Meet,
        when Meet_Refuse =>
          --  Handle transfer refused while holding E(3); rollback R_Picked.
          S.C (M.K).Phase = C_In_Meet and then S.Holder = M.K,
        when Receive =>
          S.R (M.J).Phase = R_Idle and then not S.R_Killed and then E_Free (S)
          and then (S.Ended or else not Any_Caller_Queued (S)),
        when Receive_Take =>
          S.R (M.J).Phase = R_Idle and then not S.R_Killed and then E_Free (S)
          and then not S.Ended and then S.C (M.K).Phase = C_Queued,
        when Bound_Ring =>
          --  IRQ-safe Wake(N) under Process.lock(6) ONLY (no E lock needed!).
          not S.Ended and then not S.R_Killed and then not S.R (M.J).Bound_Pending
          and then S.R (M.J).Phase in R_Queued | R_Picked,
        when Bound_Detach =>
          --  Woken receiver detaches itself from E.Receivers under E(3).
          not S.R_Killed and then S.R (M.J).Phase = R_Bound_Woken and then E_Free (S),
        when Reply =>
          S.R (M.J).Phase = R_Serving and then not S.R_Killed,
        when Expire_Caller =>
          Deadlines and then not S.C (M.K).Killed
          and then ((S.C (M.K).Phase = C_Queued and then E_Free (S))
                    or else S.C (M.K).Phase = C_Awaiting),
        when Expire_Receiver =>
          Deadlines and then not S.R_Killed and then S.R (M.J).Phase = R_Queued
          and then E_Free (S),
        when Close =>
          not S.Ended and then E_Free (S) and then not S.R_Killed,
        when Drain_Caller =>
          S.Ended and then E_Free (S) and then S.C (M.K).Phase = C_Queued,
        when Drain_Receiver =>
          S.Ended and then E_Free (S) and then In_E_Receivers (S.R (M.J))
          and then Mode /= Drain_Skips_Receivers,
        when Release_Id =>
          S.Ended and then E_Free (S) and then not S.Id_Released
          and then (Mode = Release_Early
                    or else (not Any_Caller_Queued (S) and then not Any_Receiver_In_E (S))),
        when Kill_Receivers =>
          not S.R_Killed,
        when Clean_Receiver =>
          S.R_Killed and then Teardown_Turn (S, M.J)
          and then (case Next_Pass (S.R (M.J), Mode) is
                      when Wait_Pass => E_Free (S),
                      when Slot_Pass => True,
                      when No_Pass   => False),
        when Release_Pass =>
          S.R_Killed and then not S.Released and then E_Free (S)
          and then (for all I in Receiver_Index => Fully_Cleaned (S.R (I))),
        when Kill_Caller =>
          not S.C (M.K).Killed and then S.C (M.K).Phase not in C_Scanning | C_In_Meet,
        when Reap_Caller =>
          --  claimThread under Process.lock(6), independent of E(3) and ipcLock(3b).
          S.C (M.K).Killed and then not S.C (M.K).Reaped
          and then S.C (M.K).Phase not in C_Scanning | C_In_Meet,
        when Clean_Caller =>
          S.C (M.K).Killed and then not S.C (M.K).Cleaned and then E_Free (S));

   procedure Step (S : in out State; M : Move; Mode : Breakage; Deadlines : Boolean)
     with Pre  => Invariant (S) and then (if Mode = None then Structure (S))
                  and then Enabled (S, M, Mode, Deadlines),
          Post => (Mode /= None or else Counts_Ok (S))
                  and then (Mode /= None or else No_Lost_Meeting (S))
                  and then (Mode /= None or else No_Lost_Bound_Ring (S))
                  and then (Mode /= None or else Authorities_Held (S))
                  and then (Mode /= None or else Teardown_Ok (S))
                  and then (Mode /= None or else Release_Ok (S))
                  and then (Mode /= None or else Hold_Ok (S))
                  and then (Mode /= None or else Callers_Ok (S))
                  and then (Mode /= None or else Picked_Ok (S))
                  and then (Mode /= None or else Receivers_Ok (S));

end Created_Meet;
