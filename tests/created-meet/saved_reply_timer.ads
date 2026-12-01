-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- SPARK step model of Rev 2b's two single-pair critical windows (Cutover E1):
--   1. Wait_Timers one-shot Call deadline across SENDING -> WAITINGFORREPLY
--      plus waitToken isolation across consecutive waits (CRITICAL-5);
--   2. Saved CAP_REPLY peek -> C.ipcLock(3b) -> R.table(4) recheck-and-drop
--      for Send and Close (HIGH-6 / MEDIUM-9), plus ReplyRecv displacement
--      clearing R.Slot inside C.ipcLock(3b) (MEDIUM-4).
--
-- @description
-- One caller C (capable of a second Call to check waitToken reuse) and one
-- receiver R. Every procedure models one lock hold. Invariant is proved at
-- SPARK Level 2 for Mode = None, and main.adb enumerates every interleaving
-- across all modes and kill combinations.
--
-- Broken variants (each must break the invariant or end badly):
--   * Expire_Drops_Awaiting: popped Call timer checks E.Callers only and
--     returns without taking C.ipcLock(3b) when C already met R -> C hangs
--     in C_Awaiting forever.
--   * Stale_Timer_Poisons_Next: an old wait's unversioned timeout flag fires
--     on C's second Call -> spurious timeout / double answer.
--   * Saved_Drop_Before_Lock: Send_Saved / Close_Saved drops R.Saved during
--     peek under R.table(4) before acquiring C.ipcLock(3b); a kill in between
--     strands C in C_Awaiting forever.
--   * Displace_Clear_Outside_Lock: ReplyRecv displacement clears R.Slot
--     before acquiring C.ipcLock(3b); a kill in between strands C forever.
-------------------------------------------------------------------------------
pragma Ada_2022;

package Saved_Reply_Timer with SPARK_Mode is

   type Breakage is
     (None,
      Expire_Drops_Awaiting,
      Stale_Timer_Poisons_Next,
      Saved_Drop_Before_Lock,
      Displace_Clear_Outside_Lock);

   type Caller_Phase is
     (C_Idle, C_Queued, C_Awaiting, C_Done, C_Gone);

   type Receiver_Phase is
     (R_Idle, R_Serving, R_Peek_Send, R_Peek_Close, R_Displacing, R_Done, R_Gone);

   subtype Call_Round is Natural range 0 .. 2;
   subtype Count is Natural range 0 .. 2;

   type State is record
      --  Caller C
      C_Phase        : Caller_Phase := C_Idle;
      C_Round        : Call_Round := 0;       --  current call's waitToken (1 or 2)
      C_Answers      : Count := 0;            --  answers for the current call
      C_Killed       : Boolean := False;
      C_Reaped       : Boolean := False;      --  claimThread under Process.lock(6)
      C_Call_Waiting : Boolean := False;      --  guarded by C.ipcLock(3b)
      C_Bad_Wake     : Boolean := False;      --  readied while reaped, wrong token, or lost deadline

      --  One-shot Wait_Timers entry for C
      Timer_Armed    : Boolean := False;
      Timer_Popped   : Boolean := False;      --  popped by Pop_Due, running timeOut(C)
      Timer_Token    : Call_Round := 0;

      --  Receiver R
      R_Phase        : Receiver_Phase := R_Idle;
      R_Killed       : Boolean := False;
      R_Slot         : Call_Round := 0;       --  0 = empty, else caller's round
      R_Saved        : Call_Round := 0;       --  saved CAP_REPLY in R's table
      R_Peeked       : Call_Round := 0;       --  target read under R.table(4)
      R_Slot_Cleaned : Boolean := False;      --  cleanThread Pass 2
      R_Table_Cleaned : Boolean := False;     --  Release_Held table pass
   end record;

   Initial : constant State := (others => <>);

   function Bit (B : Boolean) return Natural is (if B then 1 else 0);

   function Authority_Live (S : State) return Boolean is
     (S.C_Round /= 0
      and then (S.R_Slot = S.C_Round or else S.R_Saved = S.C_Round));

   function Counts_Ok (S : State) return Boolean is
     (S.C_Answers <= 1
      and then S.C_Answers = Bit (S.C_Phase = C_Done)
      and then not S.C_Bad_Wake);

   function Authority_Ok (S : State) return Boolean is
     (if S.C_Phase = C_Awaiting and then not S.C_Killed then
        S.C_Call_Waiting
        and then (Authority_Live (S) or else S.Timer_Popped)
      else True);

   function Teardown_Ok (S : State) return Boolean is
     ((if S.R_Slot_Cleaned then S.R_Slot = 0)
      and then (if S.R_Table_Cleaned then S.R_Saved = 0));

   function Invariant (S : State) return Boolean is
     (Counts_Ok (S) and then Authority_Ok (S) and then Teardown_Ok (S));

   function Caller_Struct (S : State) return Boolean is
     ((S.C_Call_Waiting = (S.C_Phase = C_Awaiting))
      and then (if S.C_Phase = C_Idle then S.C_Round = 0 and then not S.Timer_Armed and then not S.Timer_Popped)
      and then (if S.C_Phase in C_Queued | C_Awaiting | C_Done then S.C_Round in 1 .. 2)
      and then (if S.C_Reaped then S.C_Killed and then S.C_Phase in C_Idle | C_Done | C_Gone)
      and then (if S.C_Phase = C_Awaiting and then not S.C_Killed then Authority_Live (S)));

   function Timer_Struct (S : State) return Boolean is
     ((if S.Timer_Armed then not S.Timer_Popped and then S.Timer_Token /= 0 and then S.Timer_Token = S.C_Round
                             and then S.C_Phase in C_Queued | C_Awaiting)
      and then (if S.Timer_Popped then not S.Timer_Armed and then S.Timer_Token in 1 .. S.C_Round));

   function Receiver_Struct (S : State) return Boolean is
     ((if S.R_Slot /= 0 then S.R_Slot <= S.C_Round and then S.R_Saved /= S.R_Slot)
      and then (if S.R_Saved /= 0 then S.R_Saved <= S.C_Round)
      and then (if S.C_Phase = C_Queued then S.R_Saved < S.C_Round and then S.R_Slot < S.C_Round)
      and then (if S.R_Phase = R_Idle then S.R_Slot = 0 and then S.R_Saved = 0 and then S.R_Peeked = 0)
      and then (if S.R_Phase = R_Done then S.R_Slot = 0)
      and then (if S.R_Phase in R_Peek_Send | R_Peek_Close then S.R_Peeked /= 0)
      and then (if S.R_Phase = R_Displacing then S.R_Slot /= 0)
      and then (if S.R_Killed then S.R_Phase = R_Gone)
      and then (if S.R_Slot_Cleaned then S.R_Killed)
      and then (if S.R_Table_Cleaned then S.R_Slot_Cleaned));

   function Structure (S : State) return Boolean is
     (Caller_Struct (S) and then Timer_Struct (S) and then Receiver_Struct (S));

   type Action is
     (Start_Call,          --  C arms Wait_Timers (if Deadlines) and joins E.Callers
      Start_Second_Call,   --  C starts round 2 after round 1 finished (tests waitToken)
      Meet,                --  R takes C under E(3) -> C.ipcLock(3b): SENDING -> WAITINGFORREPLY
      Reply_Direct,        --  R answers from R.Slot under C.ipcLock(3b) -> Process.lock(6)
      Save_Reply,          --  R moves R.Slot into R.Saved under R.table(4)
      Send_Saved_Peek,     --  R peeks R.Saved under R.table(4)
      Send_Saved_Commit,   --  R takes C.ipcLock(3b) -> R.table(4): recheck, drop, answer
      Close_Saved_Peek,    --  R peeks R.Saved under R.table(4)
      Close_Saved_Commit,  --  R takes C.ipcLock(3b) -> R.table(4): recheck, drop, REPLY_ENDED
      Displace_Begin,      --  R enters ReplyRecv(no reply) with R.Slot occupied
      Displace_Finish,     --  R acquires C.ipcLock(3b), clears R.Slot, answers REPLY_ENDED
      Pop_Timer,           --  Wait_Timers pops C's due timer (heapLock(1))
      Timeout_Check_E,     --  timeOut(C) checks E.Callers (E(3)); if missed, leaves popped for ipcLock
      Timeout_Check_Ipc,   --  timeOut(C) fallback under C.ipcLock(3b) -> Process.lock(6)
      Kill_Caller,
      Reap_Caller,         --  claimThread under Process.lock(6)
      Kill_Receiver,
      Clean_R_Slot,        --  cleanThread Pass 2: clear R.Slot under C.ipcLock(3b)
      Clean_R_Table);      --  Release_Held: close R.Saved via peek->lock->recheck->drop

   function Enabled (S : State; A : Action; Deadlines : Boolean)
     return Boolean is
     (case A is
        when Start_Call =>
          S.C_Phase = C_Idle and then not S.C_Killed and then S.C_Round = 0,
        when Start_Second_Call =>
          S.C_Phase = C_Done and then not S.C_Killed and then S.C_Round = 1
          and then S.R_Phase in R_Idle | R_Done,
        when Meet =>
          S.C_Phase = C_Queued and then not S.C_Killed
          and then S.R_Phase in R_Idle | R_Done and then not S.R_Killed
          and then S.R_Slot = 0,
        when Reply_Direct =>
          S.R_Phase = R_Serving and then not S.R_Killed and then S.R_Slot /= 0,
        when Save_Reply =>
          S.R_Phase = R_Serving and then not S.R_Killed
          and then S.R_Slot /= 0 and then S.R_Saved = 0,
        when Send_Saved_Peek =>
          S.R_Phase in R_Serving | R_Done and then not S.R_Killed
          and then S.R_Saved /= 0,
        when Send_Saved_Commit =>
          S.R_Phase = R_Peek_Send and then not S.R_Killed,
        when Close_Saved_Peek =>
          S.R_Phase in R_Serving | R_Done and then not S.R_Killed
          and then S.R_Saved /= 0,
        when Close_Saved_Commit =>
          S.R_Phase = R_Peek_Close and then not S.R_Killed,
        when Displace_Begin =>
          S.R_Phase = R_Serving and then not S.R_Killed and then S.R_Slot /= 0,
        when Displace_Finish =>
          S.R_Phase = R_Displacing and then not S.R_Killed,
        when Pop_Timer =>
          Deadlines and then S.Timer_Armed and then not S.Timer_Popped,
        when Timeout_Check_E =>
          S.Timer_Popped and then S.C_Phase = C_Queued,
        when Timeout_Check_Ipc =>
          S.Timer_Popped and then S.C_Phase /= C_Queued,
        when Kill_Caller =>
          not S.C_Killed,
        when Reap_Caller =>
          S.C_Killed and then not S.C_Reaped,
        when Kill_Receiver =>
          not S.R_Killed,
        when Clean_R_Slot =>
          S.R_Killed and then not S.R_Slot_Cleaned,
        when Clean_R_Table =>
          S.R_Killed and then S.R_Slot_Cleaned and then not S.R_Table_Cleaned);

   procedure Step (S : in out State; A : Action; Mode : Breakage; Deadlines : Boolean)
     with Pre  => Invariant (S) and then (if Mode = None then Structure (S))
                  and then Enabled (S, A, Deadlines),
          Post => (Mode /= None or else Counts_Ok (S))
                  and then (Mode /= None or else Authority_Ok (S))
                  and then (Mode /= None or else Teardown_Ok (S))
                  and then (Mode /= None or else Caller_Struct (S))
                  and then (Mode /= None or else Timer_Struct (S))
                  and then (Mode /= None or else Receiver_Struct (S));

end Saved_Reply_Timer;
