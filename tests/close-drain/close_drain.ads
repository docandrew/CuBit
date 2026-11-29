-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- A model of ending an endpoint (IPC revision 2, S2b; PLAN-V2 12.3, design
-- review 1 #3): End and its chunked drain, against waiters that join, time
-- out or exit, and against the holder's exit racing a meeting that moves
-- the receive right.
--
-- @description
-- Endpoint E2's receive right R2 is in P2's table. P2's thread H is a
-- caller blocked at another endpoint E1 with R2 in its message: a meeting
-- there (Meet) may move R2 to P3. Three waiters (callers or receivers at
-- E2, of other processes) join, time out or exit, each under E2's lock.
--
-- E2 is ended one of two ways (Scenario):
--   * Close: P2 drops R2 from its table (Drop, table lock), then ends E2
--     (End, E2's lock);
--   * Exit: P2 exits. First its queued calls are cancelled (Cancel: H
--     leaves E1), then its receive rights collected (Collect, table lock),
--     then each ended with a re-check (End: E2's lock, then P2's table
--     lock: only if R2 is still in P2's table, and it is dropped there).
-- Then the drain (Drain, E2's lock, one waiter per chunk here; 16 in the
-- kernel) wakes the waiters with Ended, and the chunk that finds E2 empty
-- releases its id.
--
-- Each procedure is one critical section. Invariant is kept by every step
-- (proved, level 2, for Mode = None), so in every interleaving:
--   * the id is released only when E2 has ended and nobody waits there;
--   * nobody waits at a released id, and nobody joins an ended endpoint;
--   * E2 is ended only once its right is out of every table: the holder's
--     exit never ends an endpoint whose right another process now holds;
--   * a moved right went through the meeting (H met).
--
-- The broken variants (Breakage), enumerated by main.adb, must each break
-- the invariant in some interleaving:
--   * Split_Join: Join checks Ended in one hold and queues in another;
--   * Early_Release: the drain releases the id when its chunk ends, not
--     when E2 is empty;
--   * Collect_First_No_Recheck: the exit collects before cancelling and
--     ends without the table re-check.
-------------------------------------------------------------------------------
package Close_Drain with SPARK_Mode is

    type Waiter_Id is range 1 .. 3;
    type Waiter_Step is (Idle, Checked, Queued, Woken_Ended, Timed_Out, Exited, Refused);
    type Waiter_Array is array (Waiter_Id) of Waiter_Step;

    type Right_Place is (At_P2, At_P3, Dropped);
    -- H's call: waiting at E1, met (R2 moved), cancelled by the exit, or
    -- refused at the meeting (R2 no longer in its table).
    type Holder_Thread is (Queued_At_E1, Met, Cancelled, Call_Refused);
    type Scenario is (Close, Exit_Holder);
    type Ender_Step is (Not_Yet, Cancelled_Calls, Collected, Ending, Done);

    type Breakage is (None, Split_Join, Early_Release, Collect_First_No_Recheck);

    type State is record
        Way      : Scenario := Close;
        W        : Waiter_Array := [others => Idle];
        Ended    : Boolean := False;
        Released : Boolean := False;
        R2       : Right_Place := At_P2;
        H        : Holder_Thread := Queued_At_E1;
        Ender    : Ender_Step := Not_Yet;
        Found    : Boolean := False;   -- Collect saw R2 in P2's table
    end record;

    function Initial (Way : Scenario) return State is
      ((Way => Way, W => [others => Idle], Ended => False, Released => False,
        R2 => At_P2, H => Queued_At_E1, Ender => Not_Yet, Found => False));

    function Anyone_Queued (S : State) return Boolean is
      (for some I in Waiter_Id => S.W (I) = Queued);

    function Invariant (S : State) return Boolean is
      ((if S.Released then S.Ended and then not Anyone_Queued (S))
       and then (if S.Ended then S.R2 = Dropped)
       and then ((S.R2 = At_P3) = (S.H = Met))
       and then (if S.Ender = Ending then S.Ended)
       and then (if S.Ended then S.Ender in Ending | Done)
       and then (if S.Released then S.Ender = Done)
       and then (if S.Ender = Done and then S.Ended then S.Released)
       -- Close: Drop comes before End, and Exit's steps are its own.
       and then (if S.Way = Close then
                   S.Ender /= Cancelled_Calls
                   and then (if S.Ender = Collected then S.R2 = Dropped)));

    -- A waiter joins (E2's lock; under Split_Join, two holds).
    function Can_Join (S : State; I : Waiter_Id) return Boolean is (S.W (I) in Idle | Checked);
    procedure Join (S : in out State; I : Waiter_Id; Mode : Breakage)
      -- (Checked exists only under Split_Join: no other step makes it.)
      with Pre  => Invariant (S) and then Can_Join (S, I)
                   and then (if Mode = None then S.W (I) /= Checked),
           Post => (if Mode = None then Invariant (S) and then S.W (I) /= Checked);

    -- A queued waiter's deadline passes, or its process exits (E2's lock).
    function Can_Leave (S : State; I : Waiter_Id) return Boolean is (S.W (I) = Queued);
    procedure Leave (S : in out State; I : Waiter_Id; Timed_Out : Boolean)
      with Pre  => Invariant (S) and then Can_Leave (S, I),
           Post => Invariant (S);

    -- The meeting at E1 that would move R2 (E1's lock, both tables' locks).
    function Can_Meet (S : State) return Boolean is (S.H = Queued_At_E1);
    procedure Meet (S : in out State)
      with Pre  => Invariant (S) and then Can_Meet (S),
           Post => Invariant (S);

    -- The ender's next step: Close's Drop then End; Exit's Cancel, Collect,
    -- End (each in its own hold, as named above).
    function Can_Ender (S : State) return Boolean is (S.Ender /= Ending and then S.Ender /= Done);
    procedure Ender_Step_Once (S : in out State; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Ender (S),
           Post => (if Mode = None then Invariant (S));

    -- One chunk of the drain (E2's lock).
    function Can_Drain (S : State) return Boolean is (S.Ender = Ending);
    procedure Drain (S : in out State; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Drain (S),
           Post => (if Mode = None then Invariant (S));

    function Settled (S : State) return Boolean is
      ((for all I in Waiter_Id => not Can_Join (S, I) and then not Can_Leave (S, I))
       and then not Can_Meet (S) and then not Can_Ender (S) and then not Can_Drain (S));

    -- Once nothing is left to do: nobody waits, and if E2 ended its id was
    -- released.
    procedure Lemma_Settled (S : State)
      with Ghost,
           Pre  => Invariant (S) and then Settled (S),
           Post => not Anyone_Queued (S) and then (if S.Ended then S.Released);

end Close_Drain;
