-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- A model of Revoke's walk at an endpoint (IPC revision 2, S2b; PLAN-V2
-- 12.3, design review 1 #5 and #6): two rings and no cursor, against
-- Take, Join, time-out and the hand-over of a process's place.
--
-- @description
-- Two processes, two callers each. A process's waiting callers queue
-- behind its oldest one, its representative, and the representatives sit
-- in two rings: the stale ring, then the live ring. Take serves the head
-- of that order (the stale ring's head first).
--   * Join: a caller is stamped with the current generation; its process,
--     if new at the endpoint, goes to the live ring's tail.
--   * Take: the head process's representative is met, unless it is stale
--     (May_Meet), when it is woken Revoked instead. A served process with
--     more callers goes to the live ring's tail (its turn is over); a
--     refused one keeps its place, its next caller taking it (hand-over).
--   * Time_Out: a queued caller leaves; its successor takes its place.
--   * Revoke: the generation advances and the live ring is spliced onto
--     the stale ring's tail. The order doesn't change.
--   * Walk: one visit (the kernel makes 16 per chunk, dropping the lock
--     between chunks) to the stale ring's tail process, the one just ahead
--     of the live ring: a stale representative is woken Revoked; a fresh
--     one means the process has no stale caller, and it moves to the live
--     ring's head, which is the same place in the order. (From the head it
--     would jump behind the rest of the stale ring: the first draft did,
--     and this model caught it.) The tail is read under the lock at each
--     visit, so no cursor survives a dropped lock.
-- The kernel keeps one ring per endpoint and a First_Live boundary
-- (design review 2, N1: a splice of two rings would be O(n), since each
-- node records its list). This model's Stale and Live are that ring's
-- prefix before First_Live and its suffix from it: Revoke's Concat is
-- First_Live := None, the walk's tail-to-head move is First_Live := the
-- stale tail, and an append while First_Live is None makes the appended
-- process First_Live (PLAN-V2 12.6).
--
-- Each procedure is one critical section. Invariant is kept by every step
-- (proved, level 2, for Mode = None), so in every interleaving:
--   * each queue is in join order, so its stale callers come first;
--   * every process with a stale caller is in the stale ring, so the walk
--     reaches every stale caller, and once the stale ring is empty no
--     stale caller waits (Lemma_Walk_Over);
--   * no stale caller is ever met;
--   * every waiting process is in exactly one ring, once.
-- Each Revoke's walk has a budget, snapshotted at its splice: the stale
-- ring's callers and processes then. Its visits stop when the budget is
-- spent; later walks and Take's May_Meet cover the rest. The budgets
-- always cover the work left (Work), so once every budget is spent the
-- stale ring is empty (Lemma_Budgets_Spent): repeated Revokes never make
-- one walk unbounded (design review 2, N6).
-- main.adb also checks that the walk and Revoke never change the service
-- order (but for the removal of a process with no caller left).
--
-- The broken variants (Breakage) must each break the invariant somewhere:
--   * No_Splice: a Revoke while the stale ring is not empty leaves the
--     live ring where it is (assuming the walk under way covers it);
--   * Stop_At_Fresh: the walk ends at the first fresh representative;
--   * Take_Without_May_Meet: Take meets a stale representative;
--   * Budget_Callers_Only: a walk's budget counts the stale callers but
--     not the visits that move processes on.
-------------------------------------------------------------------------------
package Revoke_Walk with SPARK_Mode is

    type Proc is range 1 .. 2;
    type Caller is range 1 .. 4;
    function Proc_Of (C : Caller) return Proc is (Proc ((C + 1) / 2));

    subtype Generation is Natural range 0 .. 2;
    Max_Revokes : constant := 2;
    subtype Len2 is Natural range 0 .. 2;

    -- A process's queue, oldest first.
    type Queue is record
        Len  : Len2 := 0;
        A, B : Caller := 1;
    end record;
    -- A ring of processes, head first.
    type Ring is record
        Len  : Len2 := 0;
        A, B : Proc := 1;
    end record;

    type Status is (Idle, Queued, Met, Revoked_Woken, Timed_Out);
    type Status_Array is array (Caller) of Status;
    type Stamp_Array is array (Caller) of Generation;
    type Queue_Array is array (Proc) of Queue;

    type Breakage is (None, No_Splice, Stop_At_Fresh, Take_Without_May_Meet, Budget_Callers_Only);

    type Walk_Id is range 1 .. Max_Revokes;
    -- At most 2 processes x (2 callers + 1).
    Max_Budget : constant := 6;
    subtype Budget_Count is Natural range 0 .. Max_Budget;
    type Budget_Array is array (Walk_Id) of Budget_Count;

    type State is record
        Gen       : Generation := 0;
        Revokes   : Natural range 0 .. Max_Revokes := 0;
        St        : Status_Array := [others => Idle];
        Stamp     : Stamp_Array := [others => 0];
        Q         : Queue_Array := [others => (others => <>)];
        Stale     : Ring := (others => <>);
        Live      : Ring := (others => <>);
        Met_Stale : Natural range 0 .. 4 := 0;
        Stopped   : Boolean := False;   -- Stop_At_Fresh's walk gave up
        -- Each Revoke's walk: visits left in its budget, snapshotted at its
        -- splice (design review 2, N6).
        Budget    : Budget_Array := [others => 0];
    end record;

    Initial : constant State := (others => <>);

    function In_Ring (R : Ring; P : Proc) return Boolean is
      ((R.Len >= 1 and then R.A = P) or else (R.Len = 2 and then R.B = P));
    function In_Queue (Q : Queue; C : Caller) return Boolean is
      ((Q.Len >= 1 and then Q.A = C) or else (Q.Len = 2 and then Q.B = C));

    function Is_Stale (S : State; C : Caller) return Boolean is (S.Stamp (C) < S.Gen);

    -- The representative of a waiting process.
    function Rep (S : State; P : Proc) return Caller is (S.Q (P).A);

    -- The work a walk may still have to do: for every process in the
    -- stale ring, one visit per stale caller and one to move it on.
    function Stale_Count (S : State; P : Proc) return Len2 is
      ((if S.Q (P).Len >= 1 and then S.Stamp (S.Q (P).A) < S.Gen then 1 else 0)
       + (if S.Q (P).Len = 2 and then S.Stamp (S.Q (P).B) < S.Gen then 1 else 0));
    function Work (S : State) return Natural is
      ((if In_Ring (S.Stale, 1) then Stale_Count (S, 1) + 1 else 0)
       + (if In_Ring (S.Stale, 2) then Stale_Count (S, 2) + 1 else 0));

    function No_Stale_Queued (S : State) return Boolean is
      (for all C in Caller => (if S.St (C) = Queued then not Is_Stale (S, C)));

    function Invariant (S : State) return Boolean is
      (S.Gen = S.Revokes
       and then S.Met_Stale = 0
       -- a walk that has given up leaves no stale caller waiting
       and then (if S.Stopped then No_Stale_Queued (S))
       -- the walks' budgets cover the work left
       and then Work (S) <= S.Budget (1) + S.Budget (2)
       and then (S.Stale.Len < 2 or else S.Stale.A /= S.Stale.B)
       and then (S.Live.Len < 2 or else S.Live.A /= S.Live.B)
       and then (for all C in Caller => S.Stamp (C) <= S.Gen)
       and then (for all C in Caller =>
                   (S.St (C) = Queued) = In_Queue (S.Q (Proc_Of (C)), C))
       and then (for all P in Proc =>
                   -- the queue holds its process's callers, once each, in
                   -- join order
                   (if S.Q (P).Len >= 1 then Proc_Of (S.Q (P).A) = P)
                   and then (if S.Q (P).Len = 2 then
                               Proc_Of (S.Q (P).B) = P and then S.Q (P).A /= S.Q (P).B
                               and then S.Stamp (S.Q (P).A) <= S.Stamp (S.Q (P).B))
                   -- a waiting process is in exactly one ring
                   and then (S.Q (P).Len > 0) = (In_Ring (S.Stale, P) or else In_Ring (S.Live, P))
                   and then not (In_Ring (S.Stale, P) and then In_Ring (S.Live, P))
                   -- a process with a stale caller is in the stale ring
                   and then (if S.Q (P).Len > 0 and then Is_Stale (S, S.Q (P).A)
                             then In_Ring (S.Stale, P))));

    function Can_Join (S : State; C : Caller) return Boolean is (S.St (C) = Idle);
    procedure Join (S : in out State; C : Caller)
      with Pre  => Invariant (S) and then Can_Join (S, C),
           Post => Invariant (S);

    function Can_Take (S : State) return Boolean is (S.Stale.Len > 0 or else S.Live.Len > 0);
    procedure Take (S : in out State; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Take (S),
           Post => (if Mode = None then Invariant (S));

    function Can_Time_Out (S : State; C : Caller) return Boolean is (S.St (C) = Queued);
    procedure Time_Out (S : in out State; C : Caller)
      with Pre  => Invariant (S) and then Can_Time_Out (S, C),
           Post => Invariant (S);

    function Can_Revoke (S : State) return Boolean is (S.Revokes < Max_Revokes);
    procedure Revoke (S : in out State; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Revoke (S),
           Post => (if Mode = None then Invariant (S));

    function Can_Walk (S : State; K : Walk_Id) return Boolean is
      (S.Stale.Len > 0 and then not S.Stopped and then S.Budget (K) > 0);
    procedure Walk (S : in out State; K : Walk_Id; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Walk (S, K),
           Post => (if Mode = None then Invariant (S) and then not S.Stopped);

    -- Once every walk has spent its budget, the stale ring is empty.
    procedure Lemma_Budgets_Spent (S : State)
      with Ghost,
           Pre  => Invariant (S) and then S.Budget (1) = 0 and then S.Budget (2) = 0,
           Post => S.Stale.Len = 0 and then No_Stale_Queued (S);

    -- Once the stale ring is empty (the walk is over), no stale caller
    -- waits.
    procedure Lemma_Walk_Over (S : State)
      with Ghost,
           Pre  => Invariant (S) and then S.Stale.Len = 0,
           Post => No_Stale_Queued (S);

end Revoke_Walk;
