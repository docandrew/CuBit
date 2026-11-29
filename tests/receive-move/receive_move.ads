-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- A model of a receive-right move against a blocking receive (IPC revision
-- 2, S2b; PLAN-V2 12.3, design review 1 #1).
--
-- @description
-- Process P2 holds R2, the receive right of endpoint E2, in one slot of its
-- table. Two of its threads receive on whatever receive right that slot
-- holds; a third is a caller blocked at another endpoint E1 with R2 in its
-- message, which a meeting at E1 moves to P3; a fourth closes R2. After R2
-- leaves the slot, the slot may be reused for R4, the receive right of an
-- endpoint E4 that stays open.
--
-- The locks: the meeting at E1 holds E1's lock and the two tables' locks,
-- never E2's. A receive takes E2's lock and, inside it, P2's table lock.
-- So the meeting and the receive serialise only on P2's table lock, and
-- the design puts everything the move depends on there:
--   * Look: the receive finds the handle (table lock);
--   * Block: in one E hold, under the table lock, it re-checks the handle,
--     adds itself to the entry's Receivers mark and blocks;
--   * Stage: the call carrying R2 checks its handles when it is made
--     (table lock) and is refused Busy at once if R2 is marked;
--   * Meet: under the table lock, a move of an entry with Receivers > 0 is
--     refused Busy (a receive may have marked it since the Stage; Busy is
--     transient: the caller may try again);
--   * Wake: a timeout, or the end's drain, makes a blocked receiver return;
--   * Unmark: the returned receiver takes its mark off, under the table
--     lock, only if the entry is still the generation it marked;
--   * Close_Drop drops R2 from the table; Close_End ends E2 (its lock) and
--     wakes its blocked receivers (the drain; chunks: tests/close-drain);
--   * Reuse puts R4 in the vacated slot, at the next generation.
-- Each procedure is one critical section. Invariant is kept by every step
-- (proved, level 2, for Mode = None), so it holds in every interleaving:
--   * a receiver blocked on an endpoint has that endpoint's right in its
--     own table, marked, or the right was closed and its end is coming:
--     a meeting never moves a right a thread is blocked receiving on;
--   * the entry's mark counts exactly its marked receivers (a vacated
--     slot's is 0, and a reused slot's counts only its own receivers);
--   * after E2's end no receiver is blocked on it.
--
-- The broken variants (Breakage), enumerated by main.adb, must each break
-- the invariant in some interleaving:
--   * Check_Before_Block: the handle is checked only by Look, not again in
--     the hold that blocks;
--   * Move_Ignores_Mark: the meeting moves a marked right;
--   * Meet_Trusts_Stage: the meeting relies on the Stage's check;
--   * Unmark_Any_Generation: Unmark does not check the generation.
-------------------------------------------------------------------------------
package Receive_Move with SPARK_Mode is

    type Slot_Kind is (Right_R2, Vacant, Right_R4);
    subtype Generation is Natural range 0 .. 1;
    R2_Gen : constant Generation := 0;
    R4_Gen : constant Generation := 1;

    type Receiver_Id is range 1 .. 2;
    type Receiver_Step is (Idle, Looked, Blocked, Returned, Done);
    subtype Count is Natural range 0 .. 2;

    type Receiver is record
        Step   : Receiver_Step := Idle;
        Target : Generation := R2_Gen;   -- the entry's generation it found
        Marked : Boolean := False;
    end record;
    type Receiver_Array is array (Receiver_Id) of Receiver;

    type Mover_Step is (Not_Yet, Staged, Moved, Refused_Busy, Refused_Gone);
    type Closer_Step is (Not_Yet, Dropped, Ended);

    type Breakage is
      (None, Check_Before_Block, Move_Ignores_Mark, Meet_Trusts_Stage, Unmark_Any_Generation);

    type State is record
        Kind      : Slot_Kind := Right_R2;
        Entry_Gen : Generation := R2_Gen;
        Marks     : Count := 0;          -- the entry's Receivers mark
        R         : Receiver_Array := [others => <>];
        Mover     : Mover_Step := Not_Yet;
        Closer    : Closer_Step := Not_Yet;
        E2_Ended  : Boolean := False;
    end record;

    Initial : constant State := (others => <>);

    function Marked_At (S : State; G : Generation) return Count is
      ((if S.R (1).Marked and then S.R (1).Target = G then 1 else 0)
       + (if S.R (2).Marked and then S.R (2).Target = G then 1 else 0));

    function Invariant (S : State) return Boolean is
      ((if S.Kind = Vacant then S.Marks = 0 else S.Marks = Marked_At (S, S.Entry_Gen))
       and then (S.Kind = Right_R2) = (S.Entry_Gen = R2_Gen and then S.Kind /= Vacant)
       and then (for all I in Receiver_Id =>
                   (if S.R (I).Marked then S.R (I).Step in Blocked | Returned)
                   -- A receiver found only a generation the slot has had.
                   and then (if S.R (I).Target = R4_Gen then S.Entry_Gen = R4_Gen)
                   -- A blocked receiver's right is in its table, marked by it,
                   -- or was closed and its end is coming.
                   and then (if S.R (I).Step = Blocked then
                               (S.Kind /= Vacant and then S.Entry_Gen = S.R (I).Target
                                and then S.R (I).Marked)
                               or else (S.R (I).Target = R2_Gen and then S.Closer = Dropped))
                   and then (if S.E2_Ended then
                               not (S.R (I).Step = Blocked and then S.R (I).Target = R2_Gen))));

    function Can_Look (S : State; I : Receiver_Id) return Boolean is (S.R (I).Step = Idle);
    procedure Look (S : in out State; I : Receiver_Id)
      with Pre  => Invariant (S) and then Can_Look (S, I),
           Post => Invariant (S);

    function Can_Block (S : State; I : Receiver_Id) return Boolean is (S.R (I).Step = Looked);
    procedure Block (S : in out State; I : Receiver_Id; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Block (S, I),
           Post => (if Mode = None then Invariant (S));

    function Can_Wake (S : State; I : Receiver_Id) return Boolean is (S.R (I).Step = Blocked);
    procedure Wake (S : in out State; I : Receiver_Id)
      with Pre  => Invariant (S) and then Can_Wake (S, I),
           Post => Invariant (S);

    function Can_Unmark (S : State; I : Receiver_Id) return Boolean is (S.R (I).Step = Returned);
    procedure Unmark (S : in out State; I : Receiver_Id; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Unmark (S, I),
           Post => (if Mode = None then Invariant (S));

    -- The call carrying R2 checks its handles when it is made (Stage,
    -- table lock): a marked R2 is refused Busy at once.
    function Can_Stage (S : State) return Boolean is (S.Mover = Not_Yet);
    procedure Stage (S : in out State)
      with Pre  => Invariant (S) and then Can_Stage (S),
           Post => Invariant (S);

    function Can_Meet (S : State) return Boolean is (S.Mover = Staged);
    procedure Meet (S : in out State; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Meet (S),
           Post => (if Mode = None then Invariant (S))
                   and then (if Mode = None and then S.Mover = Moved then
                               (for all I in Receiver_Id =>
                                  (if S'Old.R (I).Step = Blocked
                                   then S'Old.R (I).Target /= R2_Gen
                                        or else S'Old.Closer = Dropped)));

    function Can_Drop (S : State) return Boolean is
      (S.Closer = Not_Yet and then S.Kind = Right_R2);
    procedure Close_Drop (S : in out State)
      with Pre  => Invariant (S) and then Can_Drop (S),
           Post => Invariant (S);

    function Can_End (S : State) return Boolean is (S.Closer = Dropped);
    procedure Close_End (S : in out State)
      with Pre  => Invariant (S) and then Can_End (S),
           Post => Invariant (S);

    function Can_Reuse (S : State) return Boolean is
      (S.Kind = Vacant and then S.Entry_Gen = R2_Gen);
    procedure Reuse (S : in out State)
      with Pre  => Invariant (S) and then Can_Reuse (S),
           Post => Invariant (S);

end Receive_Move;
