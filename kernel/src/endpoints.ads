-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Endpoints (IPC revision 2, S2 and S2b): the meeting points of Call and
-- Send. An endpoint holds only blocked threads, never messages; this unit
-- is how it keeps the callers that wait for a receiver, fairly between
-- processes, and how Revoke finds the ones it cuts off.
--
-- @description
-- Fair waiting (PLAN-V2 1.2, review M5). The callers waiting at an endpoint
-- are grouped by process with no allocation:
--
-- * a process's waiting threads at an endpoint queue in one of its list
--   slots (List_Endpoint (P, S) names the endpoint; the slot is claimed by
--   its first waiting thread and freed by its last), oldest first;
-- * the oldest is the process's representative in the endpoint's ring;
-- * Take serves the process at the head of the ring: its oldest thread
--   leaves, and if the process has more waiting, the next one becomes its
--   representative at the tail of the ring. So processes take turns, one
--   call each, whatever their number of threads.
--
-- Revoke (S2b, PLAN-V2 12.6, 12.7). Each endpoint has a send generation
-- Gen, and each waiting caller the Stamp it joined with (Gen then; the
-- kernel admits only a caller whose capability carries Gen). A caller is
-- stale when Stamp < Gen. Revoke advances Gen and sets First_Live to
-- None: the ring's part before First_Live is its stale part, which holds
-- every process with a stale caller. Revoke changes no list, so it is
-- O(1) and keeps the order. The revoker's walk (Walk_Visit) takes the
-- stale part's tail process: a stale representative leaves (the kernel
-- wakes it Revoked) and its successor takes its place; a fresh one means
-- its process has no stale caller, and First_Live moves back to it. A
-- Take whose head is stale refuses it instead (Refuse_Stale), the same
-- way, so no stale caller is ever met.
--
-- Every operation is O(1) but for one scan of the joining process's
-- List_Slots entries (Wait), and allocates nothing. Callers and
-- Ring_Processes count, in O(1), the callers and processes waiting.
--
-- An endpoint ends when its receive right closes: Close marks it Ended,
-- after which Wait is refused, and the kernel takes every waiter (Take,
-- Refuse_Stale, Cancel, in chunks of its choosing) to wake it with Ended.
-- Reopen makes an ended, empty endpoint usable again (its next life).
--
-- Proved (gnatprove level 2, tests/endpoints):
-- * absence of run-time errors; Valid (Endpoint_Lists') and Reps_Valid
--   are kept: the ring holds exactly each waiting process's oldest
--   thread; List_Endpoint names an endpoint exactly for the non-empty
--   queues, and each endpoint at most once per process; the counters equal
--   the callers and processes waiting;
-- * the stale prefix: stamps never exceed Gen, never decrease from a
--   queue's head to its tail, and every stale representative lies before
--   First_Live, which is None or in the ring;
-- * Wait adds exactly the caller; Take, Refuse_Stale, Cancel and a
--   Walk_Visit that wakes remove exactly one thread; no other thread's
--   place (its queue and endpoint) changes;
-- * one process cannot starve another (Turn): a waiting representative's
--   place in the ring never grows; every Take that serves another process
--   brings it one place closer;
-- * no stale caller is met (Take's precondition), and once the stale part
--   is empty no stale caller waits (Lemma_No_Stale);
-- * Ended reaches every waiter: an ended endpoint admits no waiter, and an
--   empty one (Is_Empty) has no thread waiting at it.
--
-- Assumed (not proved): the kernel serializes the operations on one
-- endpoint (its lock), and runs every operation that may claim or free one
-- process's list slot (Wait; Take, Refuse_Stale, Cancel and Walk_Visit
-- for that process's caller) under that process's list-slot lock too: two
-- of its threads may join or leave different endpoints at once, and the
-- lock orders a free's stores (the queue's head, then the slot) before
-- another endpoint's claim of the slot and its stores.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Interfaces; use Interfaces;
with Endpoint_Lists; use Endpoint_Lists;

package Endpoints with SPARK_Mode is

    subtype Thread_Ref is Endpoint_Lists.Node;
    subtype Waiter is Endpoint_Lists.Real_Node;
    subtype Endpoint is Endpoint_Lists.Endpoint_Id;
    subtype Process is Endpoint_Lists.Process_Id;
    subtype Slot is Endpoint_Lists.List_Slot;

    -- An endpoint, or none (a free list slot).
    type Endpoint_Or_None is range 0 .. Endpoint_Count;
    No_Endpoint : constant Endpoint_Or_None := 0;

    -- A send generation (Endpoint_Objects.Generation).
    subtype Generation is Unsigned_32;

    -- How many callers, or processes (their representatives), wait at one
    -- endpoint: at most every thread.
    subtype Caller_Count is Natural range 0 .. Natural (Real_Node'Last);

    type Ended_Array is array (Endpoint) of Boolean;
    type List_Map is array (Process, Slot) of Endpoint_Or_None;
    type Generation_Array is array (Endpoint) of Generation;
    type Stamp_Array is array (Real_Node) of Generation;
    type Live_Array is array (Endpoint) of Thread_Ref;
    type Caller_Array is array (Endpoint) of Caller_Count;
    type Ring_Count_Array is array (Endpoint) of Caller_Count;

    -- Endpoints start ended: Reopen opens one at its life's start.
    Ended          : Ended_Array := [others => True];
    List_Endpoint  : List_Map := [others => [others => No_Endpoint]];
    Gen            : Generation_Array := [others => 0];
    Stamp          : Stamp_Array := [others => 0];
    First_Live     : Live_Array := [others => None];
    Callers        : Caller_Array := [others => 0];
    Ring_Processes : Ring_Count_Array := [others => 0];

    ---------------------------------------------------------------------------
    -- Views
    ---------------------------------------------------------------------------
    -- The endpoint queue list L serves (No_Endpoint: a free list slot).
    function Queue_Endpoint (LE : List_Map; L : Queue_List) return Endpoint_Or_None is
      (LE (Process_Of (L), Slot_Of (L)));

    -- T waits at E (by the owners O and the map LE).
    function Waits_In (O : Owner_Array; LE : List_Map; T : Waiter; E : Endpoint) return Boolean is
      (O (Queue, T) in Queue_List
       and then Queue_Endpoint (LE, O (Queue, T)) = Endpoint_Or_None (E));

    function Waits_At (T : Waiter; E : Endpoint) return Boolean is
      (Waits_In (Owner, List_Endpoint, T, E));

    function Waiting (T : Waiter) return Boolean is
      (Owner (Queue, T) /= No_List);

    -- The endpoint T waits at, or No_Endpoint.
    function Endpoint_Of (T : Waiter) return Endpoint_Or_None is
      (if Owner (Queue, T) in Queue_List
       then Queue_Endpoint (List_Endpoint, Owner (Queue, T)) else No_Endpoint);

    function Is_Empty (E : Endpoint) return Boolean is
      (Head (Ring_Of (E)) = None);

    -- The stale part of E's ring is empty: every waiting process is live.
    function Stale_Part_Empty (E : Endpoint) return Boolean is
      (Is_Empty (E) or else First_Live (E) = Head (Ring_Of (E)));

    -- T's call was made with an earlier send generation of E than E's.
    function Is_Stale (T : Waiter; E : Endpoint) return Boolean is
      (Stamp (T) < Gen (E));

    -- P's list slot at E, or a free one, or neither.
    subtype Slot_Or_None is Integer range -1 .. Integer (Slot'Last);
    No_Slot : constant Slot_Or_None := -1;

    function Slot_At (E : Endpoint; P : Process) return Slot_Or_None
    with Post => (if Slot_At'Result = No_Slot then
                    (for all S in Slot => List_Endpoint (P, S) /= Endpoint_Or_None (E))
                  else List_Endpoint (P, Slot (Slot_At'Result)) = Endpoint_Or_None (E));

    function Free_Slot (P : Process) return Slot_Or_None
    with Post => (if Free_Slot'Result = No_Slot then
                    (for all S in Slot => List_Endpoint (P, S) /= No_Endpoint)
                  else List_Endpoint (P, Slot (Free_Slot'Result)) = No_Endpoint);

    ---------------------------------------------------------------------------
    -- The invariant
    ---------------------------------------------------------------------------
    -- A thread is in a ring exactly when it heads its queue: the ring of its
    -- queue's endpoint.
    function Rep_Ok (O : Owner_Array; H : Head_Array; LE : List_Map; N : Real_Node)
      return Boolean is
      ((O (Queue, N) = No_List or else O (Queue, N) in Queue_List)
       and then (O (Ring, N) = No_List or else O (Ring, N) in Ring_List)
       and then
       (if O (Ring, N) /= No_List then
           O (Queue, N) in Queue_List
           and then Queue_Endpoint (LE, O (Queue, N)) /= No_Endpoint
           and then O (Ring, N) = Ring_Of (Endpoint (Queue_Endpoint (LE, O (Queue, N))))
           and then H (O (Queue, N)) = N)
       and then
       (if O (Queue, N) /= No_List and then H (O (Queue, N)) = N
        then O (Ring, N) /= No_List))
    with Ghost;

    function Reps_In (O : Owner_Array; H : Head_Array; LE : List_Map) return Boolean is
      (for all N in Real_Node => Rep_Ok (O, H, LE, N))
    with Ghost;

    -- A list slot names an endpoint exactly while its queue is not empty,
    -- and a process's slots name each endpoint at most once.
    function Slot_Ok (H : Head_Array; LE : List_Map; P : Process; S : Slot) return Boolean is
      ((LE (P, S) /= No_Endpoint) = (H (Queue_Of (P, S)) /= None)
       and then (for all S2 in Slot =>
                   (if S2 /= S and then LE (P, S) /= No_Endpoint then LE (P, S) /= LE (P, S2))))
    with Ghost;

    function Map_In (H : Head_Array; LE : List_Map) return Boolean is
      (for all P in Process => (for all S in Slot => Slot_Ok (H, LE, P, S)))
    with Ghost;

    -- How many threads among 1 .. Upto wait at E.
    function Count_At (O : Owner_Array; LE : List_Map; E : Endpoint; Upto : Node)
      return Natural is
      (if Upto = None then 0
       else Count_At (O, LE, E, Upto - 1) + (if Waits_In (O, LE, Upto, E) then 1 else 0))
    with
        Ghost,
        Subprogram_Variant => (Decreases => Upto),
        Post => Count_At'Result <= Natural (Upto);

    function Counts_Ok return Boolean is
      (for all E in Endpoint =>
         Ring_Processes (E) = Len (Ring_Of (E))
         and then Callers (E) = Count_At (Owner, List_Endpoint, E, Real_Node'Last))
    with Ghost;

    -- Stamps never exceed their endpoint's Gen and never decrease from a
    -- queue's head to its tail (over the given state, so lemmas can state
    -- it of the state before an operation too).
    function Stamp_Bound_In
      (O : Owner_Array; LE : List_Map; St : Stamp_Array; G : Generation_Array; N : Real_Node)
      return Boolean is
      (if O (Queue, N) in Queue_List and then Queue_Endpoint (LE, O (Queue, N)) /= No_Endpoint
       then St (N) <= G (Endpoint (Queue_Endpoint (LE, O (Queue, N)))))
    with Ghost;

    function Stamp_Order_In
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; M, N : Real_Node) return Boolean is
      (if O (Queue, M) /= No_List and then O (Queue, N) = O (Queue, M)
          and then Ps (Queue, M) < Ps (Queue, N)
       then St (M) <= St (N))
    with Ghost;

    function Stamps_In
      (O : Owner_Array; Ps : Pos_Array; LE : List_Map; St : Stamp_Array; G : Generation_Array)
      return Boolean is
      ((for all N in Real_Node => Stamp_Bound_In (O, LE, St, G, N))
       and then (for all M in Real_Node =>
                   (for all N in Real_Node => Stamp_Order_In (O, Ps, St, M, N))))
    with Ghost;

    function Stamps_Ok return Boolean is
      (Stamps_In (Owner, Pos, List_Endpoint, Stamp, Gen))
    with Ghost;

    -- First_Live is None or in its ring, and every stale representative is
    -- in the stale part, before it.
    function Live_In (O : Owner_Array; FL : Live_Array; E : Endpoint) return Boolean is
      (FL (E) = None or else O (Ring, FL (E)) = Ring_Of (E))
    with Ghost;

    function Before_Live_In
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array;
       FL : Live_Array; N : Real_Node) return Boolean is
      (if O (Ring, N) in Ring_List
          and then St (N) < G (Endpoint_Of_Ring (O (Ring, N)))
       then FL (Endpoint_Of_Ring (O (Ring, N))) = None
            or else Ps (Ring, N) < Ps (Ring, FL (Endpoint_Of_Ring (O (Ring, N)))))
    with Ghost;

    function Prefix_In
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array; FL : Live_Array)
      return Boolean is
      ((for all E in Endpoint => Live_In (O, FL, E))
       and then (for all N in Real_Node => Before_Live_In (O, Ps, St, G, FL, N)))
    with Ghost;

    function Prefix_Ok return Boolean is
      (Prefix_In (Owner, Pos, Stamp, Gen, First_Live))
    with Ghost;

    function Reps_Valid return Boolean is
      (Reps_In (Owner, Head, List_Endpoint) and then Map_In (Head, List_Endpoint))
    with Ghost;

    function Invariant return Boolean is
      (Valid and then Reps_Valid and then Counts_Ok and then Stamps_Ok and then Prefix_Ok)
    with Ghost;

    ---------------------------------------------------------------------------
    -- Frames
    ---------------------------------------------------------------------------
    -- Every thread but T waits where it waited (O_Old, LE_Old: before): the
    -- same queue, serving the same endpoint.
    function Others_Wait_As_Before
      (T : Waiter; O_Old : Owner_Array; LE_Old : List_Map) return Boolean is
      (for all N in Real_Node =>
         (if N /= T then
             Owner (Queue, N) = O_Old (Queue, N)
             and then (if O_Old (Queue, N) in Queue_List then
                          Queue_Endpoint (List_Endpoint, O_Old (Queue, N))
                          = Queue_Endpoint (LE_Old, O_Old (Queue, N)))))
    with Ghost;

    -- The thread Take serves next at E (not empty): the representative at
    -- the head of the ring, its process's oldest waiting call.
    function Next_Waiter (E : Endpoint) return Waiter is (Head (Ring_Of (E)))
    with Pre => not Is_Empty (E);

    -- The process whose turn it is at E (not empty): the one Take serves
    -- next (S2 review: its earlier queued messages go first).
    function Next_Process (E : Endpoint) return Process
    with
        Pre  => Invariant and then not Is_Empty (E),
        Post => Owner (Queue, Head (Ring_Of (E))) in Queue_List
                and then Next_Process'Result = Process_Of (Owner (Queue, Head (Ring_Of (E))));

    ---------------------------------------------------------------------------
    -- Operations
    ---------------------------------------------------------------------------
    -- Caller T of process P waits at E, behind P's other waiting threads,
    -- stamped with E's Gen. Joined is False (and nothing changes) only if
    -- P is new at E and has no free list slot, which the kernel rules out
    -- (a process has List_Slots threads). Nobody else's place changes; a
    -- process new at E is served last.
    procedure Wait (E : Endpoint; P : Process; T : Waiter; Joined : out Boolean)
    with
        Global => (Proof_In => Ended,
                   In_Out   => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint, Stamp,
                                First_Live, Callers, Ring_Processes),
                   Input    => Gen),
        Pre    => Invariant and then not Ended (E) and then not Waiting (T)
                  and then Owner (Ring, T) = No_List,
        Post   => Invariant
                  and then (if not Joined then
                               Owner = Owner'Old and then Head = Head'Old
                               and then List_Endpoint = List_Endpoint'Old)
                  and then (if Joined then
                               Waits_At (T, E) and then Process_Of (Owner (Queue, T)) = P
                               and then Stamp (T) = Gen (E)
                               and then Others_Wait_As_Before (T, Owner'Old, List_Endpoint'Old)
                               and then (for all N in Real_Node =>
                                           (if N /= T then
                                               Owner (Ring, N) = Owner'Old (Ring, N)
                                               and then Pos (Ring, N) = Pos'Old (Ring, N)))
                               and then (if Owner (Ring, T) /= No_List then
                                            Owner (Ring, T) = Ring_Of (E)
                                            and then Pos (Ring, T) = Len'Old (Ring_Of (E))));

    -- The next caller at E (not empty), whose head is fresh: the oldest
    -- thread of the process whose turn it is. It no longer waits. That
    -- process, if it has more waiting (fresh too: stamps never decrease
    -- along a queue), goes to the back; every other waiting process moves
    -- up one.
    procedure Take (E : Endpoint; T : out Waiter)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint,
                              First_Live, Callers, Ring_Processes),
                   Input  => (Gen, Stamp)),
        Pre    => Invariant and then not Is_Empty (E)
                  and then not Is_Stale (Head (Ring_Of (E)), E),
        Post   => Invariant
                  and then T = Head'Old (Ring_Of (E))
                  and then Waits_In (Owner'Old, List_Endpoint'Old, T, E)
                  and then not Waiting (T)
                  and then Others_Wait_As_Before (T, Owner'Old, List_Endpoint'Old)
                  and then (for all N in Real_Node =>
                              (if N /= T and then Owner'Old (Ring, N) = Ring_Of (E) then
                                  Owner (Ring, N) = Ring_Of (E)
                                  and then Pos (Ring, N) = Pos'Old (Ring, N) - 1));

    -- E's head (not empty) is stale: it leaves, and its process's next
    -- waiting thread, if any, takes its place in the ring (it stays in the
    -- stale part). The kernel wakes T Revoked. Nobody's place grows.
    procedure Refuse_Stale (E : Endpoint; T : out Waiter)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint,
                              First_Live, Callers, Ring_Processes),
                   Input  => (Gen, Stamp)),
        Pre    => Invariant and then not Is_Empty (E)
                  and then Is_Stale (Head (Ring_Of (E)), E),
        Post   => Invariant
                  and then T = Head'Old (Ring_Of (E))
                  and then Waits_In (Owner'Old, List_Endpoint'Old, T, E)
                  and then Is_Stale (T, E)
                  and then not Waiting (T)
                  and then Others_Wait_As_Before (T, Owner'Old, List_Endpoint'Old)
                  and then (for all N in Real_Node =>
                              (if N /= T and then Owner'Old (Ring, N) = Ring_Of (E)
                               then Owner (Ring, N) = Ring_Of (E)
                                    and then Pos (Ring, N) <= Pos'Old (Ring, N)));

    -- The process whose turn it was was served something else (one of its
    -- queued requests, S2 review 5): it goes to the back of the ring with
    -- its call still waiting, so it gets one item per turn. No thread
    -- moves; every other waiting process comes one place closer. Only
    -- default endpoints rotate, and they are never revoked: E has no stale
    -- part.
    procedure Rotate (E : Endpoint)
    with
        Global => (In_Out   => (Next, Prev, Owner, Head, Pos, Len, First_Live),
                   Input    => (Gen, Stamp, List_Endpoint),
                   Proof_In => (Callers, Ring_Processes)),
        Pre    => Invariant and then not Is_Empty (E) and then Stale_Part_Empty (E),
        Post   => Invariant
                  and then Stale_Part_Empty (E)
                  and then (for all N in Real_Node => Owner (Queue, N) = Owner'Old (Queue, N))
                  and then (for all M in Queue_List => Head (M) = Head'Old (M))
                  and then Owner (Ring, Head'Old (Ring_Of (E))) = Ring_Of (E)
                  and then Pos (Ring, Head'Old (Ring_Of (E))) = Len (Ring_Of (E)) - 1
                  and then (for all N in Real_Node =>
                              (if N /= Head'Old (Ring_Of (E)) and then Owner'Old (Ring, N) = Ring_Of (E)
                               then Owner (Ring, N) = Ring_Of (E)
                                    and then Pos (Ring, N) = Pos'Old (Ring, N) - 1));

    -- T, waiting at E, gives up (its deadline, its death). Its process
    -- keeps its place if it still waits; nobody's place grows.
    procedure Cancel (E : Endpoint; T : Waiter)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint,
                              First_Live, Callers, Ring_Processes),
                   Input  => (Gen, Stamp)),
        Pre    => Invariant and then Waits_At (T, E),
        Post   => Invariant
                  and then not Waiting (T)
                  and then Others_Wait_As_Before (T, Owner'Old, List_Endpoint'Old)
                  and then (for all N in Real_Node =>
                              (if N /= T and then Owner'Old (Ring, N) = Ring_Of (E)
                               then Owner (Ring, N) = Ring_Of (E)
                                    and then Pos (Ring, N) <= Pos'Old (Ring, N)));

    -- Revoke: E's send generation advances to New_Gen; every waiting
    -- process is in the stale part now. No list changes.
    procedure Revoke (E : Endpoint; New_Gen : Generation)
    with
        Global => (In_Out   => (Gen, First_Live),
                   Input    => (Owner, Pos, List_Endpoint, Stamp),
                   Proof_In => (Next, Prev, Head, Len, Callers, Ring_Processes)),
        Pre    => Invariant and then New_Gen > Gen (E),
        Post   => Invariant and then Gen (E) = New_Gen and then First_Live (E) = None
                  and then (for all D in Endpoint =>
                              (if D /= E then Gen (D) = Gen'Old (D)
                                              and then First_Live (D) = First_Live'Old (D)));

    -- One visit of a Revoke's walk at E (its stale part not empty): the
    -- stale part's tail process. A stale representative T leaves (the
    -- kernel wakes it Revoked) and its successor takes its place; a fresh
    -- one (T = None) joins the live part, First_Live moving back to it.
    procedure Walk_Visit (E : Endpoint; T : out Thread_Ref)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint,
                              First_Live, Callers, Ring_Processes),
                   Input  => (Gen, Stamp)),
        Pre    => Invariant and then not Stale_Part_Empty (E),
        Post   => Invariant
                  and then (if T = None then
                               Owner = Owner'Old and then Head = Head'Old
                               and then List_Endpoint = List_Endpoint'Old
                            else
                               Waits_In (Owner'Old, List_Endpoint'Old, T, E)
                               and then Is_Stale (T, E)
                               and then not Waiting (T)
                               and then Others_Wait_As_Before (T, Owner'Old, List_Endpoint'Old));

    -- E's receive right closed: no caller waits at it from now on.
    procedure Close (E : Endpoint)
    with
        Global => (In_Out => Ended),
        Post   => Ended (E)
                  and then (for all D in Endpoint => (if D /= E then Ended (D) = Ended'Old (D)));

    -- An ended, empty endpoint opens again (its next life), with send
    -- generation Life.
    procedure Reopen (E : Endpoint; Life : Generation)
    with
        Global => (In_Out   => (Ended, Gen, First_Live),
                   Input    => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint, Stamp),
                   Proof_In => (Callers, Ring_Processes)),
        Pre    => Invariant and then Is_Empty (E),
        Post   => Invariant and then not Ended (E) and then Gen (E) = Life
                  and then (for all D in Endpoint =>
                              (if D /= E then Ended (D) = Ended'Old (D) and then Gen (D) = Gen'Old (D)));

    ---------------------------------------------------------------------------
    -- Lemmas
    ---------------------------------------------------------------------------
    -- An empty endpoint has nobody waiting: once Close'd and drained,
    -- every caller that waited there has been taken.
    procedure Lemma_Empty_Means_None_Waits (E : Endpoint)
    with
        Ghost,
        Global => (Input    => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint),
                   Proof_In => (Stamp, Gen, First_Live, Callers, Ring_Processes)),
        Pre    => Invariant and then Is_Empty (E),
        Post   => (for all N in Real_Node => not Waits_At (N, E));

    -- Once E's stale part is empty, no stale caller waits there.
    procedure Lemma_No_Stale (E : Endpoint)
    with
        Ghost,
        Global => (Input    => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint, Stamp, Gen,
                                First_Live),
                   Proof_In => (Callers, Ring_Processes)),
        Pre    => Invariant and then Stale_Part_Empty (E),
        Post   => (for all N in Real_Node => (if Waits_At (N, E) then not Is_Stale (N, E)));

end Endpoints;
