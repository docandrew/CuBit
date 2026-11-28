-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Endpoints (IPC revision 2, S2): the meeting points of Call and Send. An
-- endpoint holds only blocked threads, never messages; this unit is how it
-- keeps the callers that wait for a receiver, fairly between processes.
--
-- @description
-- Fair waiting (PLAN-V2 1.2, review M5). The callers waiting at an endpoint
-- are grouped by process with no allocation:
--
-- * a process's first waiting thread is its representative in the
--   endpoint's ring (Endpoint_Lists' ring list);
-- * its other waiting threads queue behind the representative, oldest
--   first (its queue list);
-- * Take serves the process at the head of the ring: its oldest thread
--   leaves, and if the process has more waiting, the next one becomes its
--   representative at the tail of the ring. So processes take turns, one
--   call each, whatever their number of threads.
--
-- Every operation is O(1) (no loop) and allocates nothing.
--
-- An endpoint ends when its last receive right closes (S2: its process
-- exits): Close marks it Ended, after which Wait is refused, and the
-- kernel takes every waiter (Take, in chunks of its choosing) to wake it
-- with Ended. Reopen makes an ended, empty endpoint usable again (its
-- process slot's next life).
--
-- Proved (gnatprove level 2, tests/endpoints):
-- * absence of run-time errors; Valid (Endpoint_Lists') and Reps_Valid
--   (the ring holds exactly each waiting process's oldest thread) are kept;
-- * Wait adds exactly the caller, Take and Cancel remove exactly one
--   thread, and no other thread's place (endpoint, process) changes;
-- * one process cannot starve another (Turn): a waiting process's turn,
--   its representative's place in the ring, never grows while it waits;
--   every Take that serves another process brings it one place closer;
--   so a waiting process is served within as many Takes as there are
--   processes waiting ahead of it (fewer than Process_Count), however many
--   threads the others have;
-- * Ended reaches every waiter: an ended endpoint admits no waiter, and an
--   empty one (Is_Empty) has no thread waiting at it.
--
-- Assumed (not proved): the kernel serializes operations on one endpoint
-- (its lock) and passes a thread that is not waiting to Wait.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Endpoint_Lists; use Endpoint_Lists;

package Endpoints with SPARK_Mode is

    subtype Thread_Ref is Endpoint_Lists.Node;
    subtype Waiter is Endpoint_Lists.Real_Node;
    subtype Endpoint is Endpoint_Lists.Endpoint_Id;
    subtype Process is Endpoint_Lists.Process_Id;

    type Ended_Array is array (Endpoint) of Boolean;
    -- Endpoints start ended: Reopen opens a process's own at its start.
    Ended : Ended_Array := [others => True];

    ---------------------------------------------------------------------------
    -- Views
    ---------------------------------------------------------------------------
    -- T waits at E.
    function Waits_At (T : Waiter; E : Endpoint) return Boolean is
      (Owner (Queue, T) in Queue_List
       and then Endpoint_Of (Owner (Queue, T)) = E);

    function Waiting (T : Waiter) return Boolean is
      (Owner (Queue, T) /= No_List);

    -- P's representative at E: its oldest waiting thread, or None.
    function Rep (E : Endpoint; P : Process) return Thread_Ref is
      (Head (Queue_Of (E, P)));

    -- P's turn at E: how many processes are served before it.
    function Turn (E : Endpoint; P : Process) return Natural is
      (Pos (Ring, Rep (E, P)))
    with Ghost, Pre => Rep (E, P) /= None;

    -- How many processes wait at E.
    function Processes_Waiting (E : Endpoint) return Natural is
      (Len (Ring_Of (E)))
    with Ghost;

    function Is_Empty (E : Endpoint) return Boolean is
      (Head (Ring_Of (E)) = None);

    ---------------------------------------------------------------------------
    -- The invariant
    ---------------------------------------------------------------------------
    -- A thread is in a ring exactly when it heads its queue: the ring of its
    -- queue's endpoint. Each queue's head is in its endpoint's ring.
    function Rep_Ok (O : Owner_Array; H : Head_Array; N : Real_Node) return Boolean is
      ((O (Queue, N) = No_List or else O (Queue, N) in Queue_List)
       and then
       (if O (Ring, N) /= No_List then
           O (Queue, N) in Queue_List
           and then O (Ring, N) = Ring_Of (Endpoint_Of (O (Queue, N)))
           and then H (O (Queue, N)) = N)
       and then
       (if O (Queue, N) /= No_List and then H (O (Queue, N)) = N
        then O (Ring, N) /= No_List))
    with Ghost;

    function Reps_Valid return Boolean is
      (for all N in Real_Node => Rep_Ok (Owner, Head, N))
    with Ghost;

    function Invariant return Boolean is (Valid and then Reps_Valid)
    with Ghost;

    -- Nobody waits at an ended endpoint but who waited when it ended.
    -- (Wait's precondition; Close and Take keep it trivially.)

    ---------------------------------------------------------------------------
    -- Frames
    ---------------------------------------------------------------------------
    -- Every thread but T waits where it waited (Owner_Old: before).
    function Others_Wait_As_Before (T : Waiter; Owner_Old : Owner_Array) return Boolean is
      (for all N in Real_Node =>
         (if N /= T then Owner (Queue, N) = Owner_Old (Queue, N)))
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
        Post => Rep (E, Next_Process'Result) = Head (Ring_Of (E));

    ---------------------------------------------------------------------------
    -- Operations (O(1) each)
    ---------------------------------------------------------------------------
    -- Caller T of process P waits at E, behind P's other waiting threads.
    -- Nobody else's turn changes; a process new at E is served last.
    procedure Wait (E : Endpoint; P : Process; T : Waiter)
    with
        Global => (Proof_In => Ended, In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Invariant and then not Ended (E) and then not Waiting (T)
                  and then Owner (Ring, T) = No_List,
        Post   => Invariant
                  and then Waits_At (T, E) and then Owner (Queue, T) = Queue_Of (E, P)
                  and then Others_Wait_As_Before (T, Owner'Old)
                  and then (for all Q in Process =>
                              (if Head'Old (Queue_Of (E, Q)) /= None then
                                  Rep (E, Q) = Head'Old (Queue_Of (E, Q))
                                  and then Turn (E, Q) = Pos'Old (Ring, Head'Old (Queue_Of (E, Q)))))
                  and then (if Head'Old (Queue_Of (E, P)) = None then
                               Rep (E, P) = T
                               and then Turn (E, P) = Len'Old (Ring_Of (E)));

    -- The next caller at E (not empty): the oldest thread of the process
    -- whose turn it is. It no longer waits. That process, if it has more
    -- waiting, goes to the back; every other waiting process moves up one.
    procedure Take (E : Endpoint; T : out Waiter)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Invariant and then not Is_Empty (E),
        Post   => Invariant
                  and then Owner'Old (Queue, T) in Queue_List
                  and then Endpoint_Of (Owner'Old (Queue, T)) = E and then not Waiting (T)
                  and then T = Head'Old (Ring_Of (E))
                  and then Others_Wait_As_Before (T, Owner'Old)
                  and then (for all Q in Process =>
                              (if Head'Old (Queue_Of (E, Q)) /= None and then Head'Old (Queue_Of (E, Q)) /= T then
                                  Rep (E, Q) = Head'Old (Queue_Of (E, Q))
                                  and then Turn (E, Q) = Pos'Old (Ring, Head'Old (Queue_Of (E, Q))) - 1));

    -- The process whose turn it was was served something else (one of its
    -- queued requests, S2 review 5): it goes to the back of the ring with
    -- its call still waiting, so it gets one item per turn. No thread
    -- moves; every other waiting process comes one place closer.
    procedure Rotate (E : Endpoint)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Invariant and then not Is_Empty (E),
        Post   => Invariant
                  and then (for all N in Real_Node => Owner (Queue, N) = Owner'Old (Queue, N))
                  and then (for all M in Queue_List => Head (M) = Head'Old (M))
                  and then Owner (Ring, Head'Old (Ring_Of (E))) = Ring_Of (E)
                  and then Pos (Ring, Head'Old (Ring_Of (E))) = Len (Ring_Of (E)) - 1
                  and then (for all Q in Process =>
                              (if Head'Old (Queue_Of (E, Q)) /= None
                                  and then Head'Old (Queue_Of (E, Q)) /= Head'Old (Ring_Of (E))
                               then Turn (E, Q) = Pos'Old (Ring, Head'Old (Queue_Of (E, Q))) - 1));

    -- T, waiting at E for process P, gives up (its deadline, its death).
    -- No process's turn grows; P keeps its turn if it still waits.
    procedure Cancel (E : Endpoint; P : Process; T : Waiter)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Invariant and then Owner (Queue, T) = Queue_Of (E, P),
        Post   => Invariant
                  and then not Waiting (T)
                  and then Others_Wait_As_Before (T, Owner'Old)
                  and then (for all Q in Process =>
                              (if Head'Old (Queue_Of (E, Q)) /= None and then Rep (E, Q) /= None then
                                  Turn (E, Q) <= Pos'Old (Ring, Head'Old (Queue_Of (E, Q)))))
                  and then (for all Q in Process =>
                              (if Q /= P then Rep (E, Q) = Head'Old (Queue_Of (E, Q))));

    -- E's last receive right closed: no caller waits at it from now on.
    procedure Close (E : Endpoint)
    with
        Global => (In_Out => Ended),
        Post   => Ended (E)
                  and then (for all D in Endpoint => (if D /= E then Ended (D) = Ended'Old (D)));

    -- An ended, empty endpoint opens again (its process slot's next life).
    procedure Reopen (E : Endpoint)
    with
        Global => (Proof_In => Head, In_Out => Ended),
        Pre    => Is_Empty (E),
        Post   => not Ended (E)
                  and then (for all D in Endpoint => (if D /= E then Ended (D) = Ended'Old (D)));

    -- An empty endpoint has nobody waiting: once Close'd and drained with
    -- Take, every caller that waited there has been taken.
    procedure Lemma_Empty_Means_None_Waits (E : Endpoint)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Invariant and then Is_Empty (E),
        Post   => (for all N in Real_Node => not Waits_At (N, E));

end Endpoints;
