-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The intrusive lists an endpoint's waiters are kept in (IPC revision 2,
-- S2): circular, doubly linked through each thread's own links, so every
-- operation is O(1) and allocates nothing.
--
-- @description
-- Two kinds of list, each a thread's own pair of links:
--
-- * Queue lists, one per (process, list slot): the process's threads
--   waiting at one endpoint, oldest first. The oldest is the process's
--   representative there. Which endpoint a list slot serves is
--   Endpoints' List_Endpoint (S2b, PLAN-V2 12.7): a process waits at no
--   more endpoints than it has threads, so List_Slots of them suffice.
-- * Ring lists, one per endpoint: the representatives, in the order the
--   endpoint serves their processes.
--
-- A thread is in at most one list of each kind. A list is named by its
-- head; its tail is the head's predecessor, so no tail is stored.
--
-- The model (ghost): each listed thread's position from the head (Pos) and
-- each list's length (Len). Valid ties the links to it: a thread's
-- successor is the one at the next position (the head after the last),
-- its predecessor the one before, and no two threads of a list share a
-- position. Every operation states its effect on the model.
--
-- Proved (gnatprove level 2, tests/endpoints): absence of run-time errors;
-- every operation keeps Valid; Insert_Tail appends at the end and moves
-- nobody; Remove closes the gap (later threads move up one, earlier ones
-- stay); Replace puts a new thread at the old one's position; no operation
-- changes another list.
--
-- Assumed (not proved): the kernel serializes the operations on each
-- endpoint's lists (the endpoint's lock) and never runs two on one thread's
-- links at once (a thread waits at one endpoint at a time).
-------------------------------------------------------------------------------
pragma Ada_2022;

package Endpoint_Lists with SPARK_Mode is

    ---------------------------------------------------------------------------
    -- Threads and lists
    ---------------------------------------------------------------------------
    -- A kernel thread (Process.ThreadID); None is no thread.
    type Node is range 0 .. 1023;
    None : constant Node := 0;
    subtype Real_Node is Node range 1 .. Node'Last;

    -- An endpoint (S2b: an endpoint object id, Endpoint_ABI.Max_Endpoint_Id
    -- of them; 1 .. Process_Count are the processes' default endpoints, id
    -- = PID), a process (a PID), and a process's list slot (one per thread
    -- slot, Thread_Slots).
    Endpoint_Count : constant := 4096;
    Process_Count  : constant := 255;
    List_Slots     : constant := 128;
    type Endpoint_Id is range 1 .. Endpoint_Count;
    type Process_Id is range 1 .. Process_Count;
    type List_Slot is range 0 .. List_Slots - 1;

    type Kind is (Queue, Ring);

    -- Every list, both kinds, in one range: a queue list per (process,
    -- list slot), then a ring list per endpoint. No_List: in no list.
    Queue_Lists : constant := Process_Count * List_Slots;
    type List_Ref is range 0 .. Queue_Lists + Endpoint_Count;
    No_List : constant List_Ref := 0;
    subtype Real_List is List_Ref range 1 .. List_Ref'Last;
    subtype Queue_List is Real_List range 1 .. Queue_Lists;
    subtype Ring_List is Real_List range Queue_Lists + 1 .. Real_List'Last;

    function Queue_Of (P : Process_Id; S : List_Slot) return Queue_List is
      (Queue_List ((List_Ref (P) - 1) * List_Slots + List_Ref (S) + 1));
    function Ring_Of (E : Endpoint_Id) return Ring_List is
      (Ring_List (Queue_Lists + List_Ref (E)));
    function Process_Of (L : Queue_List) return Process_Id is
      (Process_Id ((L - 1) / List_Slots + 1));
    function Slot_Of (L : Queue_List) return List_Slot is
      (List_Slot ((L - 1) mod List_Slots));
    function Endpoint_Of_Ring (L : Ring_List) return Endpoint_Id is
      (Endpoint_Id (L - Queue_Lists));

    -- L is a list of kind K.
    function Fits (K : Kind; L : Real_List) return Boolean is
      (case K is
          when Queue => L in Queue_List,
          when Ring  => L in Ring_List);

    ---------------------------------------------------------------------------
    -- State (changed only through the operations below)
    ---------------------------------------------------------------------------
    type Link_Array  is array (Kind, Real_Node) of Node;
    type Owner_Array is array (Kind, Real_Node) of List_Ref;
    type Head_Array  is array (Real_List) of Node;

    Next  : Link_Array  := [others => [others => None]];
    Prev  : Link_Array  := [others => [others => None]];
    Owner : Owner_Array := [others => [others => No_List]];
    Head  : Head_Array  := [others => None];

    -- The model.
    type Pos_Array is array (Kind, Real_Node) of Natural with Ghost;
    type Len_Array is array (Real_List) of Natural with Ghost;
    Pos : Pos_Array := [others => [others => 0]] with Ghost;
    Len : Len_Array := [others => 0] with Ghost;

    -- The kind of every list.
    function Kind_Of (L : Real_List) return Kind is
      (if L in Queue_List then Queue else Ring);

    -- How many threads of kind K are in list L, among threads 1 .. Upto.
    function Count_In
      (O : Owner_Array; K : Kind; L : List_Ref; Upto : Node) return Natural
    is
      (if Upto = None then 0
       else Count_In (O, K, L, Upto - 1) + (if O (K, Upto) = L then 1 else 0))
    with
        Ghost,
        Subprogram_Variant => (Decreases => Upto),
        Post => Count_In'Result <= Natural (Upto);

    ---------------------------------------------------------------------------
    -- The invariant, in parts, over a snapshot of the state (so the proofs
    -- can state it of the state before an operation too)
    ---------------------------------------------------------------------------
    type Snapshot is record
        Nx, Pv : Link_Array;
        O      : Owner_Array;
        Hd     : Head_Array;
        Ps     : Pos_Array;
        Ln     : Len_Array;
    end record with Ghost;

    function Now return Snapshot is ((Next, Prev, Owner, Head, Pos, Len))
    with Ghost;

    -- A listed thread: a list of its kind, a position inside it, and links
    -- to its neighbours by position.
    function Node_Ok (S : Snapshot; K : Kind; N : Real_Node) return Boolean is
      (if S.O (K, N) /= No_List then
          Fits (K, S.O (K, N))
          and then S.Ps (K, N) < S.Ln (S.O (K, N))
          and then S.Nx (K, N) /= None
          and then S.O (K, S.Nx (K, N)) = S.O (K, N)
          and then (if S.Ps (K, N) + 1 < S.Ln (S.O (K, N))
                    then S.Ps (K, S.Nx (K, N)) = S.Ps (K, N) + 1
                    else S.Nx (K, N) = S.Hd (S.O (K, N)))
          and then S.Pv (K, N) /= None
          and then S.O (K, S.Pv (K, N)) = S.O (K, N)
          and then S.Nx (K, S.Pv (K, N)) = N
          and then (if S.Ps (K, N) > 0
                    then S.Ps (K, S.Pv (K, N)) = S.Ps (K, N) - 1
                    else S.Ps (K, S.Pv (K, N)) = S.Ln (S.O (K, N)) - 1))
    with Ghost;

    -- A list: a head exactly when it is not empty, at position 0.
    function Head_Ok (S : Snapshot; L : Real_List) return Boolean is
      ((S.Hd (L) = None) = (S.Ln (L) = 0)
       and then (if S.Hd (L) /= None then
                    S.O (Kind_Of (L), S.Hd (L)) = L
                    and then S.Ps (Kind_Of (L), S.Hd (L)) = 0))
    with Ghost;

    -- No other thread of N's list has N's position.
    function Alone_At (S : Snapshot; K : Kind; N : Real_Node) return Boolean is
      (for all M in Real_Node =>
         (if S.O (K, N) /= No_List and then S.O (K, M) = S.O (K, N)
             and then S.Ps (K, M) = S.Ps (K, N)
          then M = N))
    with Ghost;

    function Nodes_Ok (S : Snapshot) return Boolean is
      (for all K in Kind => (for all N in Real_Node => Node_Ok (S, K, N)))
    with Ghost;

    function Heads_Ok (S : Snapshot) return Boolean is
      (for all L in Real_List => Head_Ok (S, L))
    with Ghost;

    function Distinct_Ok (S : Snapshot) return Boolean is
      (for all K in Kind => (for all N in Real_Node => Alone_At (S, K, N)))
    with Ghost;

    -- The links, heads and positions agree.
    function Shape_Ok (S : Snapshot) return Boolean is
      (Nodes_Ok (S) and then Heads_Ok (S) and then Distinct_Ok (S))
    with Ghost;

    -- Each list's length is how many threads it holds (so a list never
    -- holds more than every thread, and its length never overflows).
    function Counted (S : Snapshot) return Boolean is
      (for all L in Real_List => S.Ln (L) = Count_In (S.O, Kind_Of (L), L, Real_Node'Last))
    with Ghost;

    function Valid_In (S : Snapshot) return Boolean is
      (Shape_Ok (S) and then Counted (S))
    with Ghost;

    function Valid return Boolean is (Valid_In (Now))
    with Ghost;

    ---------------------------------------------------------------------------
    -- Operations (each O(1): no loop)
    ---------------------------------------------------------------------------
    -- N joins the end of list L (kind K).
    procedure Insert_Tail (K : Kind; L : Real_List; N : Real_Node)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid and then Fits (K, L) and then Owner (K, N) = No_List,
        Post   => Valid
                  and then Owner (K, N) = L
                  and then Pos (K, N) = Len'Old (L)
                  and then Len (L) = Len'Old (L) + 1
                  and then (if Head'Old (L) = None then Head (L) = N
                            else Head (L) = Head'Old (L))
                  and then (for all M in Real_Node =>
                              (if M /= N then
                                  Owner (K, M) = Owner'Old (K, M)
                                  and then Pos (K, M) = Pos'Old (K, M)))
                  and then (for all M in Real_List =>
                              (if M /= L then Head (M) = Head'Old (M)))
                  and then (for all M in Real_List =>
                              (if M /= L then Len (M) = Len'Old (M)))
                  and then (for all J in Kind =>
                              (for all M in Real_Node =>
                                 (if J /= K then Owner (J, M) = Owner'Old (J, M))))
                  and then (for all J in Kind =>
                              (for all M in Real_Node =>
                                 (if J /= K then Pos (J, M) = Pos'Old (J, M))));

    -- N leaves list L: the threads behind it move up one; with N the
    -- head, its successor is the head now.
    procedure Remove (K : Kind; L : Real_List; N : Real_Node)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid and then Fits (K, L) and then Owner (K, N) = L,
        Post   => Valid
                  and then Owner (K, N) = No_List
                  and then Len (L) = Len'Old (L) - 1
                  and then (for all M in Real_Node =>
                              (if M /= N and then Owner'Old (K, M) = L then
                                  Owner (K, M) = L
                                  and then Pos (K, M) =
                                    (if Pos'Old (K, M) > Pos'Old (K, N)
                                     then Pos'Old (K, M) - 1 else Pos'Old (K, M))))
                  and then (if Head'Old (L) = N then
                               Head (L) = (if Next'Old (K, N) = N then None
                                           else Next'Old (K, N))
                            else Head (L) = Head'Old (L))
                  and then (if Next'Old (K, N) /= N then Head (L) /= None)
                  and then (for all M in Real_Node =>
                              (if M /= N and then Owner'Old (K, M) /= L then
                                  Owner (K, M) = Owner'Old (K, M)
                                  and then Pos (K, M) = Pos'Old (K, M)))
                  and then (for all M in Real_List =>
                              (if M /= L then Head (M) = Head'Old (M)))
                  and then (for all M in Real_List =>
                              (if M /= L then Len (M) = Len'Old (M)))
                  and then (for all J in Kind =>
                              (for all M in Real_Node =>
                                 (if J /= K then Owner (J, M) = Owner'Old (J, M))))
                  and then (for all J in Kind =>
                              (for all M in Real_Node =>
                                 (if J /= K then Pos (J, M) = Pos'Old (J, M))));

    -- Fresh takes Old's place in list L: same position, same neighbours.
    procedure Replace (K : Kind; L : Real_List; Old, Fresh : Real_Node)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid and then Fits (K, L) and then Owner (K, Old) = L
                  and then Owner (K, Fresh) = No_List,
        Post   => Valid
                  and then Owner (K, Old) = No_List
                  and then Owner (K, Fresh) = L
                  and then Pos (K, Fresh) = Pos'Old (K, Old)
                  and then Len = Len'Old
                  and then (if Head'Old (L) = Old then Head (L) = Fresh
                            else Head (L) = Head'Old (L))
                  and then (for all M in Real_Node =>
                              (if M /= Old and then M /= Fresh then
                                  Owner (K, M) = Owner'Old (K, M)
                                  and then Pos (K, M) = Pos'Old (K, M)))
                  and then (for all M in Real_List =>
                              (if M /= L then Head (M) = Head'Old (M)))
                  and then (for all M in Real_List =>
                              (if M /= L then Len (M) = Len'Old (M)))
                  and then (for all J in Kind =>
                              (for all M in Real_Node =>
                                 (if J /= K then Owner (J, M) = Owner'Old (J, M))))
                  and then (for all J in Kind =>
                              (for all M in Real_Node =>
                                 (if J /= K then Pos (J, M) = Pos'Old (J, M))));

    ---------------------------------------------------------------------------
    -- What clients may learn of the invariant, one thread or list at a time
    -- (its quantified parts, unfolded together, defeat the provers).
    ---------------------------------------------------------------------------
    procedure Lemma_Linked (K : Kind; N : Real_Node)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid,
        Post   => Node_Ok (Now, K, N);

    procedure Lemma_Headed (L : Real_List)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid,
        Post   => Head_Ok (Now, L);

    -- Every head belongs to its list, at position 0, and is the only one
    -- there.
    procedure Lemma_Heads
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid,
        Post   => (for all L in Real_List =>
                     (if Head (L) /= None then
                         Owner (Kind_Of (L), Head (L)) = L
                         and then Pos (Kind_Of (L), Head (L)) = 0))
                  and then (for all K in Kind =>
                              (for all N in Real_Node =>
                                 (if Owner (K, N) /= No_List and then Pos (K, N) = 0
                                  then Head (Owner (K, N)) = N)));

    -- An empty list holds nobody.
    procedure Lemma_Empty (L : Real_List)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid and then Head (L) = None,
        Post   => (for all N in Real_Node => Owner (Kind_Of (L), N) /= L);

    -- A thread is its list's only one exactly when it is its own successor.
    procedure Lemma_Alone (K : Kind; N : Real_Node)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid and then Owner (K, N) /= No_List,
        Post   => (Next (K, N) = N) = (Len (Owner (K, N)) = 1)
                  and then (if Next (K, N) = N then Head (Owner (K, N)) = N
                            else Next (K, N) /= N and then Next (K, N) /= None
                                 and then Owner (K, Next (K, N)) = Owner (K, N));

    -- Two threads of one list are at different positions.
    procedure Lemma_Distinct (K : Kind; M, N : Real_Node)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid and then Owner (K, N) /= No_List and then Owner (K, M) = Owner (K, N)
                  and then M /= N,
        Post   => Pos (K, M) /= Pos (K, N);

    -- Every thread of list L is at a position below L's length, and no two
    -- share one.
    procedure Lemma_Positions (K : Kind; L : Real_List)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid,
        Post   => (for all N in Real_Node => (if Owner (K, N) = L then Pos (K, N) < Len (L)))
                  and then (for all M in Real_Node =>
                              (for all N in Real_Node =>
                                 (if Owner (K, M) = L and then Owner (K, N) = L and then M /= N
                                  then Pos (K, M) /= Pos (K, N))));

    -- A list never holds more than every thread.
    procedure Lemma_Len_Bound (L : Real_List)
    with
        Ghost,
        Global => (Proof_In => (Next, Prev, Owner, Head, Pos, Len)),
        Pre    => Valid,
        Post   => Len (L) <= Natural (Real_Node'Last);

end Endpoint_Lists;
