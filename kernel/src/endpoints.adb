-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Endpoints: fair waiting of blocked callers, and the stale part Revoke
-- leaves (IPC revision 2, S2 and S2b).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Endpoints with SPARK_Mode is

    ---------------------------------------------------------------------------
    -- Numbering
    ---------------------------------------------------------------------------
    procedure Lemma_Queue_Of (P : Process; S : Slot)
    with Ghost, Global => null,
         Post => Process_Of (Queue_Of (P, S)) = P and then Slot_Of (Queue_Of (P, S)) = S;
    procedure Lemma_Queue_Of (P : Process; S : Slot) is null;

    procedure Lemma_Of_Queue (L : Queue_List)
    with Ghost, Global => null,
         Post => Queue_Of (Process_Of (L), Slot_Of (L)) = L;
    procedure Lemma_Of_Queue (L : Queue_List) is null;

    procedure Lemma_Ring_Of (E : Endpoint)
    with Ghost, Global => null, Post => Endpoint_Of_Ring (Ring_Of (E)) = E;
    procedure Lemma_Ring_Of (E : Endpoint) is null;

    ---------------------------------------------------------------------------
    -- Views
    ---------------------------------------------------------------------------
    function Slot_At (E : Endpoint; P : Process) return Slot_Or_None is
    begin
        for S in Slot loop
            if List_Endpoint (P, S) = Endpoint_Or_None (E) then
                return Slot_Or_None (S);
            end if;
            pragma Loop_Invariant
              (for all S2 in Slot'First .. S => List_Endpoint (P, S2) /= Endpoint_Or_None (E));
        end loop;
        return No_Slot;
    end Slot_At;

    function Free_Slot (P : Process) return Slot_Or_None is
    begin
        for S in Slot loop
            if List_Endpoint (P, S) = No_Endpoint then
                return Slot_Or_None (S);
            end if;
            pragma Loop_Invariant
              (for all S2 in Slot'First .. S => List_Endpoint (P, S2) /= No_Endpoint);
        end loop;
        return No_Slot;
    end Free_Slot;

    ---------------------------------------------------------------------------
    -- The ring-and-queue agreement
    ---------------------------------------------------------------------------
    procedure Lemma_Rep (O : Owner_Array; H : Head_Array; LE : List_Map; N : Real_Node)
    with Ghost, Global => null, Pre => Reps_In (O, H, LE), Post => Rep_Ok (O, H, LE, N);
    procedure Lemma_Rep (O : Owner_Array; H : Head_Array; LE : List_Map; N : Real_Node) is null;

    procedure Lemma_Fold_Reps (O : Owner_Array; H : Head_Array; LE : List_Map)
    with Ghost, Global => null,
         Pre => (for all N in Real_Node => Rep_Ok (O, H, LE, N)), Post => Reps_In (O, H, LE);
    procedure Lemma_Fold_Reps (O : Owner_Array; H : Head_Array; LE : List_Map) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Rep_Ok);
    begin
        null;
    end Lemma_Fold_Reps;

    -- The agreement after an operation that moved only T and F (None, or
    -- the thread that heads T's queue Q after it), changed no queue's head
    -- but Q's, and changed no list slot but those of empty queues.
    procedure Prove_Reps
      (O0, O1 : Owner_Array; H0, H1 : Head_Array; LE0, LE1 : List_Map;
       T : Waiter; F : Node; Q : Queue_List)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O0, H0, LE0)
                and then (for all N in Real_Node =>
                            (if N /= T and then N /= F then
                                O1 (Queue, N) = O0 (Queue, N)
                                and then O1 (Ring, N) = O0 (Ring, N)))
                and then (for all N in Real_Node =>
                            (if N /= T and then N /= F and then O0 (Queue, N) in Queue_List then
                                Queue_Endpoint (LE1, O0 (Queue, N)) = Queue_Endpoint (LE0, O0 (Queue, N))))
                and then (for all M in Queue_List => (if M /= Q then H1 (M) = H0 (M)))
                and then Rep_Ok (O1, H1, LE1, T)
                and then (if F /= None then Rep_Ok (O1, H1, LE1, F))
                and then (for all N in Real_Node =>
                            (if N /= T and then N /= F and then O0 (Queue, N) = Q
                             then (H1 (Q) = N) = (H0 (Q) = N))),
        Post => Reps_In (O1, H1, LE1);

    -- One thread's part of the agreement, kept by such an operation.
    procedure Lemma_Rep_Kept
      (O0, O1 : Owner_Array; H0, H1 : Head_Array; LE0, LE1 : List_Map; Q : Queue_List;
       N : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Rep_Ok (O0, H0, LE0, N)
                and then O1 (Queue, N) = O0 (Queue, N) and then O1 (Ring, N) = O0 (Ring, N)
                and then (if O0 (Queue, N) in Queue_List then
                             Queue_Endpoint (LE1, O0 (Queue, N)) = Queue_Endpoint (LE0, O0 (Queue, N)))
                and then (if O0 (Queue, N) in Queue_List and then O0 (Queue, N) /= Q then
                             H1 (O0 (Queue, N)) = H0 (O0 (Queue, N)))
                and then (if O0 (Queue, N) = Q then (H1 (Q) = N) = (H0 (Q) = N)),
        Post => Rep_Ok (O1, H1, LE1, N);
    procedure Lemma_Rep_Kept
      (O0, O1 : Owner_Array; H0, H1 : Head_Array; LE0, LE1 : List_Map; Q : Queue_List;
       N : Real_Node) is null;

    procedure Prove_Reps
      (O0, O1 : Owner_Array; H0, H1 : Head_Array; LE0, LE1 : List_Map;
       T : Waiter; F : Node; Q : Queue_List) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Reps_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Rep_Ok);
    begin
        for N in Real_Node loop
            if N /= T and then N /= F then
                Lemma_Rep (O0, H0, LE0, N);
                Lemma_Rep_Kept (O0, O1, H0, H1, LE0, LE1, Q, N);
            end if;
            pragma Loop_Invariant (for all M in Real_Node'First .. N => Rep_Ok (O1, H1, LE1, M));
        end loop;
        Lemma_Fold_Reps (O1, H1, LE1);
    end Prove_Reps;

    -- A waiting thread that heads no queue is in no ring.
    procedure Lemma_Follower (O : Owner_Array; H : Head_Array; LE : List_Map; F : Waiter)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O, H, LE) and then O (Queue, F) in Queue_List
                and then H (O (Queue, F)) /= F,
        Post => O (Ring, F) = No_List;

    procedure Lemma_Follower (O : Owner_Array; H : Head_Array; LE : List_Map; F : Waiter) is
    begin
        Lemma_Rep (O, H, LE, F);
    end Lemma_Follower;

    ---------------------------------------------------------------------------
    -- The list-slot map
    ---------------------------------------------------------------------------
    procedure Lemma_Slot (H : Head_Array; LE : List_Map; P : Process; S : Slot)
    with Ghost, Global => null, Pre => Map_In (H, LE), Post => Slot_Ok (H, LE, P, S);
    procedure Lemma_Slot (H : Head_Array; LE : List_Map; P : Process; S : Slot) is
        pragma Unreferenced (H, LE, P, S);
    begin
        null;
    end Lemma_Slot;

    -- The map after an operation that changed list slot (P, S) and its
    -- queue's head at most.
    procedure Prove_Map (H0, H1 : Head_Array; LE0, LE1 : List_Map; P : Process; S : Slot)
    with
        Ghost,
        Global => null,
        Pre  => Map_In (H0, LE0)
                and then (for all P2 in Process =>
                            (for all S2 in Slot =>
                               (if P2 /= P or else S2 /= S then
                                   LE1 (P2, S2) = LE0 (P2, S2)
                                   and then H1 (Queue_Of (P2, S2)) = H0 (Queue_Of (P2, S2)))))
                and then (LE1 (P, S) /= No_Endpoint) = (H1 (Queue_Of (P, S)) /= None)
                and then (if LE1 (P, S) /= No_Endpoint then
                             (for all S2 in Slot => (if S2 /= S then LE1 (P, S2) /= LE1 (P, S)))),
        Post => Map_In (H1, LE1);

    procedure Lemma_Fold_Map (H : Head_Array; LE : List_Map)
    with Ghost, Global => null,
         Pre => (for all P in Process => (for all S in Slot => Slot_Ok (H, LE, P, S))),
         Post => Map_In (H, LE);
    procedure Lemma_Fold_Map (H : Head_Array; LE : List_Map) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Slot_Ok);
    begin
        null;
    end Lemma_Fold_Map;

    -- Slot (P2, S2)'s part of the map after an operation that changed list
    -- slot (P, S) and its queue's head at most.
    procedure Lemma_Slot_Kept
      (H0, H1 : Head_Array; LE0, LE1 : List_Map; P : Process; S : Slot; P2 : Process; S2 : Slot)
    with
        Ghost,
        Global => null,
        Pre  => Slot_Ok (H0, LE0, P2, S2)
                and then (if P2 /= P or else S2 /= S then
                             LE1 (P2, S2) = LE0 (P2, S2)
                             and then H1 (Queue_Of (P2, S2)) = H0 (Queue_Of (P2, S2)))
                and then (for all S3 in Slot =>
                            (if P2 /= P or else S3 /= S then LE1 (P2, S3) = LE0 (P2, S3)))
                and then (if P2 = P and then S2 = S then
                             (LE1 (P, S) /= No_Endpoint) = (H1 (Queue_Of (P, S)) /= None))
                and then (if P2 = P and then LE1 (P, S) /= No_Endpoint then
                             (for all S3 in Slot => (if S3 /= S then LE1 (P, S3) /= LE1 (P, S)))),
        Post => Slot_Ok (H1, LE1, P2, S2);
    procedure Lemma_Slot_Kept
      (H0, H1 : Head_Array; LE0, LE1 : List_Map; P : Process; S : Slot; P2 : Process; S2 : Slot)
    is null;

    procedure Prove_Map (H0, H1 : Head_Array; LE0, LE1 : List_Map; P : Process; S : Slot) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Map_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Slot_Ok);
    begin
        for P2 in Process loop
            for S2 in Slot loop
                Lemma_Slot (H0, LE0, P2, S2);
                Lemma_Slot_Kept (H0, H1, LE0, LE1, P, S, P2, S2);
                pragma Loop_Invariant (for all S3 in Slot'First .. S2 => Slot_Ok (H1, LE1, P2, S3));
            end loop;
            pragma Loop_Invariant
              (for all P3 in Process'First .. P2 => (for all S3 in Slot => Slot_Ok (H1, LE1, P3, S3)));
        end loop;
        Lemma_Fold_Map (H1, LE1);
    end Prove_Map;

    ---------------------------------------------------------------------------
    -- The counters
    ---------------------------------------------------------------------------
    function Bit (B : Boolean) return Natural is (if B then 1 else 0) with Ghost;

    -- Only T may wait somewhere else: E's count changes by T alone.
    procedure Lemma_Count_Change
      (O0 : Owner_Array; LE0 : List_Map; O1 : Owner_Array; LE1 : List_Map;
       T : Waiter; E : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => (for all N in Real_Node =>
                   (if N /= T then Waits_In (O1, LE1, N, E) = Waits_In (O0, LE0, N, E))),
        Post => Count_At (O1, LE1, E, Real_Node'Last) + Bit (Waits_In (O0, LE0, T, E))
                = Count_At (O0, LE0, E, Real_Node'Last) + Bit (Waits_In (O1, LE1, T, E));

    procedure Lemma_Count_Change
      (O0 : Owner_Array; LE0 : List_Map; O1 : Owner_Array; LE1 : List_Map;
       T : Waiter; E : Endpoint) is
    begin
        for I in Real_Node loop
            pragma Loop_Invariant
              (Count_At (O1, LE1, E, I) + (if T <= I then Bit (Waits_In (O0, LE0, T, E)) else 0)
               = Count_At (O0, LE0, E, I) + (if T <= I then Bit (Waits_In (O1, LE1, T, E)) else 0));
        end loop;
    end Lemma_Count_Change;

    -- Every thread but T waits where it waited, and T waits nowhere but at
    -- E, before and after: every other endpoint's count is unchanged, and
    -- E's moves by T.
    procedure Prove_Counts
      (O0 : Owner_Array; LE0 : List_Map; O1 : Owner_Array; LE1 : List_Map;
       T : Waiter; E : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => (for all N in Real_Node =>
                   (if N /= T then
                       O1 (Queue, N) = O0 (Queue, N)
                       and then (if O0 (Queue, N) in Queue_List then
                                    Queue_Endpoint (LE1, O0 (Queue, N))
                                    = Queue_Endpoint (LE0, O0 (Queue, N)))))
                and then (for all D in Endpoint =>
                            (if D /= E then not Waits_In (O0, LE0, T, D)
                                            and then not Waits_In (O1, LE1, T, D))),
        Post => (for all D in Endpoint =>
                   (if D /= E then Count_At (O1, LE1, D, Real_Node'Last)
                                   = Count_At (O0, LE0, D, Real_Node'Last)))
                and then Count_At (O1, LE1, E, Real_Node'Last) + Bit (Waits_In (O0, LE0, T, E))
                         = Count_At (O0, LE0, E, Real_Node'Last) + Bit (Waits_In (O1, LE1, T, E));

    procedure Prove_Counts
      (O0 : Owner_Array; LE0 : List_Map; O1 : Owner_Array; LE1 : List_Map;
       T : Waiter; E : Endpoint) is
    begin
        for D in Endpoint loop
            pragma Assert (for all N in Real_Node =>
                             (if N /= T then Waits_In (O1, LE1, N, D) = Waits_In (O0, LE0, N, D)));
            Lemma_Count_Change (O0, LE0, O1, LE1, T, D);
            pragma Loop_Invariant
              (for all D2 in Endpoint'First .. D =>
                 (if D2 /= E then Count_At (O1, LE1, D2, Real_Node'Last)
                                  = Count_At (O0, LE0, D2, Real_Node'Last)));
            pragma Loop_Invariant
              (if E <= D then
                  Count_At (O1, LE1, E, Real_Node'Last) + Bit (Waits_In (O0, LE0, T, E))
                  = Count_At (O0, LE0, E, Real_Node'Last) + Bit (Waits_In (O1, LE1, T, E)));
        end loop;
    end Prove_Counts;

    ---------------------------------------------------------------------------
    -- The stamps
    ---------------------------------------------------------------------------
    -- Stamps after an operation that moved only T, kept every other
    -- thread's queue, endpoint and stamp, never lowered a Gen, and kept the
    -- order of positions within every queue.
    procedure Prove_Stamps
      (O0 : Owner_Array; Ps0 : Pos_Array; LE0 : List_Map; St0 : Stamp_Array; G0 : Generation_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; LE1 : List_Map; St1 : Stamp_Array; G1 : Generation_Array;
       T : Waiter)
    with
        Ghost,
        Global => null,
        Pre  => Stamps_In (O0, Ps0, LE0, St0, G0)
                and then (for all D in Endpoint => G0 (D) <= G1 (D))
                and then (for all N in Real_Node =>
                            (if N /= T then
                                O1 (Queue, N) = O0 (Queue, N) and then St1 (N) = St0 (N)
                                and then (if O0 (Queue, N) in Queue_List then
                                             Queue_Endpoint (LE1, O0 (Queue, N))
                                             = Queue_Endpoint (LE0, O0 (Queue, N)))))
                and then (for all M in Real_Node =>
                            (for all N in Real_Node =>
                               (if M /= T and then N /= T and then O1 (Queue, M) /= No_List
                                   and then O1 (Queue, N) = O1 (Queue, M)
                                   and then Ps1 (Queue, M) < Ps1 (Queue, N)
                                then Ps0 (Queue, M) < Ps0 (Queue, N))))
                and then Stamp_Bound_In (O1, LE1, St1, G1, T)
                and then (for all M in Real_Node =>
                            (if M /= T and then O1 (Queue, T) /= No_List
                                and then O1 (Queue, M) = O1 (Queue, T)
                             then Ps1 (Queue, M) < Ps1 (Queue, T) and then St1 (M) <= St1 (T))),
        Post => Stamps_In (O1, Ps1, LE1, St1, G1);

    -- A pair with T in it: T is last in its queue and its stamp is the
    -- highest there, or T waits nowhere.
    procedure Lemma_Order_With
      (O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; T, M, N : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => (M = T or else N = T)
                and then (for all K in Real_Node =>
                            (if K /= T and then O1 (Queue, T) /= No_List
                                and then O1 (Queue, K) = O1 (Queue, T)
                             then Ps1 (Queue, K) < Ps1 (Queue, T) and then St1 (K) <= St1 (T))),
        Post => Stamp_Order_In (O1, Ps1, St1, M, N);
    procedure Lemma_Order_With
      (O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; T, M, N : Real_Node) is null;

    procedure Lemma_Bound_Kept
      (O0 : Owner_Array; LE0 : List_Map; St0 : Stamp_Array; G0 : Generation_Array;
       O1 : Owner_Array; LE1 : List_Map; St1 : Stamp_Array; G1 : Generation_Array;
       N : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Stamp_Bound_In (O0, LE0, St0, G0, N)
                and then (for all D in Endpoint => G0 (D) <= G1 (D))
                and then O1 (Queue, N) = O0 (Queue, N) and then St1 (N) = St0 (N)
                and then (if O0 (Queue, N) in Queue_List then
                             Queue_Endpoint (LE1, O0 (Queue, N)) = Queue_Endpoint (LE0, O0 (Queue, N))),
        Post => Stamp_Bound_In (O1, LE1, St1, G1, N);
    procedure Lemma_Bound_Kept
      (O0 : Owner_Array; LE0 : List_Map; St0 : Stamp_Array; G0 : Generation_Array;
       O1 : Owner_Array; LE1 : List_Map; St1 : Stamp_Array; G1 : Generation_Array;
       N : Real_Node) is null;

    procedure Lemma_Order_Kept
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; M, N : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Stamp_Order_In (O0, Ps0, St0, M, N)
                and then O1 (Queue, M) = O0 (Queue, M) and then O1 (Queue, N) = O0 (Queue, N)
                and then St1 (M) = St0 (M) and then St1 (N) = St0 (N)
                and then (if O1 (Queue, M) /= No_List and then O1 (Queue, N) = O1 (Queue, M)
                             and then Ps1 (Queue, M) < Ps1 (Queue, N)
                          then Ps0 (Queue, M) < Ps0 (Queue, N)),
        Post => Stamp_Order_In (O1, Ps1, St1, M, N);
    procedure Lemma_Order_Kept
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; M, N : Real_Node) is null;

    procedure Lemma_Fold_Stamps
      (O : Owner_Array; Ps : Pos_Array; LE : List_Map; St : Stamp_Array; G : Generation_Array)
    with
        Ghost,
        Global => null,
        Pre  => (for all N in Real_Node => Stamp_Bound_In (O, LE, St, G, N))
                and then (for all M in Real_Node =>
                            (for all N in Real_Node => Stamp_Order_In (O, Ps, St, M, N))),
        Post => Stamps_In (O, Ps, LE, St, G);
    procedure Lemma_Fold_Stamps
      (O : Owner_Array; Ps : Pos_Array; LE : List_Map; St : Stamp_Array; G : Generation_Array) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamp_Bound_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamp_Order_In);
    begin
        null;
    end Lemma_Fold_Stamps;

    procedure Lemma_Unfold_Stamps
      (O : Owner_Array; Ps : Pos_Array; LE : List_Map; St : Stamp_Array; G : Generation_Array;
       M, N : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Stamps_In (O, Ps, LE, St, G),
        Post => Stamp_Bound_In (O, LE, St, G, N) and then Stamp_Order_In (O, Ps, St, M, N);
    procedure Lemma_Unfold_Stamps
      (O : Owner_Array; Ps : Pos_Array; LE : List_Map; St : Stamp_Array; G : Generation_Array;
       M, N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamp_Bound_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamp_Order_In);
    begin
        null;
    end Lemma_Unfold_Stamps;

    procedure Prove_Stamps
      (O0 : Owner_Array; Ps0 : Pos_Array; LE0 : List_Map; St0 : Stamp_Array; G0 : Generation_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; LE1 : List_Map; St1 : Stamp_Array; G1 : Generation_Array;
       T : Waiter) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamp_Bound_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamp_Order_In);
    begin
        for N in Real_Node loop
            if N /= T then
                Lemma_Unfold_Stamps (O0, Ps0, LE0, St0, G0, N, N);
                Lemma_Bound_Kept (O0, LE0, St0, G0, O1, LE1, St1, G1, N);
            end if;
            pragma Loop_Invariant
              (for all N2 in Real_Node'First .. N => Stamp_Bound_In (O1, LE1, St1, G1, N2));
        end loop;
        for M in Real_Node loop
            for N in Real_Node loop
                if M /= T and then N /= T then
                    Lemma_Unfold_Stamps (O0, Ps0, LE0, St0, G0, M, N);
                    Lemma_Order_Kept (O0, Ps0, St0, O1, Ps1, St1, M, N);
                else
                    Lemma_Order_With (O1, Ps1, St1, T, M, N);
                end if;
                pragma Loop_Invariant
                  (for all N2 in Real_Node'First .. N => Stamp_Order_In (O1, Ps1, St1, M, N2));
            end loop;
            pragma Loop_Invariant
              (for all M2 in Real_Node'First .. M =>
                 (for all N2 in Real_Node => Stamp_Order_In (O1, Ps1, St1, M2, N2)));
            pragma Loop_Invariant
              (for all N2 in Real_Node => Stamp_Bound_In (O1, LE1, St1, G1, N2));
        end loop;
        Lemma_Fold_Stamps (O1, Ps1, LE1, St1, G1);
    end Prove_Stamps;

    ---------------------------------------------------------------------------
    -- The stale prefix
    ---------------------------------------------------------------------------
    -- Rings other than E's, their First_Live and Gen, are unchanged.
    function Others_Same
      (O0 : Owner_Array; Ps0 : Pos_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; FL1 : Live_Array; E : Endpoint) return Boolean is
      ((for all N in Real_Node =>
          (if (O0 (Ring, N) /= Ring_Of (E) and then O0 (Ring, N) /= No_List)
              or else (O1 (Ring, N) /= Ring_Of (E) and then O1 (Ring, N) /= No_List)
           then O1 (Ring, N) = O0 (Ring, N) and then Ps1 (Ring, N) = Ps0 (Ring, N)))
       and then (for all D in Endpoint => (if D /= E then FL1 (D) = FL0 (D))))
    with Ghost;

    procedure Lemma_Unfold_Prefix
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array;
       FL : Live_Array; N : Real_Node; D : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => Prefix_In (O, Ps, St, G, FL),
        Post => Before_Live_In (O, Ps, St, G, FL, N) and then Live_In (O, FL, D);
    procedure Lemma_Unfold_Prefix
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array;
       FL : Live_Array; N : Real_Node; D : Endpoint) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Before_Live_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Live_In);
    begin
        null;
    end Lemma_Unfold_Prefix;

    -- E's part of the prefix: Live_In, and Before_Live_In for each of its
    -- ring's threads.
    function E_Prefix (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array;
                       FL : Live_Array; E : Endpoint) return Boolean is
      (Live_In (O, FL, E)
       and then (for all N in Real_Node =>
                   (if O (Ring, N) = Ring_Of (E) then Before_Live_In (O, Ps, St, G, FL, N))))
    with Ghost;

    -- The prefix after an operation that kept every other ring, and whose
    -- effect on E's ring is Step_Ok for each thread of it.
    procedure Prove_Prefix
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array; G0 : Generation_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; G1 : Generation_Array; FL1 : Live_Array;
       E : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => Prefix_In (O0, Ps0, St0, G0, FL0)
                and then Others_Same (O0, Ps0, FL0, O1, Ps1, FL1, E)
                and then (for all D in Endpoint => (if D /= E then G1 (D) = G0 (D)))
                and then (for all N in Real_Node =>
                            (if O1 (Ring, N) /= Ring_Of (E) and then O1 (Ring, N) /= No_List
                             then St1 (N) = St0 (N)))
                and then E_Prefix (O1, Ps1, St1, G1, FL1, E),
        Post => Prefix_In (O1, Ps1, St1, G1, FL1);

    procedure Prove_Prefix
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array; G0 : Generation_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; G1 : Generation_Array; FL1 : Live_Array;
       E : Endpoint) is
    begin
        for N in Real_Node loop
            Lemma_Unfold_Prefix (O0, Ps0, St0, G0, FL0, N, E);
            if O1 (Ring, N) in Ring_List and then O1 (Ring, N) /= Ring_Of (E) then
                pragma Assert (O0 (Ring, N) = O1 (Ring, N) and then Ps1 (Ring, N) = Ps0 (Ring, N)
                               and then St1 (N) = St0 (N));
                declare
                    D : constant Endpoint := Endpoint_Of_Ring (O0 (Ring, N));
                begin
                    Lemma_Ring_Of (D);
                    pragma Assert (D /= E and then FL1 (D) = FL0 (D) and then G1 (D) = G0 (D));
                    Lemma_Unfold_Prefix (O0, Ps0, St0, G0, FL0, N, D);
                    pragma Assert (if FL0 (D) /= None then
                                     O0 (Ring, FL0 (D)) = O0 (Ring, N)
                                     and then O1 (Ring, FL0 (D)) = O0 (Ring, FL0 (D))
                                     and then Ps1 (Ring, FL0 (D)) = Ps0 (Ring, FL0 (D)));
                end;
            end if;
            pragma Assert (Before_Live_In (O1, Ps1, St1, G1, FL1, N));
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N => Before_Live_In (O1, Ps1, St1, G1, FL1, M));
        end loop;
        for D in Endpoint loop
            if D /= E then
                Lemma_Unfold_Prefix (O0, Ps0, St0, G0, FL0, 1, D);
                pragma Assert (if FL0 (D) /= None then O0 (Ring, FL0 (D)) = Ring_Of (D)
                               and then O1 (Ring, FL0 (D)) = Ring_Of (D));
            end if;
            pragma Loop_Invariant (for all D2 in Endpoint'First .. D => Live_In (O1, FL1, D2));
        end loop;
    end Prove_Prefix;

    procedure Lemma_E_Prefix
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array;
       FL : Live_Array; E : Endpoint)
    with Ghost, Global => null,
         Pre => Prefix_In (O, Ps, St, G, FL), Post => E_Prefix (O, Ps, St, G, FL, E);
    procedure Lemma_E_Prefix
      (O : Owner_Array; Ps : Pos_Array; St : Stamp_Array; G : Generation_Array;
       FL : Live_Array; E : Endpoint) is
    begin
        Lemma_Ring_Of (E);
        for N in Real_Node loop
            Lemma_Unfold_Prefix (O, Ps, St, G, FL, N, E);
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N =>
                 (if O (Ring, M) = Ring_Of (E) then Before_Live_In (O, Ps, St, G, FL, M)));
        end loop;
    end Lemma_E_Prefix;

    -- T (fresh) joins E's ring at its tail; First_Live becomes T if None.
    procedure Prefix_Append
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; FL1 : Live_Array;
       G : Generation_Array; E : Endpoint; T : Waiter)
    with
        Ghost,
        Global => null,
        Pre  => E_Prefix (O0, Ps0, St0, G, FL0, E)
                and then O0 (Ring, T) = No_List and then O1 (Ring, T) = Ring_Of (E)
                and then St1 (T) >= G (E)
                and then (for all N in Real_Node =>
                            (if N /= T then O1 (Ring, N) = O0 (Ring, N)
                                            and then Ps1 (Ring, N) = Ps0 (Ring, N)
                                            and then St1 (N) = St0 (N)))
                and then (for all N in Real_Node =>
                            (if O0 (Ring, N) = Ring_Of (E) then Ps0 (Ring, N) < Ps1 (Ring, T)))
                and then FL1 (E) = (if FL0 (E) = None then T else FL0 (E)),
        Post => E_Prefix (O1, Ps1, St1, G, FL1, E);
    procedure Prefix_Append
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; FL1 : Live_Array;
       G : Generation_Array; E : Endpoint; T : Waiter) is
    begin
        Lemma_Ring_Of (E);
        for N in Real_Node loop
            if N /= T and then O1 (Ring, N) = Ring_Of (E) then
                pragma Assert (Before_Live_In (O0, Ps0, St0, G, FL0, N));
            end if;
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N =>
                 (if O1 (Ring, M) = Ring_Of (E) then Before_Live_In (O1, Ps1, St1, G, FL1, M)));
        end loop;
    end Prefix_Append;

    -- E's representative T leaves its ring; F takes its place, at its
    -- position, with a stamp no lower; First_Live follows T to F.
    procedure Prefix_Replace
      (O0 : Owner_Array; Ps0 : Pos_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; FL1 : Live_Array;
       St : Stamp_Array; G : Generation_Array; E : Endpoint; T, F : Waiter)
    with
        Ghost,
        Global => null,
        Pre  => E_Prefix (O0, Ps0, St, G, FL0, E)
                and then T /= F
                and then O0 (Ring, T) = Ring_Of (E) and then O1 (Ring, T) = No_List
                and then O0 (Ring, F) = No_List and then O1 (Ring, F) = Ring_Of (E)
                and then Ps1 (Ring, F) = Ps0 (Ring, T) and then St (T) <= St (F)
                and then (for all N in Real_Node =>
                            (if N /= T and then N /= F then O1 (Ring, N) = O0 (Ring, N)
                                                            and then Ps1 (Ring, N) = Ps0 (Ring, N)))
                and then FL1 (E) = (if FL0 (E) = T then F else FL0 (E)),
        Post => E_Prefix (O1, Ps1, St, G, FL1, E);
    procedure Prefix_Replace
      (O0 : Owner_Array; Ps0 : Pos_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; FL1 : Live_Array;
       St : Stamp_Array; G : Generation_Array; E : Endpoint; T, F : Waiter) is
    begin
        Lemma_Ring_Of (E);
        pragma Assert (Before_Live_In (O0, Ps0, St, G, FL0, T));
        for N in Real_Node loop
            if N /= F and then O1 (Ring, N) = Ring_Of (E) then
                pragma Assert (Before_Live_In (O0, Ps0, St, G, FL0, N));
            end if;
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N =>
                 (if O1 (Ring, M) = Ring_Of (E) then Before_Live_In (O1, Ps1, St, G, FL1, M)));
        end loop;
    end Prefix_Replace;

    -- E's representative T leaves its ring with no successor: the threads
    -- behind it move up one; First_Live on T moves to its next, NR (None
    -- when T was the tail).
    procedure Prefix_Remove
      (O0 : Owner_Array; Ps0 : Pos_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; FL1 : Live_Array;
       St : Stamp_Array; G : Generation_Array; E : Endpoint; T : Waiter; NR : Node;
       Tail : Boolean)
    with
        Ghost,
        Global => null,
        Pre  => E_Prefix (O0, Ps0, St, G, FL0, E)
                and then O0 (Ring, T) = Ring_Of (E) and then O1 (Ring, T) = No_List
                and then (for all N in Real_Node =>
                            (if N /= T and then O0 (Ring, N) = Ring_Of (E) then
                                O1 (Ring, N) = Ring_Of (E)
                                and then Ps1 (Ring, N) =
                                  (if Ps0 (Ring, N) > Ps0 (Ring, T) then Ps0 (Ring, N) - 1
                                   else Ps0 (Ring, N))))
                and then (for all N in Real_Node =>
                            (if O0 (Ring, N) /= Ring_Of (E) then O1 (Ring, N) /= Ring_Of (E)))
                and then (for all N in Real_Node =>
                            (if N /= T and then O0 (Ring, N) = Ring_Of (E)
                             then Ps0 (Ring, N) /= Ps0 (Ring, T)))
                and then (if not Tail then
                             NR /= None and then NR /= T and then O0 (Ring, NR) = Ring_Of (E)
                             and then Ps0 (Ring, NR) - 1 = Ps0 (Ring, T))
                and then FL1 (E) = (if FL0 (E) = T then (if Tail then None else NR) else FL0 (E)),
        Post => E_Prefix (O1, Ps1, St, G, FL1, E);
    procedure Prefix_Remove
      (O0 : Owner_Array; Ps0 : Pos_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; FL1 : Live_Array;
       St : Stamp_Array; G : Generation_Array; E : Endpoint; T : Waiter; NR : Node;
       Tail : Boolean) is
    begin
        Lemma_Ring_Of (E);
        pragma Assert (if FL0 (E) /= None and then FL0 (E) /= T then
                          O1 (Ring, FL0 (E)) = Ring_Of (E)
                          and then Ps1 (Ring, FL0 (E)) =
                            (if Ps0 (Ring, FL0 (E)) > Ps0 (Ring, T) then Ps0 (Ring, FL0 (E)) - 1
                             else Ps0 (Ring, FL0 (E))));
        pragma Assert (if FL0 (E) = T and then not Tail then
                          O1 (Ring, NR) = Ring_Of (E) and then Ps1 (Ring, NR) = Ps0 (Ring, T));
        for N in Real_Node loop
            if O1 (Ring, N) = Ring_Of (E) then
                pragma Assert (O0 (Ring, N) = Ring_Of (E) and then N /= T);
                pragma Assert (Ps0 (Ring, N) /= Ps0 (Ring, T));
                pragma Assert (Before_Live_In (O0, Ps0, St, G, FL0, N));
                if St (N) < G (E) and then FL1 (E) /= None then
                    pragma Assert (FL0 (E) /= None);
                    if FL0 (E) = T then
                        pragma Assert (Ps0 (Ring, N) < Ps0 (Ring, T));
                        pragma Assert (Ps1 (Ring, N) = Ps0 (Ring, N));
                    else
                        pragma Assert (Ps0 (Ring, N) < Ps0 (Ring, FL0 (E)));
                    end if;
                    pragma Assert (Ps1 (Ring, N) < Ps1 (Ring, FL1 (E)));
                end if;
            end if;
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N =>
                 (if O1 (Ring, M) = Ring_Of (E) then Before_Live_In (O1, Ps1, St, G, FL1, M)));
        end loop;
    end Prefix_Remove;

    -- The walk found E's stale tail X fresh: First_Live moves back to it.
    procedure Prefix_Walk_Fresh
      (O : Owner_Array; Ps : Pos_Array; FL0, FL1 : Live_Array; L : Natural;
       St : Stamp_Array; G : Generation_Array; E : Endpoint; X : Waiter)
    with
        Ghost,
        Global => null,
        Pre  => E_Prefix (O, Ps, St, G, FL0, E)
                and then O (Ring, X) = Ring_Of (E) and then St (X) >= G (E)
                and then (for all N in Real_Node =>
                            (if O (Ring, N) = Ring_Of (E) then Ps (Ring, N) < L))
                and then (for all N in Real_Node =>
                            (if O (Ring, N) = Ring_Of (E) and then N /= X then Ps (Ring, N) /= Ps (Ring, X)))
                and then Ps (Ring, X) + 1 = (if FL0 (E) = None then L else Ps (Ring, FL0 (E)))
                and then FL1 (E) = X,
        Post => E_Prefix (O, Ps, St, G, FL1, E);
    procedure Prefix_Walk_Fresh
      (O : Owner_Array; Ps : Pos_Array; FL0, FL1 : Live_Array; L : Natural;
       St : Stamp_Array; G : Generation_Array; E : Endpoint; X : Waiter) is
    begin
        Lemma_Ring_Of (E);
        pragma Assert (St (X) >= G (E));
        for N in Real_Node loop
            if O (Ring, N) = Ring_Of (E) then
                pragma Assert (Before_Live_In (O, Ps, St, G, FL0, N));
                if St (N) < G (E) then
                    pragma Assert (N /= X and then Ps (Ring, N) /= Ps (Ring, X));
                    pragma Assert (Ps (Ring, N) < (if FL0 (E) = None then L else Ps (Ring, FL0 (E))));
                    pragma Assert (Ps (Ring, N) < Ps (Ring, X));
                end if;
            end if;
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N =>
                 (if O (Ring, M) = Ring_Of (E) then Before_Live_In (O, Ps, St, G, FL1, M)));
        end loop;
    end Prefix_Walk_Fresh;

    -- E's ring holds no stale thread: any First_Live in it will do.
    procedure Prefix_None_Stale
      (O : Owner_Array; Ps : Pos_Array; FL : Live_Array; St : Stamp_Array; G : Generation_Array;
       E : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => (for all N in Real_Node => (if O (Ring, N) = Ring_Of (E) then St (N) >= G (E)))
                and then Live_In (O, FL, E),
        Post => E_Prefix (O, Ps, St, G, FL, E);
    procedure Prefix_None_Stale
      (O : Owner_Array; Ps : Pos_Array; FL : Live_Array; St : Stamp_Array; G : Generation_Array;
       E : Endpoint) is
        pragma Unreferenced (O, Ps, FL, St, G);
    begin
        Lemma_Ring_Of (E);
    end Prefix_None_Stale;

    -- A waiting thread's stamp is at least its queue head's.
    procedure Lemma_Head_Stamp (N : Real_Node)
    with
        Ghost,
        Global => (Input => (Next, Prev, Owner, Head, Pos, Len),
                   Proof_In => (List_Endpoint, Stamp, Gen)),
        Pre  => Valid and then Stamps_Ok and then Owner (Queue, N) /= No_List,
        Post => Head (Owner (Queue, N)) /= None
                and then Owner (Queue, Head (Owner (Queue, N))) = Owner (Queue, N)
                and then Stamp (Head (Owner (Queue, N))) <= Stamp (N);

    procedure Lemma_Head_Stamp (N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
    begin
        Lemma_Linked (Queue, N);
        Lemma_Headed (Owner (Queue, N));
        if Head (Owner (Queue, N)) /= N then
            Lemma_Distinct (Queue, Head (Owner (Queue, N)), N);
            pragma Assert (Stamp_Order_In (Owner, Pos, Stamp, Head (Owner (Queue, N)), N));
        end if;
    end Lemma_Head_Stamp;

    ---------------------------------------------------------------------------
    -- Next_Process
    ---------------------------------------------------------------------------
    function Next_Process (E : Endpoint) return Process is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        R : constant Ring_List := Ring_Of (E);
    begin
        Lemma_Headed (R);
        Lemma_Rep (Owner, Head, List_Endpoint, Head (R));
        return Process_Of (Owner (Queue, Head (R)));
    end Next_Process;

    ---------------------------------------------------------------------------
    -- Wait
    ---------------------------------------------------------------------------
    -- Every caller in queue Q, which serves E, has a stamp no higher than
    -- E's Gen.
    procedure Lemma_Queue_Stamps (Q : Queue_List; E : Endpoint)
    with
        Ghost,
        Global => (Input => (Owner, Pos, List_Endpoint, Stamp, Gen)),
        Pre  => Stamps_Ok and then Queue_Endpoint (List_Endpoint, Q) = Endpoint_Or_None (E),
        Post => (for all M in Real_Node => (if Owner (Queue, M) = Q then Stamp (M) <= Gen (E)));
    procedure Lemma_Queue_Stamps (Q : Queue_List; E : Endpoint) is
    begin
        for M in Real_Node loop
            Lemma_Unfold_Stamps (Owner, Pos, List_Endpoint, Stamp, Gen, M, M);
            pragma Loop_Invariant
              (for all M2 in Real_Node'First .. M => (if Owner (Queue, M2) = Q then Stamp (M2) <= Gen (E)));
        end loop;
    end Lemma_Queue_Stamps;

    -- The stamps where only rings moved, or a Gen rose, or the Gen of an
    -- endpoint nobody waits at changed.
    procedure Prove_Stamps_Frame
      (O0 : Owner_Array; Ps0 : Pos_Array; G0 : Generation_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; G1 : Generation_Array;
       LE : List_Map; St : Stamp_Array)
    with
        Ghost,
        Global => null,
        Pre  => Stamps_In (O0, Ps0, LE, St, G0)
                and then (for all N in Real_Node =>
                            O1 (Queue, N) = O0 (Queue, N) and then Ps1 (Queue, N) = Ps0 (Queue, N))
                and then (for all D in Endpoint =>
                            G0 (D) <= G1 (D)
                            or else (for all N in Real_Node => not Waits_In (O0, LE, N, D))),
        Post => Stamps_In (O1, Ps1, LE, St, G1);
    procedure Prove_Stamps_Frame
      (O0 : Owner_Array; Ps0 : Pos_Array; G0 : Generation_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; G1 : Generation_Array;
       LE : List_Map; St : Stamp_Array) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
    begin
        for M in Real_Node loop
            for N in Real_Node loop
                Lemma_Unfold_Stamps (O0, Ps0, LE, St, G0, M, N);
                pragma Assert (Stamp_Order_In (O1, Ps1, St, M, N));
                pragma Loop_Invariant
                  (for all N2 in Real_Node'First .. N => Stamp_Order_In (O1, Ps1, St, M, N2));
            end loop;
            Lemma_Unfold_Stamps (O0, Ps0, LE, St, G0, M, M);
            pragma Assert (if O0 (Queue, M) in Queue_List
                              and then Queue_Endpoint (LE, O0 (Queue, M)) /= No_Endpoint
                           then Waits_In (O0, LE, M, Endpoint (Queue_Endpoint (LE, O0 (Queue, M)))));
            pragma Assert (Stamp_Bound_In (O1, LE, St, G1, M));
            pragma Loop_Invariant
              (for all M2 in Real_Node'First .. M =>
                 (for all N2 in Real_Node => Stamp_Order_In (O1, Ps1, St, M2, N2)));
            pragma Loop_Invariant
              (for all M2 in Real_Node'First .. M => Stamp_Bound_In (O1, LE, St, G1, M2));
        end loop;
        Lemma_Fold_Stamps (O1, Ps1, LE, St, G1);
    end Prove_Stamps_Frame;

    -- E's ring, its positions and First_Live are unchanged, and so are its
    -- threads' stamps.
    procedure Prefix_Same
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; FL1 : Live_Array;
       G : Generation_Array; E : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => E_Prefix (O0, Ps0, St0, G, FL0, E)
                and then (for all N in Real_Node =>
                            O1 (Ring, N) = O0 (Ring, N) and then Ps1 (Ring, N) = Ps0 (Ring, N)
                            and then (if O0 (Ring, N) = Ring_Of (E) then St1 (N) = St0 (N)))
                and then FL1 (E) = FL0 (E),
        Post => E_Prefix (O1, Ps1, St1, G, FL1, E);
    procedure Prefix_Same
      (O0 : Owner_Array; Ps0 : Pos_Array; St0 : Stamp_Array; FL0 : Live_Array;
       O1 : Owner_Array; Ps1 : Pos_Array; St1 : Stamp_Array; FL1 : Live_Array;
       G : Generation_Array; E : Endpoint) is
    begin
        Lemma_Ring_Of (E);
        for N in Real_Node loop
            if O1 (Ring, N) = Ring_Of (E) then
                pragma Assert (Before_Live_In (O0, Ps0, St0, G, FL0, N));
            end if;
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N =>
                 (if O1 (Ring, M) = Ring_Of (E) then Before_Live_In (O1, Ps1, St1, G, FL1, M)));
        end loop;
    end Prefix_Same;

    procedure Wait (E : Endpoint; P : Process; T : Waiter; Joined : out Boolean) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Prefix_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
        R : constant Ring_List := Ring_Of (E);
        Found : constant Slot_Or_None := Slot_At (E, P);
        Free : constant Slot_Or_None := (if Found = No_Slot then Free_Slot (P) else No_Slot);
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
        L0 : constant Len_Array := Len with Ghost;
        LE0 : constant List_Map := List_Endpoint with Ghost;
        St0 : constant Stamp_Array := Stamp with Ghost;
        FL0 : constant Live_Array := First_Live with Ghost;
    begin
        if Found = No_Slot and then Free = No_Slot then
            Joined := False;
            return;
        end if;
        Joined := True;
        declare
            New_Here : constant Boolean := Found = No_Slot;
            S : constant Slot := Slot (if New_Here then Free else Found);
            Q : constant Queue_List := Queue_Of (P, S);
        begin
            Lemma_Queue_Of (P, S);
            Lemma_Ring_Of (E);
            Lemma_Slot (H0, LE0, P, S);
            Lemma_Headed (Q);
            Lemma_Headed (R);
            Lemma_Positions (Queue, Q);
            Lemma_Positions (Ring, R);
            Lemma_E_Prefix (O0, P0, St0, Gen, FL0, E);
            pragma Assert (Reps_In (O0, H0, LE0));
            if not New_Here then
                Lemma_Queue_Stamps (Q, E);
            end if;
            Stamp (T) := Gen (E);
            if New_Here then
                Lemma_Empty (Q);
                pragma Assert (H0 (Q) = None);
                pragma Assert (for all N in Real_Node => O0 (Queue, N) /= Q);
                List_Endpoint (P, S) := Endpoint_Or_None (E);
                Insert_Tail (Queue, Q, T);
                pragma Assert (for all N in Real_Node =>
                                 Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
                pragma Assert (Len (R) = L0 (R));
                declare
                    O1 : constant Owner_Array := Owner with Ghost;
                    H1 : constant Head_Array := Head with Ghost;
                    Ps1 : constant Pos_Array := Pos with Ghost;
                begin
                    Insert_Tail (Ring, R, T);
                    pragma Assert (for all M in Queue_List => Head (M) = H1 (M));
                    pragma Assert (for all N in Real_Node =>
                                     Owner (Queue, N) = O1 (Queue, N)
                                     and then Pos (Queue, N) = Ps1 (Queue, N));
                    pragma Assert (for all N in Real_Node =>
                                     (if N /= T then Owner (Ring, N) = O1 (Ring, N)
                                                     and then Pos (Ring, N) = Ps1 (Ring, N)));
                end;
                if First_Live (E) = None then
                    First_Live (E) := T;
                end if;
                Prefix_Append (O0, P0, St0, FL0, Owner, Pos, Stamp, First_Live, Gen, E, T);
                Lemma_Len_Bound (R);
                Ring_Processes (E) := Ring_Processes (E) + 1;
            else
                pragma Assert (H0 (Q) /= None);
                Lemma_Rep (O0, H0, LE0, H0 (Q));
                Insert_Tail (Queue, Q, T);
                pragma Assert (for all N in Real_Node =>
                                 Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
                Prefix_Same (O0, P0, St0, FL0, Owner, Pos, Stamp, First_Live, Gen, E);
            end if;
            pragma Assert (for all M in Queue_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (for all N in Real_Node =>
                             (if N /= T then Owner (Queue, N) = O0 (Queue, N)
                                             and then Owner (Ring, N) = O0 (Ring, N)
                                             and then Pos (Ring, N) = P0 (Ring, N)
                                             and then Stamp (N) = St0 (N)));
            pragma Assert (for all P2 in Process =>
                             (for all S2 in Slot =>
                                (if P2 /= P or else S2 /= S then
                                    List_Endpoint (P2, S2) = LE0 (P2, S2))));
            pragma Assert (for all N in Real_Node =>
                             (if N /= T and then O0 (Queue, N) in Queue_List then
                                 Queue_Endpoint (List_Endpoint, O0 (Queue, N))
                                 = Queue_Endpoint (LE0, O0 (Queue, N))));
            pragma Assert (Rep_Ok (Owner, Head, List_Endpoint, T));
            Prove_Reps (O0, Owner, H0, Head, LE0, List_Endpoint, T, None, Q);
            pragma Assert (for all P2 in Process =>
                             (for all S2 in Slot =>
                                (if P2 /= P or else S2 /= S then
                                    Head (Queue_Of (P2, S2)) = H0 (Queue_Of (P2, S2)))));
            Prove_Map (H0, Head, LE0, List_Endpoint, P, S);
            Prove_Counts (O0, LE0, Owner, List_Endpoint, T, E);
            pragma Assert (Count_At (Owner, List_Endpoint, E, Real_Node'Last)
                           = Count_At (O0, LE0, E, Real_Node'Last) + 1);
            Callers (E) := Callers (E) + 1;
            pragma Assert (for all M in Real_Node =>
                             (if M /= T and then Owner (Queue, M) = Q then
                                 Pos (Queue, M) < Pos (Queue, T) and then Stamp (M) <= Stamp (T)));
            Prove_Stamps (O0, P0, LE0, St0, Gen, Owner, Pos, List_Endpoint, Stamp, Gen, T);
            Prove_Prefix (O0, P0, St0, Gen, FL0, Owner, Pos, Stamp, Gen, First_Live, E);
        end;
    end Wait;

    ---------------------------------------------------------------------------
    -- Take, Refuse_Stale, Cancel and the walk: a representative or a
    -- follower leaves
    ---------------------------------------------------------------------------
    -- T (waiting at E) leaves its queue. If it was the representative, its
    -- successor F takes its place in the ring (In_Place), or goes to the
    -- tail (not In_Place: T is E's fresh head), or the process leaves the
    -- ring (no successor). First_Live stays on the same process: it moves
    -- to F, to the next process, or to None when T's was the last; a
    -- successor sent to the tail while First_Live is None becomes it.
    procedure Leave (E : Endpoint; T : Waiter; In_Place : Boolean)
    with
        Global => (In_Out => (Next, Prev, Owner, Head, Pos, Len, List_Endpoint,
                              First_Live, Callers, Ring_Processes),
                   Input  => (Gen, Stamp)),
        Pre    => Invariant and then Waits_At (T, E)
                  and then (if not In_Place then Head (Ring_Of (E)) = T and then not Is_Stale (T, E)),
        Post   => Invariant
                  and then not Waiting (T)
                  and then Others_Wait_As_Before (T, Owner'Old, List_Endpoint'Old)
                  and then (if In_Place then
                               (for all N in Real_Node =>
                                  (if N /= T and then Owner'Old (Ring, N) = Ring_Of (E)
                                   then Owner (Ring, N) = Ring_Of (E)
                                        and then Pos (Ring, N) <= Pos'Old (Ring, N)))
                            else
                               (for all N in Real_Node =>
                                  (if N /= T and then Owner'Old (Ring, N) = Ring_Of (E)
                                   then Owner (Ring, N) = Ring_Of (E)
                                        and then Pos (Ring, N) = Pos'Old (Ring, N) - 1)));

    procedure Leave (E : Endpoint; T : Waiter; In_Place : Boolean) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Prefix_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
        R : constant Ring_List := Ring_Of (E);
        Q : constant Queue_List := Owner (Queue, T);
        P : constant Process := Process_Of (Q);
        S : constant Slot := Slot_Of (Q);
        F : constant Node := Next (Queue, T);
        Was_Rep : constant Boolean := Head (Q) = T;
        Alone : constant Boolean := F = T;
        NR : constant Node := Next (Ring, T);
        Tail : constant Boolean := NR = Head (R);
        Was_Live : constant Boolean := First_Live (E) = T;
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
        LE0 : constant List_Map := List_Endpoint with Ghost;
        FL0 : constant Live_Array := First_Live with Ghost;
    begin
        Lemma_Of_Queue (Q);
        Lemma_Queue_Of (P, S);
        Lemma_Ring_Of (E);
        Lemma_Slot (H0, LE0, P, S);
        pragma Assert (Reps_In (O0, H0, LE0));
        Lemma_Rep (O0, H0, LE0, T);
        Lemma_Linked (Queue, T);
        Lemma_Alone (Queue, T);
        Lemma_Headed (Q);
        Lemma_Headed (R);
        Lemma_Positions (Queue, Q);
        Lemma_Positions (Ring, R);
        Lemma_E_Prefix (O0, P0, Stamp, Gen, FL0, E);
        pragma Assert (if not In_Place then
                          (for all N in Real_Node =>
                             (if N /= T and then O0 (Ring, N) = R then P0 (Ring, N) > P0 (Ring, T))));
        pragma Assert (if Alone then (for all N in Real_Node => (if N /= T then O0 (Queue, N) /= Q)));
        if Was_Rep then
            Lemma_Linked (Ring, T);
            Lemma_Alone (Ring, T);
        end if;
        if Was_Rep and then not Alone then
            Lemma_Follower (O0, H0, LE0, F);
            Lemma_Head_Stamp (F);
        end if;
        if not Was_Rep then
            Lemma_Follower (O0, H0, LE0, T);
        end if;
        Remove (Queue, Q, T);
        pragma Assert (Head (Q) = (if Was_Rep then (if Alone then None else F) else H0 (Q)));
        pragma Assert (for all N in Real_Node =>
                         Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
        if Was_Rep then
            declare
                O1 : constant Owner_Array := Owner with Ghost;
                H1 : constant Head_Array := Head with Ghost;
                Ps1 : constant Pos_Array := Pos with Ghost;
            begin
                if Alone then
                    Remove (Ring, R, T);
                    if Was_Live then
                        First_Live (E) := (if Tail then None else NR);
                    end if;
                    List_Endpoint (P, S) := No_Endpoint;
                    Ring_Processes (E) := Ring_Processes (E) - 1;
                    Prefix_Remove (O0, P0, FL0, Owner, Pos, First_Live, Stamp, Gen, E, T, NR, Tail);
                elsif In_Place then
                    Replace (Ring, R, T, F);
                    if Was_Live then
                        First_Live (E) := F;
                    end if;
                    Prefix_Replace (O0, P0, FL0, Owner, Pos, First_Live, Stamp, Gen, E, T, F);
                else
                    Remove (Ring, R, T);
                    if Was_Live then
                        First_Live (E) := (if Tail then None else NR);
                    end if;
                    declare
                        O2 : constant Owner_Array := Owner with Ghost;
                        Ps2 : constant Pos_Array := Pos with Ghost;
                        H2 : constant Head_Array := Head with Ghost;
                        FL2 : constant Live_Array := First_Live with Ghost;
                    begin
                        Prefix_Remove (O0, P0, FL0, O2, Ps2, FL2, Stamp, Gen, E, T, NR, Tail);
                        Lemma_Positions (Ring, R);
                        Insert_Tail (Ring, R, F);
                        pragma Assert (for all M in Queue_List => Head (M) = H2 (M));
                        pragma Assert (for all N in Real_Node =>
                                         Owner (Queue, N) = O2 (Queue, N)
                                         and then Pos (Queue, N) = Ps2 (Queue, N));
                        if First_Live (E) = None then
                            First_Live (E) := F;
                        end if;
                        Prefix_Append (O2, Ps2, Stamp, FL2, Owner, Pos, Stamp, First_Live, Gen, E, F);
                    end;
                end if;
                pragma Assert (for all M in Queue_List => Head (M) = H1 (M));
                pragma Assert (for all N in Real_Node =>
                                 Owner (Queue, N) = O1 (Queue, N)
                                 and then Pos (Queue, N) = Ps1 (Queue, N));
            end;
        else
            Prefix_Same (O0, P0, Stamp, FL0, Owner, Pos, Stamp, First_Live, Gen, E);
        end if;
        Prove_Reps (O0, Owner, H0, Head, LE0, List_Endpoint, T,
                    (if Was_Rep and then not Alone then F else None), Q);
        Prove_Map (H0, Head, LE0, List_Endpoint, P, S);
        Prove_Counts (O0, LE0, Owner, List_Endpoint, T, E);
        Callers (E) := Callers (E) - 1;
        Prove_Stamps (O0, P0, LE0, Stamp, Gen, Owner, Pos, List_Endpoint, Stamp, Gen, T);
        Prove_Prefix (O0, P0, Stamp, Gen, FL0, Owner, Pos, Stamp, Gen, First_Live, E);
    end Leave;

    procedure Take (E : Endpoint; T : out Waiter) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
    begin
        Lemma_Headed (Ring_Of (E));
        T := Head (Ring_Of (E));
        Lemma_Rep (Owner, Head, List_Endpoint, T);
        Leave (E, T, In_Place => False);
    end Take;

    procedure Refuse_Stale (E : Endpoint; T : out Waiter) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
    begin
        Lemma_Headed (Ring_Of (E));
        T := Head (Ring_Of (E));
        Lemma_Rep (Owner, Head, List_Endpoint, T);
        Leave (E, T, In_Place => True);
    end Refuse_Stale;

    procedure Cancel (E : Endpoint; T : Waiter) is
    begin
        Leave (E, T, In_Place => True);
    end Cancel;

    procedure Walk_Visit (E : Endpoint; T : out Thread_Ref) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Prefix_In);
        R : constant Ring_List := Ring_Of (E);
        FL0 : constant Live_Array := First_Live with Ghost;
        X : Waiter;
    begin
        Lemma_Headed (R);
        Lemma_Heads;
        Lemma_Ring_Of (E);
        Lemma_E_Prefix (Owner, Pos, Stamp, Gen, FL0, E);
        Lemma_Positions (Ring, R);
        if First_Live (E) = None then
            Lemma_Linked (Ring, Head (R));
            X := Prev (Ring, Head (R));
        else
            Lemma_Linked (Ring, First_Live (E));
            X := Prev (Ring, First_Live (E));
        end if;
        Lemma_Linked (Ring, X);
        Lemma_Rep (Owner, Head, List_Endpoint, X);
        if Is_Stale (X, E) then
            T := X;
            Leave (E, X, In_Place => True);
        else
            T := None;
            First_Live (E) := X;
            Prefix_Walk_Fresh (Owner, Pos, FL0, First_Live, Len (R), Stamp, Gen, E, X);
            Prove_Prefix (Owner, Pos, Stamp, Gen, FL0, Owner, Pos, Stamp, Gen, First_Live, E);
        end if;
    end Walk_Visit;

    ---------------------------------------------------------------------------
    -- Rotate, Revoke, Close, Reopen
    ---------------------------------------------------------------------------
    procedure Rotate (E : Endpoint) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Prefix_In);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
        R : constant Ring_List := Ring_Of (E);
        H : constant Node := Head (R);
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
        FL0 : constant Live_Array := First_Live with Ghost;
    begin
        Lemma_Headed (R);
        Lemma_Ring_Of (E);
        Lemma_Linked (Ring, H);
        Lemma_Alone (Ring, H);
        Lemma_E_Prefix (O0, P0, Stamp, Gen, FL0, E);
        Lemma_Slot (H0, List_Endpoint, 1, 0);
        Lemma_Positions (Ring, R);
        pragma Assert (for all N in Real_Node => (if O0 (Ring, N) = R and then N /= H then P0 (Ring, N) > 0));
        pragma Assert (for all N in Real_Node => (if O0 (Ring, N) = R then Stamp (N) >= Gen (E)));
        pragma Assert (Reps_In (O0, H0, List_Endpoint));
        Lemma_Rep (O0, H0, List_Endpoint, H);
        Remove (Ring, R, H);
        declare
            O1 : constant Owner_Array := Owner with Ghost;
            P1 : constant Pos_Array := Pos with Ghost;
        begin
            Insert_Tail (Ring, R, H);
            pragma Assert (for all N in Real_Node =>
                             (if N /= H then Owner (Ring, N) = O1 (Ring, N)
                                             and then Pos (Ring, N) = P1 (Ring, N)));
        end;
        First_Live (E) := Head (R);
        pragma Assert (for all N in Real_Node =>
                         Owner (Queue, N) = O0 (Queue, N) and then Pos (Queue, N) = P0 (Queue, N));
        pragma Assert (for all N in Real_Node => Owner (Ring, N) = O0 (Ring, N));
        pragma Assert (for all M in Queue_List => Head (M) = H0 (M));
        Prove_Reps (O0, Owner, H0, Head, List_Endpoint, List_Endpoint, H, None, Queue_Of (1, 0));
        pragma Assert (for all P2 in Process =>
                         (for all S2 in Slot => Head (Queue_Of (P2, S2)) = H0 (Queue_Of (P2, S2))));
        Prove_Map (H0, Head, List_Endpoint, List_Endpoint, 1, 0);
        Prove_Counts (O0, List_Endpoint, Owner, List_Endpoint, H, E);
        Prove_Stamps_Frame (O0, P0, Gen, Owner, Pos, Gen, List_Endpoint, Stamp);
        Prefix_None_Stale (Owner, Pos, First_Live, Stamp, Gen, E);
        Prove_Prefix (O0, P0, Stamp, Gen, FL0, Owner, Pos, Stamp, Gen, First_Live, E);
    end Rotate;

    procedure Revoke (E : Endpoint; New_Gen : Generation) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
        G0 : constant Generation_Array := Gen with Ghost;
        FL0 : constant Live_Array := First_Live with Ghost;
    begin
        Gen (E) := New_Gen;
        First_Live (E) := None;
        Prove_Stamps_Frame (Owner, Pos, G0, Owner, Pos, Gen, List_Endpoint, Stamp);
        Lemma_Ring_Of (E);
        Prove_Prefix (Owner, Pos, Stamp, G0, FL0, Owner, Pos, Stamp, Gen, First_Live, E);
    end Revoke;

    procedure Close (E : Endpoint) is
    begin
        Ended (E) := True;
    end Close;

    procedure Lemma_Empty_Means_None_Waits (E : Endpoint) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
    begin
        Lemma_Headed (Ring_Of (E));
        Lemma_Ring_Of (E);
        pragma Assert (Len (Ring_Of (E)) = 0);
        pragma Assert (Reps_In (Owner, Head, List_Endpoint));
        for N in Real_Node loop
            if Waits_At (N, E) then
                Lemma_Linked (Queue, N);
                Lemma_Headed (Owner (Queue, N));
                pragma Assert (Head (Owner (Queue, N)) /= None);
                Lemma_Rep (Owner, Head, List_Endpoint, Head (Owner (Queue, N)));
                pragma Assert (Owner (Ring, Head (Owner (Queue, N))) = Ring_Of (E));
                Lemma_Linked (Ring, Head (Owner (Queue, N)));
                pragma Assert (False);
            end if;
            pragma Loop_Invariant (for all M in Real_Node'First .. N => not Waits_At (M, E));
        end loop;
    end Lemma_Empty_Means_None_Waits;

    procedure Reopen (E : Endpoint; Life : Generation) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Stamps_In);
        G0 : constant Generation_Array := Gen with Ghost;
        FL0 : constant Live_Array := First_Live with Ghost;
    begin
        Lemma_Empty_Means_None_Waits (E);
        Lemma_Empty (Ring_Of (E));
        Lemma_Ring_Of (E);
        Ended (E) := False;
        Gen (E) := Life;
        First_Live (E) := None;
        Prove_Stamps_Frame (Owner, Pos, G0, Owner, Pos, Gen, List_Endpoint, Stamp);
        Prove_Prefix (Owner, Pos, Stamp, G0, FL0, Owner, Pos, Stamp, Gen, First_Live, E);
    end Reopen;

    procedure Lemma_No_Stale (E : Endpoint) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
    begin
        Lemma_Ring_Of (E);
        if Is_Empty (E) then
            Lemma_Empty_Means_None_Waits (E);
            return;
        end if;
        Lemma_Headed (Ring_Of (E));
        for N in Real_Node loop
            if Waits_At (N, E) then
                Lemma_Head_Stamp (N);
                Lemma_Rep (Owner, Head, List_Endpoint, Head (Owner (Queue, N)));
                Lemma_Unfold_Prefix (Owner, Pos, Stamp, Gen, First_Live, Head (Owner (Queue, N)), E);
                pragma Assert (not Is_Stale (N, E));
            end if;
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N => (if Waits_At (M, E) then not Is_Stale (M, E)));
        end loop;
    end Lemma_No_Stale;

end Endpoints;
