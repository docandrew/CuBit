-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Endpoints: fair waiting of blocked callers (IPC revision 2, S2).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Endpoints with SPARK_Mode is

    -- E's queues are E's, one per process.
    procedure Lemma_Queues_Of (E : Endpoint)
    with
        Ghost,
        Global => null,
        Post => (for all P in Process =>
                   Endpoint_Of (Queue_Of (E, P)) = E
                   and then Process_Of (Queue_Of (E, P)) = P);

    procedure Lemma_Queues_Of (E : Endpoint) is null;

    function Reps_In (O : Owner_Array; H : Head_Array) return Boolean is
      (for all N in Real_Node => Rep_Ok (O, H, N))
    with Ghost;

    -- A waiting thread that heads no queue is in no ring.
    procedure Lemma_Follower (O : Owner_Array; H : Head_Array; F : Waiter)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O, H) and then O (Queue, F) in Queue_List
                and then H (O (Queue, F)) /= F,
        Post => O (Ring, F) = No_List;

    procedure Lemma_Follower (O : Owner_Array; H : Head_Array; F : Waiter) is
    begin
        pragma Assert (Rep_Ok (O, H, F));
    end Lemma_Follower;

    -- A queue's head is in its endpoint's ring.
    procedure Lemma_Rep_In_Ring (O : Owner_Array; H : Head_Array; L : Queue_List)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O, H) and then H (L) /= None and then O (Queue, H (L)) = L,
        Post => O (Ring, H (L)) = Ring_Of (Endpoint_Of (L));

    procedure Lemma_Rep_In_Ring (O : Owner_Array; H : Head_Array; L : Queue_List) is
    begin
        pragma Assert (Rep_Ok (O, H, H (L)));
    end Lemma_Rep_In_Ring;

    -- The ring-and-queue agreement after an operation that moved only T,
    -- and F (none, or the thread that heads T's queue Q after it), and
    -- changed no queue's head but Q's.
    -- The agreement holds for any state with the same owners and the same
    -- queue heads (a ring's head may differ: Rotate).
    procedure Lemma_Reps_Same (O0, O1 : Owner_Array; H0, H1 : Head_Array)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O0, H0)
                and then (for all K in Kind => (for all N in Real_Node => O1 (K, N) = O0 (K, N)))
                and then (for all M in Queue_List => H1 (M) = H0 (M)),
        Post => Reps_In (O1, H1);

    procedure Lemma_Reps_Same (O0, O1 : Owner_Array; H0, H1 : Head_Array) is
    begin
        for N in Real_Node loop
            pragma Assert (Rep_Ok (O0, H0, N));
            pragma Assert (Rep_Ok (O1, H1, N));
            pragma Loop_Invariant (for all M in Real_Node range Real_Node'First .. N => Rep_Ok (O1, H1, M));
        end loop;
    end Lemma_Reps_Same;

    procedure Prove_Reps
      (O0, O1 : Owner_Array; H0, H1 : Head_Array; T : Waiter; F : Node; Q : Queue_List)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O0, H0)
                and then (for all N in Real_Node =>
                            (if N /= T and then N /= F then
                                O1 (Queue, N) = O0 (Queue, N)
                                and then O1 (Ring, N) = O0 (Ring, N)))
                and then (for all M in Queue_List => (if M /= Q then H1 (M) = H0 (M)))
                and then Rep_Ok (O1, H1, T)
                and then (if F /= None then Rep_Ok (O1, H1, F))
                and then (for all N in Real_Node =>
                            (if N /= T and then N /= F and then O0 (Queue, N) = Q
                             then (H1 (Q) = N) = (H0 (Q) = N))),
        Post => Reps_In (O1, H1);

    procedure Lemma_Rep (O : Owner_Array; H : Head_Array; N : Real_Node)
    with Ghost, Global => null, Pre => Reps_In (O, H), Post => Rep_Ok (O, H, N);
    procedure Lemma_Rep (O : Owner_Array; H : Head_Array; N : Real_Node) is null;

    procedure Lemma_Fold_Reps (O : Owner_Array; H : Head_Array)
    with Ghost, Global => null,
         Pre => (for all N in Real_Node => Rep_Ok (O, H, N)), Post => Reps_In (O, H);
    procedure Lemma_Fold_Reps (O : Owner_Array; H : Head_Array) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Rep_Ok);
    begin
        null;
    end Lemma_Fold_Reps;

    procedure Prove_Reps
      (O0, O1 : Owner_Array; H0, H1 : Head_Array; T : Waiter; F : Node; Q : Queue_List) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Reps_In);
    begin
        for N in Real_Node loop
            Lemma_Rep (O0, H0, N);
            if N /= T and then N /= F and then O0 (Queue, N) /= No_List then
                pragma Assert (O1 (Queue, N) = O0 (Queue, N) and then O1 (Ring, N) = O0 (Ring, N));
                if O0 (Queue, N) = Q then
                    pragma Assert ((H1 (Q) = N) = (H0 (Q) = N));
                else
                    pragma Assert (H1 (O0 (Queue, N)) = H0 (O0 (Queue, N)));
                end if;
                pragma Assert ((H1 (O1 (Queue, N)) = N) = (H0 (O0 (Queue, N)) = N));
            end if;
            pragma Assert (Rep_Ok (O1, H1, N));
            pragma Loop_Invariant (for all M in Real_Node'First .. N => Rep_Ok (O1, H1, M));
        end loop;
        Lemma_Fold_Reps (O1, H1);
    end Prove_Reps;

    -- Every head of E's queues is in E's ring.
    procedure Lemma_Reps_In_Ring (O : Owner_Array; H : Head_Array; E : Endpoint)
    with
        Ghost,
        Global => null,
        Pre  => Reps_In (O, H)
                and then (for all L in Real_List =>
                            (if H (L) /= None then O (Kind_Of (L), H (L)) = L)),
        Post => (for all P in Process =>
                   (if H (Queue_Of (E, P)) /= None then
                       O (Ring, H (Queue_Of (E, P))) = Ring_Of (E)));

    procedure Lemma_Reps_In_Ring (O : Owner_Array; H : Head_Array; E : Endpoint) is
    begin
        Lemma_Queues_Of (E);
        for P in Process loop
            if H (Queue_Of (E, P)) /= None then
                Lemma_Rep_In_Ring (O, H, Queue_Of (E, P));
            end if;
            pragma Loop_Invariant
              (for all P2 in Process'First .. P =>
                 (if H (Queue_Of (E, P2)) /= None then
                     O (Ring, H (Queue_Of (E, P2))) = Ring_Of (E)));
        end loop;
    end Lemma_Reps_In_Ring;

    ---------------------------------------------------------------------------
    -- Wait
    ---------------------------------------------------------------------------
    function Next_Process (E : Endpoint) return Process is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        R : constant Ring_List := Ring_Of (E);
    begin
        pragma Assert (Reps_In (Owner, Head));
        Lemma_Queues_Of (E);
        Lemma_Heads;
        Lemma_Headed (R);
        pragma Assert (Head (R) /= None and then Owner (Ring, Head (R)) = R);
        pragma Assert (Rep_Ok (Owner, Head, Head (R)));
        pragma Assert (Owner (Queue, Head (R)) in Queue_List
                       and then Endpoint_Of (Owner (Queue, Head (R))) = E
                       and then Head (Owner (Queue, Head (R))) = Head (R));
        pragma Assert (Queue_Of (E, Process_Of (Owner (Queue, Head (R)))) = Owner (Queue, Head (R)));
        return Process_Of (Owner (Queue, Head (R)));
    end Next_Process;

    procedure Wait (E : Endpoint; P : Process; T : Waiter) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        Q : constant Queue_List := Queue_Of (E, P);
        R : constant Ring_List := Ring_Of (E);
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
        L0 : constant Len_Array := Len with Ghost;
        First : constant Boolean := Head (Q) = None;
    begin
        pragma Assert (Reps_In (O0, H0));
        Lemma_Queues_Of (E);
        Lemma_Heads;
        Lemma_Headed (Q);
        if First then
            Lemma_Empty (Q);
            pragma Assert (for all N in Real_Node => O0 (Queue, N) /= Q);
            Insert_Tail (Queue, Q, T);
            pragma Assert (Head (Q) = T);
            pragma Assert (for all M in Real_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (Len (R) = L0 (R));
            pragma Assert (for all N in Real_Node =>
                             Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
            declare
                H1 : constant Head_Array := Head with Ghost;
                O1 : constant Owner_Array := Owner with Ghost;
            begin
                Insert_Tail (Ring, R, T);
                pragma Assert (for all M in Queue_List => Head (M) = H1 (M));
                pragma Assert (for all N in Real_Node => Owner (Queue, N) = O1 (Queue, N));
                pragma Assert (Pos (Ring, T) = L0 (R));
            end;
        else
            Lemma_Rep_In_Ring (O0, H0, Q);
            pragma Assert (Owner (Ring, Head (Q)) = R);
            Insert_Tail (Queue, Q, T);
            pragma Assert (Head (Q) = H0 (Q) and then Head (Q) /= T);
            pragma Assert (for all M in Real_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (for all N in Real_Node =>
                             Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
        end if;
        pragma Assert (for all N in Real_Node =>
                         (if N /= T then Owner (Queue, N) = O0 (Queue, N)
                                         and then Owner (Ring, N) = O0 (Ring, N)));
        pragma Assert (for all M in Queue_List => (if M /= Q then Head (M) = H0 (M)));
        pragma Assert (Rep_Ok (Owner, Head, T));
        pragma Assert (if First then (for all N in Real_Node => O0 (Queue, N) /= Q)
                       else Head (Q) = H0 (Q));
        Prove_Reps (O0, Owner, H0, Head, T, None, Q);
        pragma Assert (for all P2 in Process =>
                         (if H0 (Queue_Of (E, P2)) /= None then
                             Head (Queue_Of (E, P2)) = H0 (Queue_Of (E, P2))
                             and then H0 (Queue_Of (E, P2)) /= T));
    end Wait;

    ---------------------------------------------------------------------------
    -- Take
    ---------------------------------------------------------------------------
    procedure Take (E : Endpoint; T : out Waiter) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        R : constant Ring_List := Ring_Of (E);
        H : constant Node := Head (R);
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
    begin
        pragma Assert (Reps_In (O0, H0));
        Lemma_Queues_Of (E);
        Lemma_Heads;
        Lemma_Headed (R);
        pragma Assert (H /= None and then Owner (Ring, H) = R and then Pos (Ring, H) = 0);
        T := H;
        declare
            Q : constant Queue_List := Owner (Queue, T);
            F : constant Node := Next (Queue, T);
        begin
            pragma Assert (Endpoint_Of (Q) = E and then Head (Q) = T);
            Lemma_Alone (Queue, T);
            if F /= T then
                Lemma_Follower (O0, H0, F);
                pragma Assert (O0 (Ring, F) = No_List and then O0 (Queue, F) = Q);
            end if;
            Remove (Queue, Q, T);
            pragma Assert (Head (Q) = (if F = T then None else F));
            pragma Assert (for all M in Real_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (for all N in Real_Node =>
                             Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
            declare
                H1 : constant Head_Array := Head with Ghost;
                O1 : constant Owner_Array := Owner with Ghost;
            begin
                Remove (Ring, R, T);
                pragma Assert (for all M in Queue_List => Head (M) = H1 (M));
                pragma Assert (for all N in Real_Node => Owner (Queue, N) = O1 (Queue, N));
                pragma Assert (for all N in Real_Node =>
                                 (if N /= T and then O0 (Ring, N) = R then
                                     Owner (Ring, N) = R and then Pos (Ring, N) = P0 (Ring, N) - 1));
            end;
            if Head (Q) /= None then
                pragma Assert (Owner (Ring, F) = No_List);
                declare
                    O2 : constant Owner_Array := Owner with Ghost;
                    P2 : constant Pos_Array := Pos with Ghost;
                    H2 : constant Head_Array := Head with Ghost;
                begin
                    Insert_Tail (Ring, R, F);
                    pragma Assert (for all M in Queue_List => Head (M) = H2 (M));
                    pragma Assert (for all N in Real_Node =>
                                     (if N /= F then Owner (Ring, N) = O2 (Ring, N)
                                                     and then Pos (Ring, N) = P2 (Ring, N)));
                    pragma Assert (for all N in Real_Node => Owner (Queue, N) = O2 (Queue, N));
                end;
            end if;
            pragma Assert (for all N in Real_Node =>
                             (if N /= T then Owner (Queue, N) = O0 (Queue, N)));
            pragma Assert (for all N in Real_Node =>
                             (if N /= T and then N /= F then Owner (Ring, N) = O0 (Ring, N)));
            pragma Assert (for all M in Queue_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (Rep_Ok (Owner, Head, T));
            pragma Assert (if F /= T then Rep_Ok (Owner, Head, F));
            Prove_Reps (O0, Owner, H0, Head, T, (if F = T then None else F), Q);
            Lemma_Reps_In_Ring (O0, H0, E);
            pragma Assert (for all P2 in Process =>
                             (if H0 (Queue_Of (E, P2)) /= None and then H0 (Queue_Of (E, P2)) /= T
                              then Queue_Of (E, P2) /= Q
                                   and then Head (Queue_Of (E, P2)) = H0 (Queue_Of (E, P2))
                                   and then O0 (Ring, H0 (Queue_Of (E, P2))) = R
                                   and then H0 (Queue_Of (E, P2)) /= F));
        end;
    end Take;

    procedure Rotate (E : Endpoint) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        R : constant Ring_List := Ring_Of (E);
        H : constant Node := Head (R);
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
    begin
        pragma Assert (Reps_In (O0, H0));
        Lemma_Queues_Of (E);
        Lemma_Heads;
        Lemma_Headed (R);
        Lemma_Reps_In_Ring (O0, H0, E);
        pragma Assert (H /= None and then Owner (Ring, H) = R and then Pos (Ring, H) = 0);
        Remove (Ring, R, H);
        pragma Assert (for all N in Real_Node =>
                         (if N /= H and then O0 (Ring, N) = R then
                             Owner (Ring, N) = R and then Pos (Ring, N) = P0 (Ring, N) - 1));
        declare
            O1 : constant Owner_Array := Owner with Ghost;
            P1 : constant Pos_Array := Pos with Ghost;
        begin
            Insert_Tail (Ring, R, H);
            pragma Assert (for all N in Real_Node =>
                             (if N /= H then Owner (Ring, N) = O1 (Ring, N)
                                             and then Pos (Ring, N) = P1 (Ring, N)));
        end;
        pragma Assert (for all N in Real_Node => Owner (Queue, N) = O0 (Queue, N));
        pragma Assert (for all N in Real_Node => Owner (Ring, N) = O0 (Ring, N));
        pragma Assert (for all M in Queue_List => Head (M) = H0 (M));
        Lemma_Reps_Same (O0, Owner, H0, Head);
    end Rotate;

    ---------------------------------------------------------------------------
    -- Cancel
    ---------------------------------------------------------------------------
    procedure Cancel (E : Endpoint; P : Process; T : Waiter) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
        Q : constant Queue_List := Queue_Of (E, P);
        R : constant Ring_List := Ring_Of (E);
        O0 : constant Owner_Array := Owner with Ghost;
        H0 : constant Head_Array := Head with Ghost;
        P0 : constant Pos_Array := Pos with Ghost;
        F : constant Node := Next (Queue, T);
        Was_Head : constant Boolean := Head (Q) = T;
    begin
        pragma Assert (Reps_In (O0, H0));
        Lemma_Queues_Of (E);
        Lemma_Heads;
        Lemma_Alone (Queue, T);
        if Was_Head and then F /= T then
            Lemma_Follower (O0, H0, F);
        end if;
        if Was_Head then
            Lemma_Rep_In_Ring (O0, H0, Q);
        elsif Owner (Ring, T) /= No_List then
            Lemma_Follower (O0, H0, T);
        end if;
        if Was_Head then
            pragma Assert (Owner (Ring, T) = R);
            Remove (Queue, Q, T);
            pragma Assert (Head (Q) = (if F = T then None else F));
            pragma Assert (for all M in Real_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (for all N in Real_Node =>
                             Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
            declare
                H1 : constant Head_Array := Head with Ghost;
                O1 : constant Owner_Array := Owner with Ghost;
            begin
                if F = T then
                    Remove (Ring, R, T);
                    pragma Assert (for all N in Real_Node =>
                                     (if N /= T and then O0 (Ring, N) = R then
                                         Owner (Ring, N) = R
                                         and then Pos (Ring, N) <= P0 (Ring, N)));
                else
                    pragma Assert (F /= None and then Owner (Ring, F) = No_List);
                    Replace (Ring, R, T, F);
                    pragma Assert (for all N in Real_Node =>
                                     (if N /= T and then N /= F then
                                         Owner (Ring, N) = O0 (Ring, N)
                                         and then Pos (Ring, N) = P0 (Ring, N)));
                end if;
                pragma Assert (for all M in Queue_List => Head (M) = H1 (M));
                pragma Assert (for all N in Real_Node => Owner (Queue, N) = O1 (Queue, N));
            end;
        else
            pragma Assert (Owner (Ring, T) = No_List);
            Remove (Queue, Q, T);
            pragma Assert (Head (Q) = H0 (Q));
            pragma Assert (for all M in Real_List => (if M /= Q then Head (M) = H0 (M)));
            pragma Assert (for all N in Real_Node =>
                             Owner (Ring, N) = O0 (Ring, N) and then Pos (Ring, N) = P0 (Ring, N));
        end if;
        pragma Assert (for all N in Real_Node =>
                         (if N /= T then Owner (Queue, N) = O0 (Queue, N)));
        pragma Assert (for all N in Real_Node =>
                         (if N /= T and then N /= F then Owner (Ring, N) = O0 (Ring, N)));
        pragma Assert (for all M in Queue_List => (if M /= Q then Head (M) = H0 (M)));
        pragma Assert (Rep_Ok (Owner, Head, T));
        if Was_Head then
            pragma Assert (if F /= T then Rep_Ok (Owner, Head, F));
            Prove_Reps (O0, Owner, H0, Head, T, (if F = T then None else F), Q);
        else
            Prove_Reps (O0, Owner, H0, Head, T, None, Q);
        end if;
    end Cancel;

    ---------------------------------------------------------------------------
    -- Close, Reopen
    ---------------------------------------------------------------------------
    procedure Close (E : Endpoint) is
    begin
        Ended (E) := True;
    end Close;

    procedure Reopen (E : Endpoint) is
    begin
        Ended (E) := False;
    end Reopen;

    procedure Lemma_Empty_Means_None_Waits (E : Endpoint) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Valid);
    begin
        Lemma_Headed (Ring_Of (E));
        pragma Assert (Len (Ring_Of (E)) = 0);
        pragma Assert (Reps_In (Owner, Head));
        for N in Real_Node loop
            if Waits_At (N, E) then
                Lemma_Linked (Queue, N);
                Lemma_Headed (Owner (Queue, N));
                pragma Assert (Head (Owner (Queue, N)) /= None);
                Lemma_Rep_In_Ring (Owner, Head, Owner (Queue, N));
                pragma Assert
                  (Owner (Ring, Head (Owner (Queue, N))) = Ring_Of (E));
                Lemma_Linked (Ring, Head (Owner (Queue, N)));
                pragma Assert (Pos (Ring, Head (Owner (Queue, N))) < Len (Ring_Of (E)));
                pragma Assert (False);
            end if;
            pragma Loop_Invariant (for all M in Real_Node'First .. N => not Waits_At (M, E));
        end loop;
    end Lemma_Empty_Means_None_Waits;

end Endpoints;
