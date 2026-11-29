-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Intrusive circular lists of an endpoint's waiters (IPC revision 2, S2).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Endpoint_Lists with SPARK_Mode is

    ---------------------------------------------------------------------------
    -- Counting lemmas: one thread's list changes, every other stays.
    ---------------------------------------------------------------------------
    -- No thread up to Upto changed lists of kind K.
    procedure Lemma_Count_Frame
      (O1, O2 : Owner_Array; K : Kind; L : List_Ref; Upto : Node)
    with
        Ghost,
        Global => null,
        Subprogram_Variant => (Decreases => Upto),
        Pre  => (for all N in Real_Node =>
                   (if N <= Upto then (O1 (K, N) = L) = (O2 (K, N) = L))),
        Post => Count_In (O1, K, L, Upto) = Count_In (O2, K, L, Upto);

    procedure Lemma_Count_Frame
      (O1, O2 : Owner_Array; K : Kind; L : List_Ref; Upto : Node) is
    begin
        if Upto /= None then
            Lemma_Count_Frame (O1, O2, K, L, Upto - 1);
        end if;
    end Lemma_Count_Frame;

    -- Thread X joins L; nothing else changes membership of L.
    procedure Lemma_Count_Join
      (O1, O2 : Owner_Array; K : Kind; L : List_Ref; X : Real_Node; Upto : Node)
    with
        Ghost,
        Global => null,
        Subprogram_Variant => (Decreases => Upto),
        Pre  => X <= Upto and then O1 (K, X) /= L and then O2 (K, X) = L
                and then (for all N in Real_Node =>
                            (if N /= X then (O1 (K, N) = L) = (O2 (K, N) = L))),
        Post => Count_In (O2, K, L, Upto) = Count_In (O1, K, L, Upto) + 1;

    procedure Lemma_Count_Join
      (O1, O2 : Owner_Array; K : Kind; L : List_Ref; X : Real_Node; Upto : Node) is
    begin
        if Upto = X then
            Lemma_Count_Frame (O1, O2, K, L, Upto - 1);
        else
            Lemma_Count_Join (O1, O2, K, L, X, Upto - 1);
        end if;
    end Lemma_Count_Join;

    -- Thread X leaves L; nothing else changes membership of L.
    procedure Lemma_Count_Leave
      (O1, O2 : Owner_Array; K : Kind; L : List_Ref; X : Real_Node; Upto : Node)
    with
        Ghost,
        Global => null,
        Subprogram_Variant => (Decreases => Upto),
        Pre  => X <= Upto and then O1 (K, X) = L and then O2 (K, X) /= L
                and then (for all N in Real_Node =>
                            (if N /= X then (O1 (K, N) = L) = (O2 (K, N) = L))),
        Post => Count_In (O1, K, L, Upto) >= 1
                and then Count_In (O2, K, L, Upto) = Count_In (O1, K, L, Upto) - 1;

    procedure Lemma_Count_Leave
      (O1, O2 : Owner_Array; K : Kind; L : List_Ref; X : Real_Node; Upto : Node) is
    begin
        if Upto = X then
            Lemma_Count_Frame (O1, O2, K, L, Upto - 1);
        else
            Lemma_Count_Leave (O1, O2, K, L, X, Upto - 1);
        end if;
    end Lemma_Count_Leave;

    -- A list that does not hold X holds fewer than every thread.
    procedure Lemma_Count_Room
      (O : Owner_Array; K : Kind; L : List_Ref; X : Real_Node; Upto : Node)
    with
        Ghost,
        Global => null,
        Subprogram_Variant => (Decreases => Upto),
        Pre  => X <= Upto and then O (K, X) /= L,
        Post => Count_In (O, K, L, Upto) < Natural (Upto);

    procedure Lemma_Count_Room
      (O : Owner_Array; K : Kind; L : List_Ref; X : Real_Node; Upto : Node) is
    begin
        if Upto /= X then
            Lemma_Count_Room (O, K, L, X, Upto - 1);
        end if;
    end Lemma_Count_Room;

    -- Every list's count but L's is unchanged when only lists L and No_List
    -- gained or lost threads of kind K.
    procedure Lemma_Counts_Kept
      (O1, O2 : Owner_Array; K : Kind; L : Real_List; X : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => (O1 (K, X) in L | No_List) and then (O2 (K, X) in L | No_List)
                and then (for all J in Kind =>
                            (for all N in Real_Node =>
                               (if J /= K or else N /= X then O1 (J, N) = O2 (J, N)))),
        Post => (for all M in Real_List =>
                   (if M /= L then
                       Count_In (O1, Kind_Of (M), M, Real_Node'Last) =
                       Count_In (O2, Kind_Of (M), M, Real_Node'Last)));

    procedure Lemma_Counts_Kept
      (O1, O2 : Owner_Array; K : Kind; L : Real_List; X : Real_Node) is
        pragma Unreferenced (K, X);
    begin
        for M in Real_List loop
            if M /= L then
                Lemma_Count_Frame (O1, O2, Kind_Of (M), M, Real_Node'Last);
            end if;
            pragma Loop_Invariant
              (for all M2 in Real_List'First .. M =>
                 (if M2 /= L then
                     Count_In (O1, Kind_Of (M2), M2, Real_Node'Last) =
                     Count_In (O2, Kind_Of (M2), M2, Real_Node'Last)));
        end loop;
    end Lemma_Counts_Kept;

    -- X joined (Delta = 1) or left (Delta = -1) L, nothing else changed list.
    procedure Prove_Counted
      (S0, S1 : Snapshot; K : Kind; L : Real_List; X : Real_Node; Joined : Boolean)
    with
        Ghost,
        Global => null,
        Pre  => Counted (S0) and then Fits (K, L)
                and then (if Joined then S0.O (K, X) = No_List and then S1.O (K, X) = L
                          else S0.O (K, X) = L and then S1.O (K, X) = No_List)
                and then (for all J in Kind =>
                            (for all N in Real_Node =>
                               (if J /= K or else N /= X then S0.O (J, N) = S1.O (J, N))))
                and then (for all M in Real_List => (if M /= L then S1.Ln (M) = S0.Ln (M)))
                and then S1.Ln (L) = (if Joined then S0.Ln (L) + 1 else S0.Ln (L) - 1),
        Post => Counted (S1);

    procedure Prove_Counted
      (S0, S1 : Snapshot; K : Kind; L : Real_List; X : Real_Node; Joined : Boolean) is
    begin
        if Joined then
            Lemma_Count_Join (S0.O, S1.O, K, L, X, Real_Node'Last);
        else
            Lemma_Count_Leave (S0.O, S1.O, K, L, X, Real_Node'Last);
        end if;
        Lemma_Counts_Kept (S0.O, S1.O, K, L, X);
        pragma Assert (S1.Ln (L) = Count_In (S1.O, Kind_Of (L), L, Real_Node'Last));
    end Prove_Counted;

    ---------------------------------------------------------------------------
    -- The other kind's lists are untouched by an operation on kind K.
    ---------------------------------------------------------------------------
    function Kind_Kept (S0, S1 : Snapshot; K : Kind) return Boolean is
      (for all J in Kind =>
         (if J /= K then
             (for all M in Real_Node =>
                S1.Nx (J, M) = S0.Nx (J, M) and then S1.Pv (J, M) = S0.Pv (J, M)
                and then S1.O (J, M) = S0.O (J, M) and then S1.Ps (J, M) = S0.Ps (J, M))))
    with Ghost;


    -- Hidden in the proofs below unless named: unfolded together, the
    -- quantified parts of the invariant over one snapshot send the
    -- provers' instantiation round a list's links without end. Each fact
    -- is taken out of them for one thread by a lemma with a small context.

    procedure Lemma_Node (S : Snapshot; K : Kind; N : Real_Node)
    with Ghost, Global => null, Pre => Nodes_Ok (S), Post => Node_Ok (S, K, N);
    procedure Lemma_Node (S : Snapshot; K : Kind; N : Real_Node) is null;

    procedure Lemma_Head (S : Snapshot; L : Real_List)
    with Ghost, Global => null, Pre => Heads_Ok (S), Post => Head_Ok (S, L);
    procedure Lemma_Head (S : Snapshot; L : Real_List) is null;

    procedure Lemma_Unique (S : Snapshot; K : Kind; N, M : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Distinct_Ok (S) and then S.O (K, N) /= No_List
                and then S.O (K, M) = S.O (K, N) and then S.Ps (K, M) = S.Ps (K, N),
        Post => M = N;

    procedure Lemma_Unique (S : Snapshot; K : Kind; N, M : Real_Node) is
        pragma Unreferenced (M);
    begin
        pragma Assert (Alone_At (S, K, N));
    end Lemma_Unique;

    procedure Lemma_Fold_Nodes (S : Snapshot)
    with
        Ghost,
        Global => null,
        Pre  => (for all K in Kind => (for all N in Real_Node => Node_Ok (S, K, N))),
        Post => Nodes_Ok (S);

    procedure Lemma_Fold_Nodes (S : Snapshot) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Node_Ok);
    begin
        null;
    end Lemma_Fold_Nodes;

    procedure Lemma_Fold_Heads (S : Snapshot)
    with
        Ghost,
        Global => null,
        Pre  => (for all L in Real_List => Head_Ok (S, L)),
        Post => Heads_Ok (S);

    procedure Lemma_Fold_Heads (S : Snapshot) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Head_Ok);
    begin
        null;
    end Lemma_Fold_Heads;

    -- A thread of the other kind than K: everything it is checked against
    -- is unchanged.
    procedure Other_At (S0, S1 : Snapshot; K, J : Kind; L : Real_List; M : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => J /= K and then Fits (K, L) and then Nodes_Ok (S0)
                and then Kind_Kept (S0, S1, K)
                and then (for all L2 in Real_List =>
                            (if L2 /= L then S1.Ln (L2) = S0.Ln (L2)
                                             and then S1.Hd (L2) = S0.Hd (L2))),
        Post => Node_Ok (S1, J, M);

    procedure Other_At (S0, S1 : Snapshot; K, J : Kind; L : Real_List; M : Real_Node) is
        pragma Unreferenced (K, L, S1);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
    begin
        Lemma_Node (S0, J, M);
    end Other_At;

    ---------------------------------------------------------------------------
    -- Insert_Tail's change
    ---------------------------------------------------------------------------
    function Is_Insert
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node)
       return Boolean
    is
      (Fits (K, L) and then S0.O (K, N) = No_List
       and then H = S0.Hd (L)
       and then (if H /= None then T = S0.Pv (K, H) and then T /= None else T = None)
       and then (for all J in Kind =>
                   (for all M in Real_Node =>
                      S1.O (J, M) = (if J = K and then M = N then L else S0.O (J, M))
                      and then S1.Ps (J, M) =
                        (if J = K and then M = N then S0.Ln (L) else S0.Ps (J, M))
                      and then S1.Nx (J, M) =
                        (if J /= K then S0.Nx (J, M)
                         elsif M = N then (if H = None then N else H)
                         elsif M = T then N
                         else S0.Nx (J, M))
                      and then S1.Pv (J, M) =
                        (if J /= K then S0.Pv (J, M)
                         elsif M = N then (if H = None then N else T)
                         elsif M = H then N
                         else S0.Pv (J, M))))
       and then (for all L2 in Real_List =>
                   S1.Hd (L2) = (if L2 = L and then H = None then N else S0.Hd (L2))
                   and then S1.Ln (L2) = (if L2 = L then S0.Ln (L) + 1 else S0.Ln (L2))))
    with Ghost, Pre => S0.Ln (L) < Natural'Last;

    procedure Insert_At
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node;
       M : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Nodes_Ok (S0) and then Heads_Ok (S0) and then Distinct_Ok (S0)
                and then S0.Ln (L) < Natural'Last
                and then Is_Insert (S0, S1, K, L, N, H, T),
        Post => Node_Ok (S1, K, M);

    procedure Insert_At
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node;
       M : Real_Node)
    is
        pragma Unreferenced (S1);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Heads_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
    begin
        Lemma_Head (S0, L);
        Lemma_Node (S0, K, M);
        if H /= None then
            Lemma_Node (S0, K, H);
            Lemma_Node (S0, K, T);
            pragma Assert (S0.O (K, T) = L and then S0.Ps (K, T) = S0.Ln (L) - 1);
        end if;
        if M = N then
            return;
        end if;
        if S0.O (K, M) /= No_List then
            Lemma_Node (S0, K, S0.Nx (K, M));
            Lemma_Node (S0, K, S0.Pv (K, M));
            if S0.O (K, M) = L then
                -- Only the tail is last, only the head first.
                if S0.Ps (K, M) = S0.Ln (L) - 1 then
                    Lemma_Unique (S0, K, T, M);
                end if;
                if S0.Ps (K, M) = 0 then
                    Lemma_Unique (S0, K, H, M);
                end if;
            else
                pragma Assert (S0.O (K, S0.Nx (K, M)) /= L
                               and then S0.O (K, S0.Pv (K, M)) /= L);
            end if;
        end if;
    end Insert_At;

    -- Positions stay distinct: N joins after every thread of L.
    procedure Distinct_Insert
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node)
    with
        Ghost,
        Global => null,
        Pre  => Nodes_Ok (S0) and then Distinct_Ok (S0) and then S0.Ln (L) < Natural'Last
                and then Is_Insert (S0, S1, K, L, N, H, T),
        Post => Distinct_Ok (S1);

    procedure Distinct_Insert
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node)
    is
        pragma Unreferenced (H, N, T);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
    begin
        for M in Real_Node loop
            Lemma_Node (S0, K, M);
            pragma Loop_Invariant
              (for all M2 in Real_Node'First .. M =>
                 (if S0.O (K, M2) = L then S0.Ps (K, M2) < S0.Ln (L)));
        end loop;
        for J in Kind loop
            for M in Real_Node loop
                pragma Assert (Alone_At (S0, J, M));
                pragma Assert (Alone_At (S1, J, M));
                pragma Loop_Invariant
                  (for all M2 in Real_Node'First .. M => Alone_At (S1, J, M2));
            end loop;
            pragma Loop_Invariant
              (for all J2 in Kind'First .. J =>
                 (for all M in Real_Node => Alone_At (S1, J2, M)));
        end loop;
    end Distinct_Insert;

    -- Insert_Tail keeps the invariant.
    procedure Theorem_Insert
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node)
    with
        Ghost,
        Global => null,
        Pre  => Valid_In (S0) and then S0.Ln (L) < Natural'Last
                and then Is_Insert (S0, S1, K, L, N, H, T),
        Post => Valid_In (S1);

    procedure Theorem_Insert
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; H, T : Node)
    is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Node_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Count_In);
    begin
        for J in Kind loop
            for M in Real_Node loop
                if J = K then
                    Insert_At (S0, S1, K, L, N, H, T, M);
                else
                    Other_At (S0, S1, K, J, L, M);
                end if;
                pragma Loop_Invariant
                  (for all M2 in Real_Node'First .. M => Node_Ok (S1, J, M2));
            end loop;
            pragma Loop_Invariant
              (for all J2 in Kind'First .. J =>
                 (for all M in Real_Node => Node_Ok (S1, J2, M)));
        end loop;
        Lemma_Fold_Nodes (S1);
        Lemma_Head (S0, L);
        for L2 in Real_List loop
            Lemma_Head (S0, L2);
            if L2 = L then
                pragma Assert (Head_Ok (S1, L2));
            else
                pragma Assert (if S0.Hd (L2) /= None and then Kind_Of (L2) = K
                               then S0.Hd (L2) /= N);
                pragma Assert (Head_Ok (S1, L2));
            end if;
            pragma Loop_Invariant (for all L3 in Real_List'First .. L2 => Head_Ok (S1, L3));
        end loop;
        Lemma_Fold_Heads (S1);
        Distinct_Insert (S0, S1, K, L, N, H, T);
        Prove_Counted (S0, S1, K, L, N, Joined => True);
    end Theorem_Insert;

    ---------------------------------------------------------------------------
    -- Remove's change
    ---------------------------------------------------------------------------
    function Is_Remove
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node)
       return Boolean
    is
      (Fits (K, L) and then S0.O (K, N) = L
       and then P = S0.Pv (K, N) and then X = S0.Nx (K, N)
       and then P /= None and then X /= None and then S0.Ln (L) > 0
       and then (for all J in Kind =>
                   (for all M in Real_Node =>
                      S1.O (J, M) = (if J = K and then M = N then No_List else S0.O (J, M))
                      and then S1.Ps (J, M) =
                        (if J = K and then M = N then 0
                         elsif J = K and then S0.O (J, M) = L
                               and then S0.Ps (J, M) > S0.Ps (K, N)
                         then S0.Ps (J, M) - 1
                         else S0.Ps (J, M))
                      and then S1.Nx (J, M) =
                        (if J /= K then S0.Nx (J, M)
                         elsif M = N then None
                         elsif X /= N and then M = P then X
                         else S0.Nx (J, M))
                      and then S1.Pv (J, M) =
                        (if J /= K then S0.Pv (J, M)
                         elsif M = N then None
                         elsif X /= N and then M = X then P
                         else S0.Pv (J, M))))
       and then (for all L2 in Real_List =>
                   S1.Hd (L2) =
                     (if L2 /= L then S0.Hd (L2)
                      elsif X = N then None
                      elsif S0.Hd (L) = N then X
                      else S0.Hd (L))
                   and then S1.Ln (L2) = (if L2 = L then S0.Ln (L) - 1 else S0.Ln (L2))))
    with Ghost;

    procedure Remove_At
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node;
       M : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Nodes_Ok (S0) and then Heads_Ok (S0) and then Distinct_Ok (S0)
                and then Is_Remove (S0, S1, K, L, N, P, X),
        Post => Node_Ok (S1, K, M);

    procedure Remove_At
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node;
       M : Real_Node)
    is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Heads_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
    begin
        Lemma_Head (S0, L);
        Lemma_Node (S0, K, N);
        Lemma_Node (S0, K, P);
        Lemma_Node (S0, K, X);
        if S0.Ln (L) = 1 then
            Lemma_Unique (S0, K, N, X);
        end if;
        pragma Assert ((X = N) = (S0.Ln (L) = 1));
        if X = N then
            pragma Assert (S0.Hd (L) = N);
        end if;
        if M = N then
            return;
        end if;
        Lemma_Node (S0, K, M);
        if S0.O (K, M) /= No_List then
            Lemma_Node (S0, K, S0.Nx (K, M));
            Lemma_Node (S0, K, S0.Pv (K, M));
            if S0.O (K, M) = L then
                if S0.Ps (K, M) = S0.Ps (K, N) then
                    Lemma_Unique (S0, K, N, M);
                end if;
                -- Only P precedes N, only X follows it.
                if S0.Nx (K, M) = N then
                    pragma Assert (S0.Ps (K, M) = S0.Ps (K, P));
                    Lemma_Unique (S0, K, P, M);
                end if;
                if S0.Pv (K, M) = N then
                    pragma Assert (S0.Ps (K, M) = S0.Ps (K, X));
                    Lemma_Unique (S0, K, X, M);
                end if;
                if S0.Ps (K, M) = 0 and then S0.Hd (L) /= M then
                    Lemma_Unique (S0, K, S0.Hd (L), M);
                end if;
                -- M's neighbours are N only where they must be.
                if S0.Ps (K, S0.Nx (K, M)) = S0.Ps (K, N) then
                    Lemma_Unique (S0, K, N, S0.Nx (K, M));
                end if;
                if S0.Ps (K, S0.Pv (K, M)) = S0.Ps (K, N) then
                    Lemma_Unique (S0, K, N, S0.Pv (K, M));
                end if;
                if S0.Ps (K, X) = S0.Ps (K, P) then
                    Lemma_Unique (S0, K, P, X);
                end if;
                -- Who is last afterwards, and the head it points to.
                if S0.Ps (K, N) = 0 then
                    Lemma_Unique (S0, K, N, S0.Hd (L));
                    pragma Assert (S0.Hd (L) = N);
                end if;
                if M = P then
                    if S0.Ps (K, N) = S0.Ln (L) - 1 then
                        pragma Assert (X = S0.Hd (L));
                    end if;
                elsif S0.Ps (K, M) = S0.Ln (L) - 1 then
                    pragma Assert (S0.Nx (K, M) = S0.Hd (L));
                    pragma Assert (S0.Hd (L) /= N);
                end if;
                if M = P then
                    pragma Assert (Node_Ok (S1, K, M));
                elsif M = X then
                    pragma Assert (Node_Ok (S1, K, M));
                elsif S0.Ps (K, M) < S0.Ps (K, N) then
                    pragma Assert (Node_Ok (S1, K, M));
                else
                    pragma Assert (Node_Ok (S1, K, M));
                end if;
            else
                pragma Assert (S0.O (K, S0.Nx (K, M)) /= L
                               and then S0.O (K, S0.Pv (K, M)) /= L);
            end if;
        end if;
    end Remove_At;

    procedure Distinct_Remove
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node)
    with
        Ghost,
        Global => null,
        Pre  => Distinct_Ok (S0) and then Is_Remove (S0, S1, K, L, N, P, X),
        Post => Distinct_Ok (S1);

    procedure Distinct_Remove
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node) is
        pragma Unreferenced (P, X);
    begin
        pragma Assert (Alone_At (S0, K, N));
        for J in Kind loop
            for M in Real_Node loop
                pragma Assert (Alone_At (S0, J, M));
                pragma Assert (if J = K and then M /= N and then S0.O (K, M) = L
                               then S0.Ps (K, M) /= S0.Ps (K, N));
                pragma Assert (Alone_At (S1, J, M));
                pragma Loop_Invariant
                  (for all M2 in Real_Node'First .. M => Alone_At (S1, J, M2));
            end loop;
            pragma Loop_Invariant
              (for all J2 in Kind'First .. J =>
                 (for all M in Real_Node => Alone_At (S1, J2, M)));
        end loop;
    end Distinct_Remove;

    procedure Remove_Head
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node)
    with
        Ghost,
        Global => null,
        Pre  => Nodes_Ok (S0) and then Heads_Ok (S0) and then Distinct_Ok (S0)
                and then Is_Remove (S0, S1, K, L, N, P, X),
        Post => Head_Ok (S1, L);

    procedure Remove_Head
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node)
    is
        pragma Unreferenced (S1, P);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Heads_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
    begin
        Lemma_Head (S0, L);
        Lemma_Node (S0, K, N);
        if S0.Ln (L) = 1 then
            Lemma_Unique (S0, K, N, X);
        end if;
        pragma Assert ((X = N) = (S0.Ln (L) = 1));
        if S0.Hd (L) = N and then X /= N then
            pragma Assert (S0.Ps (K, X) = 1);
        end if;
    end Remove_Head;

    procedure Theorem_Remove
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node)
    with
        Ghost,
        Global => null,
        Pre  => Valid_In (S0) and then Is_Remove (S0, S1, K, L, N, P, X),
        Post => Valid_In (S1);

    procedure Theorem_Remove
      (S0, S1 : Snapshot; K : Kind; L : Real_List; N : Real_Node; P, X : Node)
    is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Node_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Count_In);
    begin
        for J in Kind loop
            for M in Real_Node loop
                if J = K then
                    Remove_At (S0, S1, K, L, N, P, X, M);
                else
                    Other_At (S0, S1, K, J, L, M);
                end if;
                pragma Loop_Invariant
                  (for all M2 in Real_Node'First .. M => Node_Ok (S1, J, M2));
            end loop;
            pragma Loop_Invariant
              (for all J2 in Kind'First .. J =>
                 (for all M in Real_Node => Node_Ok (S1, J2, M)));
        end loop;
        Lemma_Fold_Nodes (S1);
        Lemma_Node (S0, K, N);
        for L2 in Real_List loop
            Lemma_Head (S0, L2);
            if L2 = L then
                Remove_Head (S0, S1, K, L, N, P, X);
            else
                pragma Assert (if S0.Hd (L2) /= None and then Kind_Of (L2) = K
                               then S0.Hd (L2) /= N);
                pragma Assert (Head_Ok (S1, L2));
            end if;
            pragma Loop_Invariant (for all L3 in Real_List'First .. L2 => Head_Ok (S1, L3));
        end loop;
        Lemma_Fold_Heads (S1);
        Distinct_Remove (S0, S1, K, L, N, P, X);
        Prove_Counted (S0, S1, K, L, N, Joined => False);
    end Theorem_Remove;

    ---------------------------------------------------------------------------
    -- Replace's change
    ---------------------------------------------------------------------------
    function Is_Replace
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node)
       return Boolean
    is
      (Fits (K, L) and then S0.O (K, Old) = L and then S0.O (K, Fresh) = No_List
       and then P = S0.Pv (K, Old) and then X = S0.Nx (K, Old)
       and then P /= None and then X /= None
       and then (for all J in Kind =>
                   (for all M in Real_Node =>
                      S1.O (J, M) =
                        (if J = K and then M = Old then No_List
                         elsif J = K and then M = Fresh then L
                         else S0.O (J, M))
                      and then S1.Ps (J, M) =
                        (if J = K and then M = Old then 0
                         elsif J = K and then M = Fresh then S0.Ps (K, Old)
                         else S0.Ps (J, M))
                      and then S1.Nx (J, M) =
                        (if J /= K then S0.Nx (J, M)
                         elsif M = Old then None
                         elsif M = Fresh then (if X = Old then Fresh else X)
                         elsif X /= Old and then M = P then Fresh
                         else S0.Nx (J, M))
                      and then S1.Pv (J, M) =
                        (if J /= K then S0.Pv (J, M)
                         elsif M = Old then None
                         elsif M = Fresh then (if X = Old then Fresh else P)
                         elsif X /= Old and then M = X then Fresh
                         else S0.Pv (J, M))))
       and then (for all L2 in Real_List =>
                   S1.Hd (L2) =
                     (if L2 = L and then S0.Hd (L) = Old then Fresh else S0.Hd (L2))
                   and then S1.Ln (L2) = S0.Ln (L2)))
    with Ghost;

    procedure Replace_At
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node;
       M : Real_Node)
    with
        Ghost,
        Global => null,
        Pre  => Nodes_Ok (S0) and then Heads_Ok (S0) and then Distinct_Ok (S0)
                and then Is_Replace (S0, S1, K, L, Old, Fresh, P, X),
        Post => Node_Ok (S1, K, M);

    procedure Replace_At
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node;
       M : Real_Node)
    is
        pragma Unreferenced (S1);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Heads_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
    begin
        Lemma_Head (S0, L);
        Lemma_Node (S0, K, Old);
        Lemma_Node (S0, K, P);
        Lemma_Node (S0, K, X);
        if S0.Ln (L) = 1 then
            Lemma_Unique (S0, K, Old, X);
            Lemma_Unique (S0, K, Old, P);
        end if;
        pragma Assert ((X = Old) = (S0.Ln (L) = 1));
        if M = Old then
            return;
        end if;
        Lemma_Node (S0, K, M);
        if S0.O (K, M) /= No_List then
            Lemma_Node (S0, K, S0.Nx (K, M));
            Lemma_Node (S0, K, S0.Pv (K, M));
            if S0.O (K, M) = L then
                if S0.Nx (K, M) = Old then
                    pragma Assert (S0.Ps (K, M) = S0.Ps (K, P));
                    Lemma_Unique (S0, K, P, M);
                end if;
                if S0.Pv (K, M) = Old then
                    pragma Assert (S0.Ps (K, M) = S0.Ps (K, X));
                    Lemma_Unique (S0, K, X, M);
                end if;
            elsif M /= Fresh then
                pragma Assert (S0.O (K, S0.Nx (K, M)) /= L
                               and then S0.O (K, S0.Pv (K, M)) /= L);
            end if;
        end if;
    end Replace_At;

    procedure Distinct_Replace
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node)
    with
        Ghost,
        Global => null,
        Pre  => Distinct_Ok (S0) and then Is_Replace (S0, S1, K, L, Old, Fresh, P, X),
        Post => Distinct_Ok (S1);

    procedure Distinct_Replace
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node) is
        pragma Unreferenced (L, Fresh, P, X);
    begin
        pragma Assert (Alone_At (S0, K, Old));
        for J in Kind loop
            for M in Real_Node loop
                pragma Assert (Alone_At (S0, J, M));
                pragma Assert (Alone_At (S1, J, M));
                pragma Loop_Invariant
                  (for all M2 in Real_Node'First .. M => Alone_At (S1, J, M2));
            end loop;
            pragma Loop_Invariant
              (for all J2 in Kind'First .. J =>
                 (for all M in Real_Node => Alone_At (S1, J2, M)));
        end loop;
    end Distinct_Replace;

    procedure Theorem_Replace
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node)
    with
        Ghost,
        Global => null,
        Pre  => Valid_In (S0) and then Is_Replace (S0, S1, K, L, Old, Fresh, P, X),
        Post => Valid_In (S1);

    procedure Theorem_Replace
      (S0, S1 : Snapshot; K : Kind; L : Real_List; Old, Fresh : Real_Node; P, X : Node)
    is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Node_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Count_In);
        S_Mid : Snapshot := S0;
    begin
        for J in Kind loop
            for M in Real_Node loop
                if J = K then
                    Replace_At (S0, S1, K, L, Old, Fresh, P, X, M);
                else
                    Other_At (S0, S1, K, J, L, M);
                end if;
                pragma Loop_Invariant
                  (for all M2 in Real_Node'First .. M => Node_Ok (S1, J, M2));
            end loop;
            pragma Loop_Invariant
              (for all J2 in Kind'First .. J =>
                 (for all M in Real_Node => Node_Ok (S1, J2, M)));
        end loop;
        Lemma_Fold_Nodes (S1);
        Lemma_Node (S0, K, Old);
        for L2 in Real_List loop
            Lemma_Head (S0, L2);
            pragma Assert (if S0.Hd (L2) /= None and then Kind_Of (L2) = K
                           then S0.Hd (L2) /= Fresh);
            pragma Assert (Head_Ok (S1, L2));
            pragma Loop_Invariant (for all L3 in Real_List'First .. L2 => Head_Ok (S1, L3));
        end loop;
        Lemma_Fold_Heads (S1);
        Distinct_Replace (S0, S1, K, L, Old, Fresh, P, X);
        -- Counted: Fresh joins, then Old leaves.
        S_Mid.O (K, Fresh) := L;
        S_Mid.Ln (L) := S0.Ln (L) + 1;
        Prove_Counted (S0, S_Mid, K, L, Fresh, Joined => True);
        Prove_Counted (S_Mid, S1, K, L, Old, Joined => False);
    end Theorem_Replace;

    ---------------------------------------------------------------------------
    -- The operations
    ---------------------------------------------------------------------------
    procedure Insert_Tail (K : Kind; L : Real_List; N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        H : constant Node := Head (L);
        T : Node := None;
        S0 : constant Snapshot := Now with Ghost;
    begin
        Lemma_Head (S0, L);
        Lemma_Count_Room (Owner, K, L, N, Real_Node'Last);
        pragma Assert (S0.Ln (L) = Count_In (S0.O, K, L, Real_Node'Last));
        if H /= None then
            Lemma_Node (S0, K, H);
            T := Prev (K, H);
        end if;
        if H = None then
            Next (K, N) := N;
            Prev (K, N) := N;
            Head (L) := N;
        else
            Next (K, T) := N;
            Prev (K, N) := T;
            Next (K, N) := H;
            Prev (K, H) := N;
        end if;
        Owner (K, N) := L;
        Pos (K, N) := S0.Ln (L);
        Len (L) := S0.Ln (L) + 1;
        pragma Assert (Is_Insert (S0, Now, K, L, N, H, T));
        Theorem_Insert (S0, Now, K, L, N, H, T);
    end Insert_Tail;

    procedure Remove (K : Kind; L : Real_List; N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        P : constant Node := Prev (K, N);
        X : constant Node := Next (K, N);
        S0 : constant Snapshot := Now with Ghost;
    begin
        Lemma_Node (S0, K, N);
        Lemma_Head (S0, L);
        if X = N then
            Head (L) := None;
        else
            Next (K, P) := X;
            Prev (K, X) := P;
            if Head (L) = N then
                Head (L) := X;
            end if;
        end if;
        Next (K, N) := None;
        Prev (K, N) := None;
        Owner (K, N) := No_List;
        Pos := [for J in Kind =>
                  [for M in Real_Node =>
                     (if J = K and then M = N then 0
                      elsif J = K and then S0.O (J, M) = L and then S0.Ps (J, M) > S0.Ps (K, N)
                      then S0.Ps (J, M) - 1
                      else S0.Ps (J, M))]];
        Len (L) := S0.Ln (L) - 1;
        pragma Assert (Is_Remove (S0, Now, K, L, N, P, X));
        Theorem_Remove (S0, Now, K, L, N, P, X);
    end Remove;

    procedure Replace (K : Kind; L : Real_List; Old, Fresh : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        P : constant Node := Prev (K, Old);
        X : constant Node := Next (K, Old);
        S0 : constant Snapshot := Now with Ghost;
    begin
        Lemma_Node (S0, K, Old);
        if X = Old then
            Next (K, Fresh) := Fresh;
            Prev (K, Fresh) := Fresh;
        else
            Next (K, Fresh) := X;
            Prev (K, Fresh) := P;
            Next (K, P) := Fresh;
            Prev (K, X) := Fresh;
        end if;
        if Head (L) = Old then
            Head (L) := Fresh;
        end if;
        Owner (K, Fresh) := L;
        Pos (K, Fresh) := S0.Ps (K, Old);
        Owner (K, Old) := No_List;
        Next (K, Old) := None;
        Prev (K, Old) := None;
        Pos (K, Old) := 0;
        Len (L) := S0.Ln (L);
        pragma Assert (Is_Replace (S0, Now, K, L, Old, Fresh, P, X));
        Theorem_Replace (S0, Now, K, L, Old, Fresh, P, X);
    end Replace;

    procedure Lemma_Linked (K : Kind; N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
    begin
        Lemma_Node (Now, K, N);
    end Lemma_Linked;

    procedure Lemma_Headed (L : Real_List) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
    begin
        Lemma_Head (Now, L);
    end Lemma_Headed;

    procedure Lemma_Heads is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        S : constant Snapshot := Now;
    begin
        for L in Real_List loop
            Lemma_Head (S, L);
            pragma Loop_Invariant
              (for all L2 in Real_List'First .. L =>
                 (if Head (L2) /= None then
                     Owner (Kind_Of (L2), Head (L2)) = L2
                     and then Pos (Kind_Of (L2), Head (L2)) = 0));
        end loop;
        for K in Kind loop
            for N in Real_Node loop
                if Owner (K, N) /= No_List and then Pos (K, N) = 0 then
                    Lemma_Node (S, K, N);
                    Lemma_Head (S, Owner (K, N));
                    Lemma_Unique (S, K, N, Head (Owner (K, N)));
                end if;
                pragma Loop_Invariant
                  (for all N2 in Real_Node'First .. N =>
                     (if Owner (K, N2) /= No_List and then Pos (K, N2) = 0
                      then Head (Owner (K, N2)) = N2));
            end loop;
            pragma Loop_Invariant
              (for all K2 in Kind'First .. K =>
                 (for all N in Real_Node =>
                    (if Owner (K2, N) /= No_List and then Pos (K2, N) = 0
                     then Head (Owner (K2, N)) = N)));
        end loop;
    end Lemma_Heads;

    procedure Lemma_Empty (L : Real_List) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        S : constant Snapshot := Now;
    begin
        Lemma_Head (S, L);
        for N in Real_Node loop
            Lemma_Node (S, Kind_Of (L), N);
            pragma Loop_Invariant
              (for all M in Real_Node'First .. N => Owner (Kind_Of (L), M) /= L);
        end loop;
    end Lemma_Empty;

    procedure Lemma_Alone (K : Kind; N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Distinct_Ok);
        S : constant Snapshot := Now;
    begin
        Lemma_Node (S, K, N);
        Lemma_Head (S, Owner (K, N));
        if S.Ln (Owner (K, N)) = 1 then
            Lemma_Unique (S, K, N, S.Hd (Owner (K, N)));
        end if;
        if Next (K, N) /= N then
            Lemma_Node (S, K, Next (K, N));
        end if;
    end Lemma_Alone;

    procedure Lemma_Distinct (K : Kind; M, N : Real_Node) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Nodes_Ok);
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Heads_Ok);
    begin
        if Pos (K, M) = Pos (K, N) then
            Lemma_Unique (Now, K, N, M);
        end if;
    end Lemma_Distinct;

    procedure Lemma_Positions (K : Kind; L : Real_List) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Heads_Ok);
        S : constant Snapshot := Now;
    begin
        for N in Real_Node loop
            Lemma_Node (S, K, N);
            pragma Loop_Invariant
              (for all N2 in Real_Node'First .. N => (if Owner (K, N2) = L then Pos (K, N2) < Len (L)));
        end loop;
        for M in Real_Node loop
            pragma Assert (Alone_At (S, K, M));
            pragma Loop_Invariant
              (for all M2 in Real_Node'First .. M =>
                 (for all N in Real_Node =>
                    (if Owner (K, M2) = L and then Owner (K, N) = L and then M2 /= N
                     then Pos (K, M2) /= Pos (K, N))));
        end loop;
    end Lemma_Positions;

    procedure Lemma_Len_Bound (L : Real_List) is
        pragma Annotate (GNATprove, Hide_Info, "Expression_Function_Body", Shape_Ok);
    begin
        pragma Assert (Counted (Now));
        pragma Assert (Len (L) = Count_In (Owner, Kind_Of (L), L, Real_Node'Last));
    end Lemma_Len_Bound;

end Endpoint_Lists;
