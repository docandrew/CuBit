-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- The Revoke walk model (IPC revision 2, S2b).
-------------------------------------------------------------------------------
package body Revoke_Walk with SPARK_Mode is

    -- Ring and queue operations (O(1) in the kernel's intrusive lists).
    function Append (R : Ring; P : Proc) return Ring is
      (if R.Len = 0 then (Len => 1, A => P, B => R.B) else (Len => 2, A => R.A, B => P))
    with Pre => R.Len < 2;
    function Prepend (R : Ring; P : Proc) return Ring is
      (if R.Len = 0 then (Len => 1, A => P, B => R.B) else (Len => 2, A => P, B => R.A))
    with Pre => R.Len < 2;
    function Drop_Head (R : Ring) return Ring is
      (if R.Len = 2 then (Len => 1, A => R.B, B => R.B) else (Len => 0, A => R.A, B => R.B))
    with Pre => R.Len > 0;
    function Drop_Tail (R : Ring) return Ring is
      (if R.Len = 2 then (Len => 1, A => R.A, B => R.A) else (Len => 0, A => R.A, B => R.B))
    with Pre => R.Len > 0;
    function Remove (R : Ring; P : Proc) return Ring is
      (if R.Len >= 1 and then R.A = P then Drop_Head (R)
       elsif R.Len = 2 and then R.B = P then (Len => 1, A => R.A, B => R.A)
       else R);
    function Concat (X, Y : Ring) return Ring is
      (if Y.Len = 0 then X
       elsif X.Len = 0 then Y
       else (Len => 2, A => X.A, B => Y.A))
    with Pre => X.Len + Y.Len <= 2;

    function Q_Append (Q : Queue; C : Caller) return Queue is
      (if Q.Len = 0 then (Len => 1, A => C, B => Q.B) else (Len => 2, A => Q.A, B => C))
    with Pre => Q.Len < 2;
    function Q_Remove (Q : Queue; C : Caller) return Queue is
      (if Q.Len >= 1 and then Q.A = C then
         (if Q.Len = 2 then (Len => 1, A => Q.B, B => Q.B) else (Len => 0, A => Q.A, B => Q.B))
       elsif Q.Len = 2 and then Q.B = C then (Len => 1, A => Q.A, B => Q.A)
       else Q);

    procedure Join (S : in out State; C : Caller) is
        P : constant Proc := Proc_Of (C);
    begin
        S.St (C) := Queued;
        S.Stamp (C) := S.Gen;
        if S.Q (P).Len = 0 then
            S.Live := Append (S.Live, P);
        end if;
        S.Q (P) := Q_Append (S.Q (P), C);
    end Join;

    -- The head process's representative leaves (met or refused); a process
    -- with no caller left leaves its ring; a served one with more goes to
    -- the live ring's tail.
    procedure Serve_Head (S : in out State; Served : Boolean) is
        From_Stale : constant Boolean := S.Stale.Len > 0;
        P : constant Proc := (if From_Stale then S.Stale.A else S.Live.A);
        C : constant Caller := S.Q (P).A;
    begin
        S.Q (P) := Q_Remove (S.Q (P), C);
        if S.Q (P).Len = 0 or else Served then
            if From_Stale then
                S.Stale := Drop_Head (S.Stale);
            else
                S.Live := Drop_Head (S.Live);
            end if;
            if S.Q (P).Len > 0 then
                S.Live := Append (S.Live, P);
            end if;
        end if;
    end Serve_Head;

    procedure Take (S : in out State; Mode : Breakage) is
        P : constant Proc := (if S.Stale.Len > 0 then S.Stale.A else S.Live.A);
        C : constant Caller := S.Q (P).A;
    begin
        if Is_Stale (S, C) and then Mode /= Take_Without_May_Meet then
            S.St (C) := Revoked_Woken;
            Serve_Head (S, Served => False);
        else
            if Is_Stale (S, C) then
                S.Met_Stale := S.Met_Stale + 1;
            end if;
            S.St (C) := Met;
            Serve_Head (S, Served => True);
        end if;
    end Take;

    procedure Time_Out (S : in out State; C : Caller) is
        P : constant Proc := Proc_Of (C);
    begin
        S.St (C) := Timed_Out;
        S.Q (P) := Q_Remove (S.Q (P), C);
        if S.Q (P).Len = 0 then
            S.Stale := Remove (S.Stale, P);
            S.Live := Remove (S.Live, P);
        end if;
    end Time_Out;

    procedure Revoke (S : in out State; Mode : Breakage) is
    begin
        S.Gen := S.Gen + 1;
        S.Revokes := S.Revokes + 1;
        S.Stopped := False;
        if Mode = No_Splice and then S.Stale.Len > 0 then
            null;   -- trusts the walk under way
        else
            S.Stale := Concat (S.Stale, S.Live);
            S.Live := (Len => 0, A => 1, B => 1);
        end if;
        -- This walk's budget, snapshotted under the lock at its splice.
        S.Budget (Walk_Id (S.Revokes)) :=
          (if Mode = Budget_Callers_Only
           then Natural'Min (Max_Budget,
                             (if In_Ring (S.Stale, 1) then Stale_Count (S, 1) else 0)
                             + (if In_Ring (S.Stale, 2) then Stale_Count (S, 2) else 0))
           else Work (S));
    end Revoke;

    procedure Walk (S : in out State; K : Walk_Id; Mode : Breakage) is
        -- The stale ring's tail: the process just ahead of the live ring.
        P : constant Proc := (if S.Stale.Len = 2 then S.Stale.B else S.Stale.A);
        C : constant Caller := S.Q (P).A;
    begin
        S.Budget (K) := S.Budget (K) - 1;
        if Is_Stale (S, C) then
            S.St (C) := Revoked_Woken;
            S.Q (P) := Q_Remove (S.Q (P), C);
            if S.Q (P).Len = 0 then
                S.Stale := Drop_Tail (S.Stale);
            end if;
        elsif Mode = Stop_At_Fresh then
            S.Stopped := True;
        else
            -- No stale caller in P: from the stale ring's tail to the
            -- live ring's head, the same place in the order.
            S.Stale := Drop_Tail (S.Stale);
            S.Live := Prepend (S.Live, P);
        end if;
    end Walk;

    procedure Lemma_Walk_Over (S : State) is null;
    procedure Lemma_Budgets_Spent (S : State) is null;

end Revoke_Walk;
