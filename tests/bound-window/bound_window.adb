-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- The bound-notification window model (IPC revision 2, S2b).
-------------------------------------------------------------------------------
package body Bound_Window with SPARK_Mode is

    procedure Look (S : in out State) is
    begin
        -- The binding's generation is checked: a revoked one delivers
        -- nothing (the bits stay for a current holder).
        if S.Bits and then not S.Revoked then
            S.Bits := False;
            S.Notifications := 1;
            S.R := Got_Notification;
        else
            S.R := Looked_Empty;
        end if;
    end Look;

    procedure Block (S : in out State) is
    begin
        if S.C = Queued then
            S.C := Met;
            S.Calls := 1;
            S.R := Got_Call;
        elsif S.Flag then
            S.Flag := False;
            S.R := Looking;
        else
            S.R := Blocked;
        end if;
    end Block;

    procedure Signal (S : in out State) is
    begin
        S.Bits := True;
        S.W := Bits_Set;
    end Signal;

    procedure Ring (S : in out State) is
    begin
        -- The ring checks the binding's generation too: a revoked binding
        -- rings nobody.
        if S.Revoked then
            null;
        elsif S.R = Blocked then
            S.R := Woken;
        else
            S.Flag := True;
        end if;
        S.W := Rung;
    end Ring;

    procedure Revoke (S : in out State) is
    begin
        S.Revoked := True;
    end Revoke;

    procedure Call (S : in out State) is
    begin
        if S.R = Blocked then
            S.R := Got_Call;
            S.Calls := 1;
            S.C := Met;
        else
            S.C := Queued;
        end if;
    end Call;

    procedure Lemma_Settled (S : State) is null;

end Bound_Window;
