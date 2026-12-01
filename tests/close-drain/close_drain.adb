-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- The close-drain model (IPC revision 2, S2b).
-------------------------------------------------------------------------------
package body Close_Drain with SPARK_Mode is

    procedure Join (S : in out State; I : Waiter_Id; Mode : Breakage) is
    begin
        if S.W (I) = Checked then
            S.W (I) := Queued;   -- Split_Join's second hold: no re-check
        elsif S.Ended then
            S.W (I) := Refused;
        elsif Mode = Split_Join then
            S.W (I) := Checked;
        else
            S.W (I) := Queued;
        end if;
    end Join;

    procedure Leave (S : in out State; I : Waiter_Id; Timed_Out : Boolean) is
    begin
        S.W (I) := (if Timed_Out then Close_Drain.Timed_Out else Exited);
    end Leave;

    procedure Meet (S : in out State) is
    begin
        if S.R2 = At_P2 then
            S.R2 := At_P3;
            S.H := Met;
        else
            S.H := Call_Refused;
        end if;
    end Meet;

    procedure Ender_Step_Once (S : in out State; Mode : Breakage) is
    begin
        case S.Way is
            when Close =>
                if S.Ender = Not_Yet then
                    -- Drop R2 (table lock).
                    if S.R2 = At_P2 then
                        S.R2 := Dropped;
                        S.Ender := Collected;
                    else
                        S.Ender := Done;   -- moved away first: not ours to end
                    end if;
                else
                    -- End (E2's lock): R2 is out of every table.
                    S.Ended := True;
                    S.Ender := Ending;
                end if;
            when Exit_Holder =>
                if S.Ender = Not_Yet and then Mode = Collect_First_No_Recheck then
                    S.Found := S.R2 = At_P2;
                    S.Ender := Collected;
                elsif S.Ender = Not_Yet then
                    -- Cancel the dying process's queued calls (E1's lock).
                    if S.H = Queued_At_E1 then
                        S.H := Cancelled;
                    end if;
                    S.Ender := Cancelled_Calls;
                elsif S.Ender = Cancelled_Calls then
                    -- Collect its receive rights (table lock).
                    S.Found := S.R2 = At_P2;
                    S.Ender := Collected;
                elsif Mode = Collect_First_No_Recheck then
                    if S.Found then
                        S.Ended := True;   -- no re-check
                        if S.R2 = At_P2 then
                            S.R2 := Dropped;
                        end if;
                        S.Ender := Ending;
                    else
                        S.Ender := Done;
                    end if;
                elsif S.Found and then S.R2 = At_P2 then
                    -- End with the re-check (E2's lock, then the table's).
                    S.R2 := Dropped;
                    S.Ended := True;
                    S.Ender := Ending;
                else
                    S.Ender := Done;
                end if;
        end case;
    end Ender_Step_Once;

    procedure Drain (S : in out State; Mode : Breakage) is
        Woke : Boolean := False;
    begin
        for I in Waiter_Id loop
            if not Woke and then S.W (I) = Queued then
                S.W (I) := Woken_Ended;
                Woke := True;
            end if;
            pragma Loop_Invariant
              (if not Woke then (for all J in Waiter_Id => (if J <= I then S.W (J) /= Queued)));
            pragma Loop_Invariant
              (for all J in Waiter_Id =>
                 (if S.W (J) /= S.W'Loop_Entry (J) then
                    S.W'Loop_Entry (J) = Queued and then S.W (J) = Woken_Ended));
        end loop;
        if not Woke or else Mode = Early_Release then
            S.Released := True;
            S.Ender := Done;
        end if;
    end Drain;

    procedure Lemma_Settled (S : State) is null;

end Close_Drain;
