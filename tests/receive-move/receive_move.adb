-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- The receive-right move model (IPC revision 2, S2b).
-------------------------------------------------------------------------------
package body Receive_Move with SPARK_Mode is

    procedure Look (S : in out State; I : Receiver_Id) is
    begin
        if S.Kind /= Vacant then
            S.R (I).Target := S.Entry_Gen;
            S.R (I).Step := Looked;
        else
            S.R (I).Step := Done;   -- no such handle
        end if;
    end Look;

    procedure Block (S : in out State; I : Receiver_Id; Mode : Breakage) is
        Current : constant Boolean :=
          S.Kind /= Vacant and then S.Entry_Gen = S.R (I).Target;
    begin
        if S.R (I).Target = R2_Gen and then S.E2_Ended then
            S.R (I).Step := Done;   -- Endpoint_Ended
        elsif Current then
            S.Marks := S.Marks + 1;
            S.R (I).Marked := True;
            S.R (I).Step := Blocked;
        elsif Mode = Check_Before_Block then
            S.R (I).Step := Blocked;   -- trusts Look's check
        else
            S.R (I).Step := Done;   -- Right_Moved
        end if;
    end Block;

    procedure Wake (S : in out State; I : Receiver_Id) is
    begin
        S.R (I).Step := Returned;
    end Wake;

    procedure Unmark (S : in out State; I : Receiver_Id; Mode : Breakage) is
    begin
        if S.R (I).Marked then
            if S.Kind /= Vacant
              and then S.Marks > 0
              and then (S.Entry_Gen = S.R (I).Target or else Mode = Unmark_Any_Generation)
            then
                S.Marks := S.Marks - 1;
            end if;
            S.R (I).Marked := False;
        end if;
        S.R (I).Step := Done;
    end Unmark;

    procedure Stage (S : in out State) is
    begin
        if S.Kind /= Right_R2 then
            S.Mover := Refused_Gone;
        elsif S.Marks > 0 then
            S.Mover := Refused_Busy;
        else
            S.Mover := Staged;
        end if;
    end Stage;

    procedure Meet (S : in out State; Mode : Breakage) is
    begin
        if S.Kind /= Right_R2 then
            S.Mover := Refused_Gone;
        elsif S.Marks > 0 and then Mode not in Move_Ignores_Mark | Meet_Trusts_Stage then
            S.Mover := Refused_Busy;
        else
            S.Kind := Vacant;
            S.Marks := 0;
            S.Mover := Moved;
        end if;
    end Meet;

    procedure Close_Drop (S : in out State) is
    begin
        S.Kind := Vacant;
        S.Marks := 0;
        S.Closer := Dropped;
    end Close_Drop;

    procedure Close_End (S : in out State) is
    begin
        S.E2_Ended := True;
        for I in Receiver_Id loop
            if S.R (I).Step = Blocked and then S.R (I).Target = R2_Gen then
                S.R (I).Step := Returned;   -- the drain: Endpoint_Ended
            end if;
            pragma Loop_Invariant
              (for all J in Receiver_Id =>
                 (if J <= I then not (S.R (J).Step = Blocked and then S.R (J).Target = R2_Gen)));
            pragma Loop_Invariant
              (for all J in Receiver_Id =>
                 S.R (J).Marked = S.R'Loop_Entry (J).Marked
                 and then S.R (J).Target = S.R'Loop_Entry (J).Target
                 and then (if S.R (J).Step /= S.R'Loop_Entry (J).Step then
                             S.R'Loop_Entry (J).Step = Blocked and then S.R (J).Step = Returned
                             and then S.R (J).Target = R2_Gen));
        end loop;
        S.Closer := Ended;
    end Close_End;

    procedure Reuse (S : in out State) is
    begin
        S.Kind := Right_R4;
        S.Entry_Gen := R4_Gen;
        S.Marks := 0;
    end Reuse;

end Receive_Move;
