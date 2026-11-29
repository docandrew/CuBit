-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- The close-window model (IPC revision 2, S2b).
-------------------------------------------------------------------------------
package body Close_Window with SPARK_Mode is

    procedure Close (S : in out State; Mode : Breakage) is
    begin
        if Mode = Drop_Then_End and then S.Closer = Not_Yet then
            S.In_Table := False;   -- the drop; the end comes in a later hold
            S.Closer := Dropped;
        elsif Mode = Drop_Then_End then
            S.Live := False;
            S.Closer := Done;
        else
            -- One hold of the object's lock: drop, then end.
            S.In_Table := False;
            S.Live := False;
            S.Closer := Done;
        end if;
    end Close;

    procedure Reap (S : in out State) is
    begin
        -- The teardown ends what the table still holds, then releases it.
        if S.In_Table then
            S.Live := False;
        end if;
        S.In_Table := False;
        S.Reaped := True;
    end Reap;

end Close_Window;
