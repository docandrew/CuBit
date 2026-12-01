-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Undelivered reports (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Undelivered_Reports with SPARK_Mode is

    procedure Note (L : in out Limiter; Now : Milliseconds;
                    Print : out Boolean; Carried : out Loss_Count) is
    begin
        if Opens_Window (L, Now) then
            Carried := (if L.Open then L.Unprinted else 0);
            L := (Open => True, Opened => Now, Printed => 1, Unprinted => 0);
            Print := True;
        else
            Carried := 0;
            Print := L.Printed < Lines_Per_Window;
            if Print then
                L.Printed := L.Printed + 1;
            else
                L.Unprinted := Plus_One (L.Unprinted);
            end if;
        end if;
    end Note;

end Undelivered_Reports;
