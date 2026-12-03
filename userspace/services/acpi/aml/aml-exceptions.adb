-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- ACPICA exception codes.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body AML.Exceptions with SPARK_Mode is

    function From_Code (Value : Word) return Exception_Kind is
    begin
        for E in Exception_Kind loop
            pragma Loop_Invariant (for all F in Exception_Kind'First .. E => (if F /= E then Codes (F) /= Value));

            if Codes (E) = Value then
                return E;
            end if;
        end loop;

        return Error;
    end From_Code;

end AML.Exceptions;
