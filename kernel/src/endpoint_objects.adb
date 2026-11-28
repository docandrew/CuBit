-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Endpoint objects (IPC revision 2, S2b).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Endpoint_Objects with SPARK_Mode is

    procedure Revoke (E : in out Endpoint; Cap_Gen : Generation;
                      Result : out Revoke_Result; New_Gen : out Generation) is
    begin
        New_Gen := E.Gen;
        if Ended (E) then
            Result := Is_Ended;
        elsif Cap_Gen /= E.Gen then
            Result := Stale;
        elsif E.Gen = Generation_Limit then
            Result := Limit_Reached;
        else
            E.Gen := E.Gen + 1;
            New_Gen := E.Gen;
            Result := Done;
        end if;
    end Revoke;

    procedure Join (E : in out Endpoint; Caller_Gen : Generation; Admitted : out Boolean) is
    begin
        Admitted := May_Meet (E, Caller_Gen);
        if Admitted then
            E.Waiters := E.Waiters + 1;
        end if;
    end Join;

    procedure Leave (E : in out Endpoint) is
    begin
        E.Waiters := E.Waiters - 1;
    end Leave;

    procedure Close_Receive (E : in out Endpoint) is
    begin
        E.Receive_Live := False;
    end Close_Receive;

end Endpoint_Objects;
