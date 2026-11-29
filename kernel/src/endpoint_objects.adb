-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Endpoint objects (IPC revision 2, S2b).
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Endpoint_Objects with SPARK_Mode is

    procedure Create (E : out Endpoint; Life : Generation) is
    begin
        E := (Life => Life, Gen => Life, Ended => False);
    end Create;

    procedure Revoke (E : in out Endpoint; New_Gen : Generation) is
    begin
        E.Gen := New_Gen;
    end Revoke;

    procedure End_Endpoint (E : in out Endpoint) is
    begin
        E.Ended := True;
    end End_Endpoint;

end Endpoint_Objects;
