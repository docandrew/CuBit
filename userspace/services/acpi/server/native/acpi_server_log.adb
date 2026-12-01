-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's log, native (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with CuBit.Logging;
with CuBit.Log_Records;
with Startup;

package body ACPI_Server_Log is

    Logger : CuBit.Logging.Publisher := CuBit.Logging.Bound_To (Startup.Logstore);

    procedure Write (Text : String; Level : CuBit.Log_Records.Severity) is
        Value     : constant CuBit.Log_Records.Decoded := CuBit.Log_Records.Make (Text, Level);
        Submitted : Boolean;
    begin
        if Value.Success then
            pragma Warnings (Off, "variable ""Submitted"" is assigned but never read");
            CuBit.Logging.Emit (Logger, Value.Value, Submitted);
            pragma Warnings (On, "variable ""Submitted"" is assigned but never read");
        end if;
    end Write;

    procedure Info (Text : String) is
    begin
        Write (Text, CuBit.Log_Records.Information);
    end Info;

    procedure Warning (Text : String) is
    begin
        Write (Text, CuBit.Log_Records.Warning);
    end Warning;

end ACPI_Server_Log;
