-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's log, native (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with CuBit.Log;

--  CuBit.Log: each record to logstore, and echoed as console text (which a
--  test build's logstore mirrors to the serial console the headless tests
--  read), once main has routed the console (CuBit.Console_Route).
package body ACPI_Server_Log is

    procedure Info (Text : String) is
    begin
        CuBit.Log.Info (Text);
    end Info;

    procedure Warning (Text : String) is
    begin
        CuBit.Log.Warning (Text);
    end Warning;

end ACPI_Server_Log;
