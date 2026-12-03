-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's log, native: lines to logstore (its manifest's "logstore"),
-- never blocking the service (a record that cannot be queued is shed and
-- counted by the publisher).
-------------------------------------------------------------------------------
pragma Ada_2022;

package ACPI_Server_Log is

    procedure Info (Text : String);

    procedure Warning (Text : String);

end ACPI_Server_Log;
