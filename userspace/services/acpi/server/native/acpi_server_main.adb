-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's program: the service (ACPI_Server_Native) until a Stop. Exit
-- 0 only after a Stop was served (procmgr reads it as quiesced); else 1.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Command_Line;
with ACPI_Server_Native;

procedure ACPI_Server_Main is
    Stopped : Boolean;
begin
    ACPI_Server_Native.Run (Stopped);
    Ada.Command_Line.Set_Exit_Status (if Stopped then Ada.Command_Line.Success else Ada.Command_Line.Failure);
end ACPI_Server_Main;
