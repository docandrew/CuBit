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
with CuBit.Console_Route;
with CuBit.Handles.IPC;
with Startup;

procedure ACPI_Server_Main is
    --  Handles a request may carry (a lent memory object, a waker).
    Handles_Per_Request : constant := 2;
    Stopped : Boolean;
begin
    --  The console's text and the log's echo go to logstore (there is no
    --  kernel console for programs).
    CuBit.Console_Route.Route_To (Startup.Logstore);
    CuBit.Handles.IPC.Accept_Handles (Handles_Per_Request);
    ACPI_Server_Native.Run (Stopped);
    Ada.Command_Line.Set_Exit_Status (if Stopped then Ada.Command_Line.Success else Ada.Command_Line.Failure);
end ACPI_Server_Main;
