------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for headless/background apps & login helpers
--  (*.app), complementing CuBit.UI.App for GUI apps (FOUND-001.3).
--
--  @description
--  Owns logstore console routing, mandatory Stop/Quiesce handling,
--  Process_Events.Serve_Defaults (or Deliver_Control_Events) and optional
--  unconsumed raw-report delivery on every turn, and bounded
--  Wait_For_Activity_Until sleeps (unless Skip_Activity_Wait => True for
--  step-owned microsecond RT audio pacing) so non-GUI apps wake immediately
--  on Stop in both standby and active loops.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Control_Events;
with CuBit.Messages;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;

generic
   Route_Console_To_Logstore : Boolean := True;
   Max_Carried_Handles       : Natural := 0;
   Enable_Main_Wake          : Boolean := False;
   Deliver_Control_Events    : Boolean := False;
   Deliver_Raw_Reports       : Boolean := False;
   Skip_Activity_Wait        : Boolean := False;
   with procedure Init (OK : out Boolean) is CuBit.Foundation.Lifecycle.Default_Init;
   with procedure Step
     (Now  : Milliseconds;
      Done : in out Boolean);
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with procedure On_Raw_Report
     (Report : CuBit.Messages.Message;
      Done   : in out Boolean) is CuBit.Foundation.Lifecycle.No_Raw_Report;
   with function Next_Deadline (Now : Milliseconds) return Milliseconds
     is CuBit.Foundation.Lifecycle.Forever_Deadline;
   with procedure Quiesce;
package CuBit.Foundation.App is

   procedure Run;

   --  Wake the app loop from a background worker thread.
   procedure Wake_Main renames CuBit.Foundation.Runtime.Wake_Main;

end CuBit.Foundation.App;
