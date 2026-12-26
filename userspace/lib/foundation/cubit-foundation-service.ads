------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for System and User services (*.svc)
--  (FOUND-001.2).
--
--  @description
--  Eliminates hand-rolled service main loops. Every service instantiated from
--  CuBit.Foundation.Service automatically receives:
--    * Logstore console routing (ABI-002);
--    * Accept_Handles configuration and automatic post-request cleanup of
--      any unaccepted carried handles (zero leaks on error/refusal paths);
--    * Mandatory Quiesce callback (or CuBit.Foundation.Stateless_Exit)
--      registered on Control_Events.Stop and executed exactly once on exit;
--    * Process_Events.Serve_Defaults (or Deliver_Control_Events) every turn;
--    * Optional On_Registered hook and live-swap handoff (Handle_Handoff);
--    * Bounded Wait_For_Activity_Until sleeps with Unavailable fallback and
--      optional worker-thread Wake_Main support;
--    * Optional NAPI-style hybrid interrupt-when-idle / poll-when-busy loop
--      (Poll_While_Busy_Window_Us, typically 50 us for data-plane services):
--      suppresses cross-CPU notification IPIs and kernel wait/receive syscalls
--      during packet/channel bursts, then arms shared-memory doorbells in
--      Before_Sleep (Full_Barrier + recheck) before sleeping at 0% CPU.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Control_Events;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;

generic
   Service_Role              : Role_ID := No_Role;
   Max_Carried_Handles       : Natural := 4;
   Route_Console_To_Logstore : Boolean := True;
   Enable_Main_Wake          : Boolean := False;
   Deliver_Control_Events    : Boolean := False;
   with procedure Init (OK : out Boolean) is CuBit.Foundation.Lifecycle.Default_Init;
   with procedure On_Registered is Stateless_Exit;
   with procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean);
   with procedure Tick
     (Now  : Milliseconds;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Tick;
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with function Next_Deadline (Now : Milliseconds) return Milliseconds
     is CuBit.Foundation.Lifecycle.Forever_Deadline;
   with procedure Quiesce;
   with function Handle_Handoff
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean) return Boolean is CuBit.Foundation.Lifecycle.No_Handoff;
   Use_Before_Request_Tick    : Boolean := False;
   --  NAPI-style poll-when-busy window (typically 50 us for data-plane
   --  services, 0 to sleep immediately when idle).
   Poll_While_Busy_Window_Us  : CuBit.Foundation.Runtime.Microseconds := 0;
   Direct_Receive_On_Sleep    : Boolean := False;
   with function Deferred_Work_Pending return Boolean
     is CuBit.Foundation.Lifecycle.Always_False;
   with procedure Service_Deferred_Work (Done : in out Boolean)
     is CuBit.Foundation.Lifecycle.No_Deferred_Work;
   with function Poll_While_Busy_Active return Boolean
     is CuBit.Foundation.Lifecycle.Always_False;
   with procedure Poll_While_Busy
     (Found_Work  : out Boolean;
      From        : out CuBit.Messages.Process_ID;
      Request     : out CuBit.Messages.Message;
      Got_Request : out Boolean;
      Done        : in out Boolean) is CuBit.Foundation.Lifecycle.No_Poll_While_Busy;
   with procedure Before_Sleep
     (Skip_Sleep  : out Boolean;
      From        : out CuBit.Messages.Process_ID;
      Request     : out CuBit.Messages.Message;
      Got_Request : out Boolean;
      Done        : in out Boolean) is CuBit.Foundation.Lifecycle.No_Before_Sleep;
package CuBit.Foundation.Service is

   procedure Run
     (Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification);

   --  Wake the main service loop from a background/pump thread.
   procedure Wake_Main renames CuBit.Foundation.Runtime.Wake_Main;

end CuBit.Foundation.Service;
