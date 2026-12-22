------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Threadless adapter offloading synchronous procmgr.svc calls onto the
--  unified Desktop_Async_Worker:
--  - Lane 0 (Control): lossless 128-entry Child_Ops ring, Exit_Notice,
--    Desktop_App_Describe, Process_Observer process-list reads.
--  - Lane 1 (Interactive): bounded 8-slot OP_LAUNCH queue tracked with
--    CuBit.Async_Requests.Tracker and worker-owned Memory_Loans.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Launching;
with CuBit.Messages;
with CuBit.Process_IDs;
with Desktop_App_Describe;
with Desktop_Async_Worker;

package Desktop_Procmgr_Worker is
   Worker_Wake_Badge : constant Unsigned_64 := Desktop_Async_Worker.Worker_Wake_Badge;
   Launch_Capacity   : constant := 8;

   procedure Start
     (Self_Process : CuBit.Handles.Process;
      Observer     : CuBit.Handles.Endpoint);

   function Ready return Boolean;

   procedure Request_List;
   function List_Busy return Boolean;
   function List_Ready return Boolean;
   procedure Take_List
     (Into  : System.Address;
      Bytes : Unsigned_64;
      Count : out Unsigned_64);

   procedure Request_Describe (Owner : CuBit.Process_IDs.Process_ID);
   function Describe_Busy return Boolean;
   function Describe_Ready return Boolean;
   procedure Take_Describe (Result : out Desktop_App_Describe.Answer);

   procedure Try_Enqueue_Launch
     (Token    : Unsigned_64;
      Name     : String;
      Request  : CuBit.Messages.Message;
      Enqueued : out Boolean;
      Arg      : String := "");

   procedure Request_Launch
     (Token   : Unsigned_64;
      Name    : String;
      Request : CuBit.Messages.Message;
      Started : out Boolean;
      Arg     : String := "");

   procedure Abandon_Launch
     (Token : Unsigned_64;
      Found : out Boolean);
   procedure Detach_Launch (Token : Unsigned_64);

   function Launch_Queue_Full return Boolean;
   function Launch_Active_Count return Natural;
   function Launch_Busy return Boolean;
   function Launch_Ready return Boolean;
   procedure Take_Launch
     (Token     : out Unsigned_64;
      Delivered : out Boolean;
      Reply     : out CuBit.Messages.Message;
      Started   : out CuBit.Launching.Child);

   --  Non-blocking child-handle lifecycle operations (Lane 0 on
   --  Desktop_Async_Worker so Stop / Force Quit / Release never stalls
   --  desktop.svc or waits behind OP_LAUNCH).
   procedure Request_Stop_Child    (Target : CuBit.Launching.Child);
   procedure Request_End_Child     (Target : CuBit.Launching.Child);
   procedure Request_Release_Child (Target : CuBit.Launching.Child);

   procedure Try_Request_Stop_Child    (Target : CuBit.Launching.Child; Accepted : out Boolean);
   procedure Try_Request_End_Child     (Target : CuBit.Launching.Child; Accepted : out Boolean);
   procedure Try_Request_Release_Child (Target : CuBit.Launching.Child; Accepted : out Boolean);

   procedure Request_Exit_Notice;
   function Exit_Notice_Ready return Boolean;
   procedure Take_Exit_Notice
     (Found : out Boolean;
      Msg   : out CuBit.Messages.Message);

   function Has_Ready return Boolean;
   function Work_Pending return Boolean;

   procedure Stop;
end Desktop_Procmgr_Worker;
