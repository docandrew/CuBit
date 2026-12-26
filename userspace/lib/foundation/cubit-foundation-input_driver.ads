------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for input drivers (ps2, virtio-input, hid-i2c)
--  unifying Input_Urgency.Reserve, 2-line IRQ attach with explicit badge,
--  Deliver_Control_Events, flexible Readiness_Mode, Before_Sleep
--  (Sleep_Allowed), bounded Sleep_Fallback_Ms / Clock_Backoff, and unified
--  Quiesce (SPEC §2.6).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Control_Events;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;

generic
   Service_Role              : Role_ID         := No_Role;
   Max_Carried_Handles       : Natural         := 4;
   Route_Console_To_Logstore : Boolean         := True;
   Deliver_Control_Events    : Boolean         := True;
   Reserve_Urgency           : Boolean         := True;
   Urgency_Required          : Boolean         := False;
   Serve_Requests            : Boolean         := True;
   Needs_Tick_Clock          : Boolean         := True;
   Needs_Deadline_Clock      : Boolean         := True;
   Sleep_After_Work          : Boolean         := False;
   Sleep_Fallback_Ms         : Milliseconds    := 10;
   Hot_Swap_Stop_Label       : Operation_Label := No_Operation;
   Hot_Swap_Stop_Badge       : Authority_Badge := No_Badge;
   Reply_OK_Label            : Operation_Label := 16#F000#;
   Readiness                 : CuBit.Foundation.Lifecycle.Readiness_Mode
     := CuBit.Foundation.Lifecycle.Immediate_Zero_Word;
   Missing_Policy            : CuBit.Foundation.Lifecycle.Missing_Device_Policy
     := CuBit.Foundation.Lifecycle.Exit_On_Missing;
   Configure_Mode            : CuBit.Foundation.Lifecycle.Configure_Policy
     := CuBit.Foundation.Lifecycle.No_Configure_Handshake;
   Configure_Timeout_Ms      : Milliseconds
     := CuBit.Foundation.Runtime.Wait_Forever_Ms;
   with procedure Configure_And_Bind
     (Has_Config            : Boolean;
      From                  : CuBit.Messages.Process_ID;
      Request               : CuBit.Messages.Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean) is CuBit.Foundation.Lifecycle.No_Configure;
   with procedure Probe_And_Init
     (Present     : out Boolean;
      IRQ_1       : out CuBit.Handles.Interrupt;
      IRQ_1_Count : out Positive;
      IRQ_2       : out CuBit.Handles.Interrupt;
      IRQ_2_Badge : out CuBit.Foundation.Runtime.IRQ_Badge);
   with procedure Send_Readiness (Ready : Boolean)
     is CuBit.Foundation.Lifecycle.No_Readiness;
   with procedure On_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_IRQ_Work;
   with procedure Poll_Input
     (Did_Work : out Boolean;
      Done     : in out Boolean);
   with procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean) is CuBit.Foundation.Lifecycle.Refuse_Unexpected_Request;
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with procedure Tick
     (Now      : Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean) is CuBit.Foundation.Lifecycle.No_Driver_Tick;
   with procedure Before_Sleep
     (Sleep_Allowed : out Boolean) is CuBit.Foundation.Lifecycle.Allow_Sleep;
   with function Use_Clock_Backoff return Boolean
     is CuBit.Foundation.Lifecycle.Always_False;
   with function Next_Deadline (Now : Milliseconds) return Milliseconds
     is CuBit.Foundation.Lifecycle.Forever_Deadline;
   with procedure Quiesce;
package CuBit.Foundation.Input_Driver is

   procedure Run
     (Devmgr            : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration      : CuBit.Handles.Notification := CuBit.Handles.No_Notification;
      Urgency_Authority : CuBit.Handles.Scheduling   := CuBit.Handles.No_Scheduling);

end CuBit.Foundation.Input_Driver;
