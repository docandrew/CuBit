------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for hardware drivers (*.drv) with two-phase
--  devmgr configure handshake, Ready/Not_Present/Custom/Deferred reporting,
--  bound IRQ polling, control-event & raw-report delivery, busy-gated
--  request polling, and badge-verified hot-swap + shutdown Quiesce
--  (FOUND-001.3).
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
   Enable_Main_Wake          : Boolean         := False;
   Deliver_Control_Events    : Boolean         := False;
   Deliver_Raw_Reports       : Boolean         := False;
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
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive);
   with procedure Send_Readiness (Ready : Boolean)
     is CuBit.Foundation.Lifecycle.No_Readiness;
   with procedure On_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_IRQ_Work;
   with function Can_Poll_Request return Boolean
     is CuBit.Foundation.Lifecycle.Always_Poll;
   with procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean) is CuBit.Foundation.Lifecycle.Refuse_Unexpected_Request;
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with procedure On_Raw_Report
     (Report : CuBit.Messages.Message;
      Done   : in out Boolean) is CuBit.Foundation.Lifecycle.No_Raw_Report;
   with procedure Tick
     (Now      : Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean) is CuBit.Foundation.Lifecycle.No_Driver_Tick;
   with function Next_Deadline (Now : Milliseconds) return Milliseconds
     is CuBit.Foundation.Lifecycle.Forever_Deadline;
   with procedure Quiesce;
package CuBit.Foundation.Driver is

   procedure Run
     (Devmgr       : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification);

   --  Wake the driver loop from a background helper thread.
   procedure Wake_Main renames CuBit.Foundation.Runtime.Wake_Main;

end CuBit.Foundation.Driver;
