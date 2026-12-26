------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for hardware audio drivers (hda) unifying
--  Runtime.Reserve_Realtime (5000 us / 250 us default), IRQ-driven period
--  wakeups + bounded 5 ms polling fallback when no IRQ is bound, control
--  message dispatch, and unified Quiesce (SPEC §2.7).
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
   Deliver_Control_Events    : Boolean         := False;
   Reserve_Realtime          : Boolean         := True;
   Realtime_Required         : Boolean         := False;
   Period_Us                 : CuBit.Foundation.Runtime.Microseconds := 5_000;
   Budget_Us                 : CuBit.Foundation.Runtime.Microseconds := 250;
   Fallback_Period           : Milliseconds    := 5;
   Hot_Swap_Stop_Label       : Operation_Label := No_Operation;
   Hot_Swap_Stop_Badge       : Authority_Badge := No_Badge;
   Reply_OK_Label            : Operation_Label := 16#F000#;
   Readiness                 : CuBit.Foundation.Lifecycle.Readiness_Mode
     := CuBit.Foundation.Lifecycle.Immediate_Zero_Word;
   Missing_Policy            : CuBit.Foundation.Lifecycle.Missing_Device_Policy
     := CuBit.Foundation.Lifecycle.Exit_On_Missing;
   with procedure Probe_And_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive);
   with procedure Send_Readiness (Ready : Boolean)
     is CuBit.Foundation.Lifecycle.No_Readiness;
   with function Stream_Active return Boolean
     is CuBit.Foundation.Lifecycle.Always_False;
   with procedure On_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_IRQ_Work;
   with procedure On_Polled_Period
     (Now  : Milliseconds;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Tick;
   with procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean);
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with function Next_Deadline (Now : Milliseconds) return Milliseconds
     is CuBit.Foundation.Lifecycle.Forever_Deadline;
   with procedure Quiesce;
package CuBit.Foundation.Audio_Driver is

   procedure Run
     (Devmgr             : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration       : CuBit.Handles.Notification := CuBit.Handles.No_Notification;
      Realtime_Authority : CuBit.Handles.Scheduling   := CuBit.Handles.No_Scheduling);

end CuBit.Foundation.Audio_Driver;
