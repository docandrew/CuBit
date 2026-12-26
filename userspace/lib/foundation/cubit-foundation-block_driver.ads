------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for Block.Device.V1 drivers (nvme, ata, ramdisk,
--  ufs), unifying persistent zero-copy CuBit.Block_Ring_Channel rings,
--  Dekker sleep-arming, inline synchronous and multi-slot async completions,
--  per-ring write authority, OP_IDENTIFY_DEVICE, two-phase devmgr configure
--  handshake, and live hot-swap handoff Quiesce (SPEC §2.3).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Block_Requests;
with CuBit.Block_Work;
with CuBit.Control_Events;
with CuBit.Device_Identities;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;

generic
   type Slot is (<>);
   Writes : CuBit.Block_Work.Write_Admission;
   Deadline_Microseconds : CuBit.Foundation.Runtime.Microseconds := 1_000_000;
   Service_Role              : Role_ID         := No_Role;
   Max_Carried_Handles       : Natural         := 4;
   Route_Console_To_Logstore : Boolean         := True;
   Deliver_Control_Events    : Boolean         := False;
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
   Poll_Interval_Ms          : Milliseconds    := 1;
   IRQ_Safety_Ms             : Milliseconds    := 100;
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
      IRQ_Count : out Positive;
      State     : out CuBit.Block_Requests.Device_State;
      Identity  : out CuBit.Device_Identities.Identity);
   with procedure Send_Readiness (Ready : Boolean)
     is CuBit.Foundation.Lifecycle.No_Readiness;
   with procedure On_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_IRQ_Work;
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with procedure Post
     (Item : Slot;
      Work : CuBit.Block_Work.Work_Order);
   with function Finished (Item : Slot) return Boolean;
   with procedure Collect
     (Item    : Slot;
      Work    : CuBit.Block_Work.Work_Order;
      Outcome : out CuBit.Block_Work.Work_Outcome);
   with procedure Cancel (Item : Slot);
   with procedure Note
     (Event : CuBit.Block_Work.Driver_Event;
      Count : Unsigned_64);
   with procedure Handle_Other_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean;
      Handled : out Boolean) is CuBit.Foundation.Lifecycle.No_Other_Request;
   with procedure Quiesce;
package CuBit.Foundation.Block_Driver is

   procedure Run
     (Devmgr       : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification);

   procedure Set_State
     (State    : CuBit.Block_Requests.Device_State;
      Identity : CuBit.Device_Identities.Identity)
   with Pre =>
     CuBit.Device_Identities.Well_Formed (Identity.Model)
     and then CuBit.Device_Identities.Well_Formed (Identity.Serial);

   procedure Complete_Transfer
     (Item    : Slot;
      Outcome : CuBit.Block_Work.Work_Outcome);

   procedure Complete_Flush
     (Item   : Slot;
      Passed : Boolean);

   type Control_Handler is access procedure
     (Sender  : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Handled : out Boolean);

   procedure Set_Control_Handler (Handler : Control_Handler);
   procedure Set_Quiesced (Value : Boolean);
   function Is_Quiesced return Boolean;

   function Outstanding return Boolean;
   function Expired_Commands return Unsigned_64;
   function Refused_Writes return Unsigned_64;

end CuBit.Foundation.Block_Driver;
