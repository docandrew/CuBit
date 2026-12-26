------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Zero-loop Block.Device.V1 endpoint dispatcher for composite multi-unit
--  drivers (such as xhci's USB_Disk_Service embedded in CuBit.Foundation.Driver).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Block_Requests;
with CuBit.Block_Ring_Layout;
with CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Messages;
with CuBit.Foundation.Runtime;

generic
   type Slot is (<>);
   Writes : CuBit.Block_Work.Write_Admission;
   Deadline_Microseconds : CuBit.Foundation.Runtime.Microseconds;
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
   Enable_Ring         : Boolean := True;
   Max_Ring_Data_Pages : Unsigned_64 := CuBit.Block_Ring_Layout.Max_Data_Pages;
   with procedure Select_Ring_Unit (Badge : Unsigned_64) is null;
package CuBit.Foundation.Block_Endpoint is

   procedure Start
     (State    : CuBit.Block_Requests.Device_State;
      Identity : CuBit.Device_Identities.Identity)
   with Pre =>
     CuBit.Device_Identities.Well_Formed (Identity.Model)
     and then CuBit.Device_Identities.Well_Formed (Identity.Serial);

   procedure Collect_Finished (Progressed : out Boolean);

   procedure Poll_Rings (Progressed : out Boolean);

   function Any_Ring_Work_Pending return Boolean;

   procedure Arm_Rings (Work_Pending : out Boolean);

   procedure Disarm_Rings;

   procedure Close_Rings_For_Badge (Authority_Badge : Unsigned_64);

   procedure Close_All_Rings;

   function Slot_Free return Boolean;

   function Outstanding return Boolean;

   procedure Serve
     (Sender  : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message)
   with Pre => Slot_Free;

   procedure Serve_As
     (Sender          : CuBit.Messages.Process_ID;
      Request         : CuBit.Messages.Message;
      State           : CuBit.Block_Requests.Device_State;
      Identity        : CuBit.Device_Identities.Identity;
      Authority       : CuBit.Block_Requests.Write_Authority;
      Authority_Badge : Unsigned_64 := 0)
   with Pre =>
     Slot_Free
     and then CuBit.Device_Identities.Well_Formed (Identity.Model)
     and then CuBit.Device_Identities.Well_Formed (Identity.Serial);

   function Expired_Commands return Unsigned_64;
   function Refused_Writes return Unsigned_64;

end CuBit.Foundation.Block_Endpoint;
