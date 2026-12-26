------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Block.Device.V1 callbacks for the identified UFS unit, asynchronous: a
--  request takes a free transfer slot (CuBit.Block_Requests checks it and
--  holds the caller's grant), its reply is saved, and it is answered when
--  the slot completes or times out. New requests are taken only while a slot
--  is free, so the kernel queue holds the rest (no request is dropped).
--
--  Writes need the block write grant (HW-001 step 4): a request arriving
--  without CuBit.Block_Devices.Write_Authority_Tag sees the unit read only
--  (Describe reports FEATURE_READ_ONLY; writes are refused before any
--  command is built). devmgr badges an endpoint with it only for the
--  installer's disk-install authority (CuBit.Disk_Install). With it, the
--  unit offers writes, FUA and a flush (SYNCHRONIZE CACHE).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Block_Requests;
with CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Foundation.Runtime;
with UFS_Identify;
with UFS_Layout;

package UFS_Service is
   --  A command the device has not finished in this long is aborted
   --  (Linux's SCSI default is 30 s).
   Command_Microseconds : constant CuBit.Foundation.Runtime.Microseconds :=
     30_000_000;

   procedure Configure
     (Device   : UFS_Identify.Identity;
      State    : out CuBit.Block_Requests.Device_State;
      Identity : out CuBit.Device_Identities.Identity)
     with Post =>
       CuBit.Device_Identities.Well_Formed (Identity.Model)
       and then CuBit.Device_Identities.Well_Formed (Identity.Serial);

   procedure Post
     (Item : UFS_Layout.Slot;
      Work : CuBit.Block_Work.Work_Order);

   function Finished (Item : UFS_Layout.Slot) return Boolean;

   procedure Collect
     (Item    : UFS_Layout.Slot;
      Work    : CuBit.Block_Work.Work_Order;
      Outcome : out CuBit.Block_Work.Work_Outcome);

   procedure Cancel (Item : UFS_Layout.Slot);

   procedure Note
     (Event : CuBit.Block_Work.Driver_Event;
      Count : Unsigned_64);
end UFS_Service;
