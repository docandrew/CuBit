pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Block_Requests;
with CuBit.Block_Work;
with CuBit.Device_Identities;

--  Block.Device.V1 server for an exclusively owned, bounded RAM image.
--  The bootstrap driver owns storage lifetime; callers only receive grants.
package Ram_Device is
   Block_Size              : constant := 512;
   Maximum_Transfer_Blocks : constant := 1024;

   type Slot is range 0 .. 0;

   procedure Initialize
     (Base : System.Address; Bytes : Unsigned_64; Success : out Boolean);

   function State return CuBit.Block_Requests.Device_State;
   function Identity return CuBit.Device_Identities.Identity;

   procedure Post
     (Item : Slot;
      Work : CuBit.Block_Work.Work_Order);

   function Finished (Item : Slot) return Boolean;

   procedure Collect
     (Item    : Slot;
      Work    : CuBit.Block_Work.Work_Order;
      Outcome : out CuBit.Block_Work.Work_Outcome);

   procedure Cancel (Item : Slot);

   procedure Note
     (Event : CuBit.Block_Work.Driver_Event;
      Count : Unsigned_64);

   procedure Quiesce;
end Ram_Device;
