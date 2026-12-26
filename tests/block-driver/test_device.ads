--  A fake four-slot block device behind CuBit.Foundation.Block_Endpoint and
--  CuBit.Foundation.Block_Driver. The test decides when each slot's command
--  finishes and how it turns out.
with Interfaces; use Interfaces;
with CuBit.Block_Requests;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Device_Identities;
with CuBit.Handles;
with CuBit.Foundation.Block_Driver;
with CuBit.Foundation.Block_Endpoint;
with CuBit.Foundation.Lifecycle;
package Test_Device is
   Block_Bytes : constant := 512;
   Disk_Blocks : constant := 64;
   Deadline : constant := 5_000;

   subtype Slot is Natural range 0 .. 3;

   type Bytes_View is array (Positive range <>) of Unsigned_8;
   Disk : Bytes_View (1 .. Block_Bytes * Disk_Blocks) := [others => 0];

   --  Per slot: what was posted, whether it is done, and how it went.
   Posted : array (Slot) of Boolean := [others => False];
   Work_Of : array (Slot) of Work_Order;
   Done : array (Slot) of Boolean := [others => False];
   Fail : array (Slot) of Boolean := [others => False];
   Short : array (Slot) of Boolean := [others => False];
   Cancelled : array (Slot) of Boolean := [others => False];
   Posts, Collects : Natural := 0;
   --  Commands finish inside Post (a synchronous device).
   Instant : Boolean := False;

   Notes : array (Driver_Event) of Natural := [others => 0];
   Last_Count : array (Driver_Event) of Unsigned_64 := [others => 0];

   procedure Post (Item : Slot; Work : Work_Order);
   function Finished (Item : Slot) return Boolean;
   procedure Collect (Item : Slot; Work : Work_Order; Outcome : out Work_Outcome);
   procedure Cancel (Item : Slot);
   procedure Note (Event : Driver_Event; Count : Unsigned_64);

   procedure Probe_Loop
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out CuBit.Block_Requests.Device_State;
      Identity  : out CuBit.Device_Identities.Identity);
   procedure Quiesce_Loop;

   package Driver is new CuBit.Foundation.Block_Endpoint
     (Slot => Slot, Writes => Write_Grant_Required,
      Deadline_Microseconds => Deadline, Post => Post,
      Finished => Finished, Collect => Collect, Cancel => Cancel, Note => Note);

   --  The same hardware, open to every client's writes (use one at a time).
   package Open_Driver is new CuBit.Foundation.Block_Endpoint
     (Slot => Slot, Writes => Any_Client_Writes,
      Deadline_Microseconds => Deadline, Post => Post,
      Finished => Finished, Collect => Collect, Cancel => Cancel, Note => Note);

   --  Production CuBit.Foundation.Block_Driver event-loop instance.
   package Loop_Driver is new CuBit.Foundation.Block_Driver
     (Slot           => Slot,
      Writes         => Write_Grant_Required,
      Deadline_Microseconds => Deadline,
      Readiness      => CuBit.Foundation.Lifecycle.No_Ready_Endpoint,
      Probe_And_Init => Probe_Loop,
      Post           => Post,
      Finished       => Finished,
      Collect        => Collect,
      Cancel         => Cancel,
      Note           => Note,
      Quiesce        => Quiesce_Loop);

   --  Single-slot multi-unit Block_Endpoint (models xhci USB_Disk_Service).
   type Unit_Slot is (Only_Slot);
   Unit_Badge_1 : constant Unsigned_64 := 16#424C_4B55_0000_0001#;
   Unit_Badge_2 : constant Unsigned_64 := 16#424C_4B55_0000_0002#;
   Unit_Badge_3 : constant Unsigned_64 := 16#424C_4B55_0000_0003#;
   Unit_Disk_1 : Bytes_View (1 .. Block_Bytes * Disk_Blocks) := [others => 0];
   Unit_Disk_2 : Bytes_View (1 .. Block_Bytes * Disk_Blocks) := [others => 0];
   Unit_Disk_3 : Bytes_View (1 .. Block_Bytes * Disk_Blocks) := [others => 0];
   Unit_Posted   : Boolean := False;
   Unit_Done     : Boolean := False;
   Unit_Fail     : Boolean := False;
   Unit_Posts    : Natural := 0;
   Unit_Collects : Natural := 0;
   Unit_Cancels  : Natural := 0;
   Selected_Unit_Badge : Unsigned_64 := 0;
   Select_Unit_Calls   : Natural := 0;

   procedure Select_Unit (Badge : Unsigned_64);
   procedure Unit_Post (Item : Unit_Slot; Work : Work_Order);
   function Unit_Finished (Item : Unit_Slot) return Boolean;
   procedure Unit_Collect (Item : Unit_Slot; Work : Work_Order; Outcome : out Work_Outcome);
   procedure Unit_Cancel (Item : Unit_Slot);

   package Unit_Driver is new CuBit.Foundation.Block_Endpoint
     (Slot => Unit_Slot, Writes => Write_Grant_Required,
      Deadline_Microseconds => Deadline, Post => Unit_Post,
      Finished => Unit_Finished, Collect => Unit_Collect,
      Cancel => Unit_Cancel, Note => Note,
      Select_Ring_Unit => Select_Unit);

   --  Endpoint with rings disabled.
   package No_Ring_Driver is new CuBit.Foundation.Block_Endpoint
     (Slot => Unit_Slot, Writes => Write_Grant_Required,
      Deadline_Microseconds => Deadline, Post => Unit_Post,
      Finished => Unit_Finished, Collect => Unit_Collect,
      Cancel => Unit_Cancel, Note => Note,
      Enable_Ring => False);

   procedure Poll (Progressed : out Boolean);
   procedure Open_Poll (Progressed : out Boolean);
end Test_Device;
