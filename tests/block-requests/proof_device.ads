with Interfaces; use Interfaces;
with System;
with CuBit.Block_Requests; use CuBit.Block_Requests;
with CuBit.Block_Work; use CuBit.Block_Work;
with CuBit.Foundation.Block_Endpoint;

--  A device behind CuBit.Foundation.Block_Endpoint. The actuals assert what
--  every driver may rely on (only valid transfers and advertised flushes reach
--  it) and record the last call for the tests.
package Proof_Device is
   type Slot is range 0 .. 0;

   --  The device state the driver serves (set by the tests' Handle).
   Current : Device_State := (Presence => Faulted);
   Last_Item : Transfer_Request;
   Transfers, Flush_Calls : Natural := 0;
   Short_By : Unsigned_64 := 0;
   Flush_Result : Boolean := True;

   procedure Transfer
     (Item : Transfer_Request; Buffer : System.Address; Moved : out Unsigned_64);
   procedure Flush (Durable : out Boolean);

   procedure Post (Item : Slot; Work : Work_Order);
   function Finished (Item : Slot) return Boolean;
   procedure Collect (Item : Slot; Work : Work_Order; Outcome : out Work_Outcome);
   procedure Cancel (Item : Slot);
   procedure Note (Event : Driver_Event; Count : Unsigned_64);

   package Server is new CuBit.Foundation.Block_Endpoint
     (Slot                  => Slot,
      Writes                => Any_Client_Writes,
      Deadline_Microseconds => 1_000_000,
      Post                  => Post,
      Finished              => Finished,
      Collect               => Collect,
      Cancel                => Cancel,
      Note                  => Note);
end Proof_Device;
