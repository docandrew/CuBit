pragma Ada_2022;
with CuBit.Messages;
with CuBit.Process_IDs;
with Interfaces;
package HID_Native_Queues is
   type Delivery_Kind is
     (Delivered, Failed, Target_Died, Cancelled, Queue_Overflow, Transport_Error);
   type Reply_Record is record
      Valid  : Boolean := False;
      Status : Delivery_Kind := Failed;
      From   : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;
      Token  : Interfaces.Unsigned_64 := 0;
      Msg    : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   end record;
   Empty_Reply : constant Reply_Record := (others => <>);
   procedure Enqueue_Reply (Item : Reply_Record);
   procedure Poll_Completion (Item : out Reply_Record;
      Found : out Boolean);
   procedure Poll_Event (Publisher : out CuBit.Process_IDs.Process_ID;
      Item : out CuBit.Messages.Message; Found : out Boolean);
   procedure Drain_Request (Found : out Boolean);
   function Last_Reply_Status return Interfaces.Unsigned_64;
   -- No request API is exported by this publisher. Answer unexpected requests
   -- with the existing empty-reply convention. Offers are never accepted and
   -- end with the call; no carried capability or saved reply is retained.
end HID_Native_Queues;
