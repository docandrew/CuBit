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
   type Inbox_Outcome is (Empty, Event_Taken, Request_Drained);

   procedure Enqueue_Reply (Item : Reply_Record);
   procedure Poll_Completion (Item : out Reply_Record;
      Found : out Boolean);
   function Has_Pending_Reply return Boolean;

   --  Single consumer of both kernel events (Poll_Event) and the process
   --  endpoint inbox (Poll_Service_Request). OP_GPIO_EVENT one-way messages
   --  are returned immediately as Event_Taken with zero userspace buffering;
   --  unexpected RPC callers receive an empty reply and report Request_Drained.
   procedure Poll_Inbox
     (Publisher : out CuBit.Process_IDs.Process_ID;
      Item      : out CuBit.Messages.Message;
      Outcome   : out Inbox_Outcome);
   function Last_Reply_Status return Interfaces.Unsigned_64;
end HID_Native_Queues;
