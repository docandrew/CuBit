pragma Ada_2022;
with GPIO_Control_Wire;
package body HID_Native_Queues is
   package M renames CuBit.Messages;
   use type Interfaces.Unsigned_32;

   Reply_Status : Interfaces.Unsigned_64 := 0;
   function Last_Reply_Status return Interfaces.Unsigned_64 is (Reply_Status);

   Queue_Size : constant := 8;
   type Queue_Index is mod Queue_Size;
   Replies : array (Queue_Index) of Reply_Record := [others => Empty_Reply];
   Head, Tail : Queue_Index := 0;
   Queued_Count : Natural range 0 .. Queue_Size := 0;

   function Has_Pending_Reply return Boolean is (Queued_Count > 0);

   procedure Enqueue_Reply (Item : Reply_Record) is
   begin
      if Queued_Count < Queue_Size then
         Replies (Tail) := Item;
         Tail := Tail + 1;
         Queued_Count := Queued_Count + 1;
      end if;
   end Enqueue_Reply;

   procedure Poll_Completion (Item : out Reply_Record; Found : out Boolean) is
   begin
      if Queued_Count > 0 then
         Item := Replies (Head);
         Replies (Head) := Empty_Reply;
         Head := Head + 1;
         Queued_Count := Queued_Count - 1;
         Found := True;
      else
         Item := Empty_Reply;
         Found := False;
      end if;
   end Poll_Completion;

   procedure Poll_Inbox
     (Publisher : out CuBit.Process_IDs.Process_ID;
      Item      : out M.Message;
      Outcome   : out Inbox_Outcome)
   is
      Found : Boolean;
   begin
      if M.Poll_Event (Item, Publisher) then
         Outcome := Event_Taken;
         return;
      end if;
      M.Poll_Service_Request (Publisher, Item, Found);
      if not Found then
         Publisher := CuBit.Process_IDs.No_Process;
         Item := M.NULL_MESSAGE;
         Outcome := Empty;
      elsif Item.tag.label = Interfaces.Unsigned_32 (GPIO_Control_Wire.OP_GPIO_EVENT) then
         Outcome := Event_Taken;
      else
         Reply_Status := M.reply (Publisher, M.NULL_MESSAGE);
         Publisher := CuBit.Process_IDs.No_Process;
         Item := M.NULL_MESSAGE;
         Outcome := Request_Drained;
      end if;
   end Poll_Inbox;
end HID_Native_Queues;
