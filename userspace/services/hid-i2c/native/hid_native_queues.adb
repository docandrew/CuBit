pragma Ada_2022;
with GPIO_Control_Wire;
package body HID_Native_Queues is
   package M renames CuBit.Messages;
   use type Interfaces.Unsigned_32, Interfaces.Unsigned_64;
   Reply_Status : Interfaces.Unsigned_64 := 0;
   function Last_Reply_Status return Interfaces.Unsigned_64 is (Reply_Status);
   Pending_Event : Boolean := False;
   Pending_From  : CuBit.Process_IDs.Process_ID := CuBit.Process_IDs.No_Process;
   Pending_Msg   : M.Message := M.NULL_MESSAGE;
   procedure Drain_Request (Found : out Boolean) is
      Caller : CuBit.Process_IDs.Process_ID;
      Request : M.Message;
   begin
      M.Poll_Service_Request (Caller, Request, Found);
      if Found then
         if Request.tag.label = Interfaces.Unsigned_32 (GPIO_Control_Wire.OP_GPIO_EVENT)
           and then not Pending_Event
         then
            Pending_Event := True;
            Pending_From := Caller;
            Pending_Msg := Request;
            Found := False;
         else
            Reply_Status := M.reply (Caller, M.NULL_MESSAGE);
         end if;
      end if;
   end Drain_Request;
   Queue_Size : constant := 8;
   type Queue_Index is mod Queue_Size;
   Replies : array (Queue_Index) of Reply_Record := [others => Empty_Reply];
   Head, Tail : Queue_Index := 0;
   Queued_Count : Natural range 0 .. Queue_Size := 0;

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
   procedure Poll_Event (Publisher : out CuBit.Process_IDs.Process_ID;
      Item : out M.Message; Found : out Boolean) is
   begin
      if Pending_Event then
         Publisher := Pending_From;
         Item := Pending_Msg;
         Pending_Event := False;
         Found := True;
         return;
      end if;
      Found := M.Poll_Event (Item, Publisher);
      if not Found then
         M.Poll_Service_Request (Publisher, Item, Found);
         if Found and then Item.tag.label /= Interfaces.Unsigned_32 (GPIO_Control_Wire.OP_GPIO_EVENT) then
            Reply_Status := M.reply (Publisher, M.NULL_MESSAGE);
            Found := False;
            Publisher := CuBit.Process_IDs.No_Process;
            Item := M.NULL_MESSAGE;
         end if;
      end if;
   end Poll_Event;
end HID_Native_Queues;
