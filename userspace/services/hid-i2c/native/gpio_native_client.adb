pragma Ada_2022;
with Interfaces;
with CuBit.Handles.IPC;
with CuBit.Messages;
with GPIO_Channel_Badges;
package body GPIO_Native_Client is
   package W renames GPIO_Control_Wire;
   package M renames CuBit.Messages;
   package P renames CuBit.Process_IDs;
   package Q renames HID_Native_Queues;
   use type Interfaces.Unsigned_16;
   use type M.IPC_Flags, M.Call_Ending;
   use type CuBit.Handles.ABI.Kind;
   use type Q.Delivery_Kind;
   Peer_Process : P.Process_ID := P.No_Process;
   function Resolve return Binding is
      D : constant CuBit.Handles.IPC.Description := CuBit.Handles.IPC.Describe (Controller);
      Sender : P.Process_ID;
   begin
      if not D.Current then return (Endpoint_Refused, D.Why); end if;
      if D.Kind /= CuBit.Handles.ABI.Endpoint then return (Status => Wrong_Endpoint_Kind); end if;
      if not D.Held.Write then return (Status => Missing_Write_Right); end if;
      if not GPIO_Channel_Badges.Valid_Word (D.Authority_Tag) then return (Status => Wrong_Channel_Badge); end if;
      Sender := P.From_Word (D.Object);
      if not P.Is_Process (Sender) then return (Status => Invalid_Endpoint_Identity); end if;
      Peer_Process := Sender;
      return (Endpoint_Resolved, Sender, D.Authority_Tag);
   end Resolve;
   procedure Submit (Item : W.Request; Token : W.Word; Accepted : out Boolean) is
      Data : constant W.Message_Words := W.Encode (Item);
      Message : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      Ending : M.Call_Ending;
      Peer : P.Process_ID := Peer_Process;
   begin
      if not P.Is_Process (Peer) then
         declare
            D : constant CuBit.Handles.IPC.Description := CuBit.Handles.IPC.Describe (Controller);
         begin
            if D.Current then
               Peer := P.From_Word (D.Object);
               Peer_Process := Peer;
            end if;
         end;
      end if;
      Message.tag.label := W.Label_Of (Item.Kind);
      Message.tag.protocol := M.Protocol_Flags (W.Protocol_Version);
      Message.tag.length := Interfaces.Unsigned_8 (Data'Length);
      for I in Data'Range loop Message.words (I) := Data (I); end loop;
      Tag := M.capCall (Controller, Message, M.Deadline_After (1_000));
      Ending := M.Ending_Of (Tag);
      Accepted := True;
      Q.Enqueue_Reply
        ((Valid  => True,
          Status => (if Ending = M.Call_Answered then Q.Delivered else Q.Failed),
          From   => Peer,
          Token  => Token,
          Msg    => Message));
   end Submit;
   procedure Receive (S : in out Controls.State; Item : Q.Reply_Record;
      Now : W.Word; Clock_Available : Boolean; Result : out Controls.Receive_Result)
   is
      Delivery : Controls.Delivery_Status;
      Length : Natural := Natural (Item.Msg.tag.length);
   begin
      Result := Controls.Unrelated; if not Item.Valid then return; end if;
      Delivery := (if Item.Status = Q.Delivered then Controls.Delivered else Controls.Failed);
      if Length > Item.Msg.words'Length or else Item.Msg.tag.reserved /= 0
        or else Item.Msg.tag.ipc /= M.No_IPC_Flags then Length := 0; end if;
      declare Data : W.Message_Words (1 .. Length); begin
         for I in Data'Range loop Data (I) := Item.Msg.words (I - 1); end loop;
         Controls.Receive (S, Item.Token, Item.From, Delivery,
            Item.Msg.tag.label, W.Word (Item.Msg.tag.protocol), Data,
            Now, Clock_Available, Result);
      end;
   end Receive;
end GPIO_Native_Client;
