with CuBit.Handles.IPC;

package body Intel_GPU_Replies is
   use CuBit.Handles;

   -- The saved reply of the set-aside request being dispatched, if any.
   Dispatched : Reply := No_Reply;

   function Held (Item : Owed) return Boolean is (Valid (Item.Handle));

   procedure Keep (Item : in out Owed; Kept : out Boolean) is
   begin
      Kept := False;
      if Valid (Item.Handle) then return; end if;
      if Valid (Dispatched) then
         Item.Handle := Dispatched;
         Dispatched := No_Reply;
         Kept := True;
         return;
      end if;
      declare
         Saved : constant IPC.Saved_Reply := IPC.Save_Reply;
      begin
         if Saved.Saved then
            Item.Handle := Saved.Handle;
            Kept := True;
         end if;
      end;
   end Keep;

   function Keep (Item : in out Owed) return Boolean is
      Kept : Boolean;
   begin
      Keep (Item, Kept);
      return Kept;
   end Keep;

   procedure Move (From, Into : in out Owed) is
   begin
      if Valid (Into.Handle) then return; end if;
      Into.Handle := From.Handle;
      From.Handle := No_Reply;
   end Move;

   function Answer (Item : in out Owed; Msg : Message) return Unsigned_64 is
      Delivered : Unsigned_64 := 0;
   begin
      if Valid (Item.Handle) then
         Delivered := CuBit.Messages.replyCap (Item.Handle, Msg);
         Item.Handle := No_Reply;
      end if;
      return Delivered;
   end Answer;

   function Answer_With_Derivation
     (Item : in out Owed; Msg : Message; Deriv : CuBit.Handles.Derivation) return Unsigned_64 is
      use type IPC.Reply_Outcome;
      Res : IPC.Reply_Result;
   begin
      if not Valid (Item.Handle) then
         return 0;
      end if;
      Res := IPC.Reply_Saved_With (Item.Handle, Msg, [1 => IPC.Copied (Deriv)]);
      if Res.Outcome /= IPC.Refused then
         Item.Handle := No_Reply;
      end if;
      return (if Res.Outcome = IPC.Transferred then 1 else 0);
   end Answer_With_Derivation;

   function Grantee (Item : Owed) return Reply is (Item.Handle);

   procedure Dispatch (Item : in out Owed) is
      Unused : Message := CuBit.Messages.NULL_MESSAGE;
   begin
      Settle (Unused);
      Dispatched := Item.Handle;
      Item.Handle := No_Reply;
   end Dispatch;

   function Respond (From : Process_ID; Msg : Message) return Unsigned_64 is
      Delivered : Unsigned_64;
   begin
      if Valid (Dispatched) then
         Delivered := CuBit.Messages.replyCap (Dispatched, Msg);
         Dispatched := No_Reply;
         return Delivered;
      end if;
      return CuBit.Messages.reply (From, Msg);
   end Respond;

   function Respond_With_Derivation
     (From : Process_ID; Msg : Message; Item : CuBit.Handles.Derivation) return Unsigned_64 is
      use type IPC.Reply_Outcome;
      Res : IPC.Reply_Result;
   begin
      if Valid (Dispatched) then
         Res := IPC.Reply_Saved_With (Dispatched, Msg, [1 => IPC.Copied (Item)]);
         if Res.Outcome /= IPC.Refused then
            Dispatched := No_Reply;
         end if;
         return (if Res.Outcome = IPC.Transferred then 1 else 0);
      end if;
      Res := IPC.Reply_With (From, Msg, [1 => IPC.Copied (Item)]);
      return (if Res.Outcome = IPC.Transferred then 1 else 0);
   end Respond_With_Derivation;

   procedure Settle (Msg : Message) is
      Delivered : Unsigned_64;
      pragma Unreferenced (Delivered);
   begin
      if Valid (Dispatched) then
         Delivered := CuBit.Messages.replyCap (Dispatched, Msg);
         Dispatched := No_Reply;
      end if;
   end Settle;
end Intel_GPU_Replies;
