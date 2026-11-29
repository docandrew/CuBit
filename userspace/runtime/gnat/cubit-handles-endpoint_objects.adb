pragma Ada_2022;
with System.Storage_Elements;
with CuBit.Handles.Kernel;
with CuBit.Handles.Startup;
with CuBit.Messages;
with CuBit.Startup_Tables;

package body CuBit.Handles.Endpoint_Objects is

   package K renames CuBit.Handles.Kernel;

   function Valid (Item : Receive_Right) return Boolean is
     (Capability_ABI.Is_Handle_Word (Item.Word));

   function Own_Process return Process is
     (CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text));

   function To_Outcome (W : Unsigned_64) return ABI.Outcome is
     (case W is
        when 0 => ABI.Ok, when 2 => ABI.Limit_Reached, when 3 => ABI.No_Memory,
        when 4 => ABI.Handle_Refused,
        when others => ABI.Refused_Call);

   function Create (Self : Process; Item : out Receive_Right) return ABI.Outcome is
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Status : Unsigned_64;
      Outcome : ABI.Outcome := ABI.Refused_Call;
   begin
      Item := No_Receive_Right;
      Msg.tag.label := Unsigned_32 (ABI.Create_Label);
      Msg.tag.length := 4;
      --  A kernel object answers at once; the deadline is the Call's own.
      Status := K.Call (K.Call_Endpoint, K.Word (Self),
                        Unsigned_64 (System.Storage_Elements.To_Integer (Msg'Address)),
                        0, CuBit.Messages.Wait_Forever);
      if Status /= 0 and then Status /= Unsigned_64'Last and then Msg.tag.length = 4 then
         Outcome := To_Outcome (Msg.words (0));
         if ABI."=" (Outcome, ABI.Ok) then
            Item := (Word => Msg.words (1));
         end if;
      end if;
      return Outcome;
   end Create;

   function Close (Item : Receive_Right) return Boolean is
     (K.Call (K.Close_Handle, Item.Word) = 0);

   function Word_Of (Item : Receive_Right) return Unsigned_64 is (Item.Word);

end CuBit.Handles.Endpoint_Objects;
