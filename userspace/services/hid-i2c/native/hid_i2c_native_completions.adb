pragma Ada_2022;
with Interfaces;
with CuBit.Messages;
package body HID_I2C_Native_Completions is
   package M renames CuBit.Messages;
   package Q renames HID_Native_Queues;
   package C renames Reset.Controls;
   package GW renames C.W;
   use type Interfaces.Unsigned_16, Interfaces.Unsigned_64, M.IPC_Flags, Q.Delivery_Kind;
   procedure Receive (S : in out Device.State; Input_State : in out Input.State; Entry_Value : Q.Reply_Record;
      Now : W.Word; Clock_Available : Boolean; Result : out Report) is
      Length : Natural := Natural (Entry_Value.Msg.tag.length);
      I2C_Delivery : Device.T.Delivery_Status;
      GPIO_Delivery : C.Delivery_Status;
   begin
      Result := (others => <>);
      if not Entry_Value.Valid then return; end if;
      Result.Frame_Valid := Length <= Entry_Value.Msg.words'Length and then
         Entry_Value.Msg.tag.reserved = 0 and then Entry_Value.Msg.tag.ipc = M.No_IPC_Flags;
      if not Result.Frame_Valid then Length := 0; end if;
      if Entry_Value.Token /= 0 and then Entry_Value.Token = Input.Control_Token (Input_State) then
         Result.Routed_To := GPIO_Input_Control;
         GPIO_Delivery := (if Entry_Value.Status = Q.Delivered then C.Delivered else C.Failed);
         declare Words : GW.Message_Words (1 .. Length); begin
            for Index in Words'Range loop Words (Index) := Entry_Value.Msg.words (Index - 1); end loop;
            Input.Receive_Control (Input_State, Entry_Value.Token, Entry_Value.From,
               GPIO_Delivery, Entry_Value.Msg.tag.label, GW.Word (Entry_Value.Msg.tag.protocol),
               Words, Now, Clock_Available, Result.GPIO_Result);
         end;
      elsif Entry_Value.Token /= 0 and then Entry_Value.Token = Reset.Observe.Token then
         Result.Routed_To := GPIO_Reset_Control;
         GPIO_Delivery := (if Entry_Value.Status = Q.Delivered then C.Delivered else C.Failed);
         declare Words : GW.Message_Words (1 .. Length); begin
            for Index in Words'Range loop Words (Index) := Entry_Value.Msg.words (Index - 1); end loop;
            Reset.Receive (Entry_Value.Token, Entry_Value.From,
               GPIO_Delivery, Entry_Value.Msg.tag.label, GW.Word (Entry_Value.Msg.tag.protocol),
               Words, Result.GPIO_Result);
         end;
      else
         Result.Routed_To := I2C_Transfer;
         case Entry_Value.Status is
            when Q.Delivered      => I2C_Delivery := Device.T.Delivered;
            when Q.Target_Died    => I2C_Delivery := Device.T.Target_Died;
            when Q.Cancelled      => I2C_Delivery := Device.T.Cancelled;
            when Q.Queue_Overflow => I2C_Delivery := Device.T.Queue_Overflow;
            when others           => I2C_Delivery := Device.T.Transport_Error;
         end case;
         declare Words : W.Message_Words (1 .. Length); begin
            for Index in Words'Range loop Words (Index) := Entry_Value.Msg.words (Index - 1); end loop;
            Device.Receive (S, Entry_Value.Token, Entry_Value.From,
               I2C_Delivery, Entry_Value.Msg.tag.label, W.Word (Entry_Value.Msg.tag.protocol),
               Words, Now, Clock_Available, Result.I2C_Result);
         end;
      end if;
   end Receive;
end HID_I2C_Native_Completions;
