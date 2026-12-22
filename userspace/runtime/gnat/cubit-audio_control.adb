with CuBit.Messages; use CuBit.Messages;
package body CuBit.Audio_Control is
   procedure Exchange
     (Service : CuBit.Handles.Endpoint; Operation : Unsigned_32; Level : Percent;
      Muted : Boolean; Target : Output_Device; Value : out State; Success : out Boolean);
   procedure Exchange
     (Service : CuBit.Handles.Endpoint; Operation : Unsigned_32; Level : Percent;
      Muted : Boolean; Target : Output_Device; Value : out State; Success : out Boolean) is
      Msg : Message := NULL_MESSAGE;
   begin
      Value := (others => <>);
      Msg.tag.label := Operation;
      if Operation = Set_State then
         Msg.tag.length := 2;
         Msg.words (0) := Unsigned_64 (Level);
         Msg.words (1) := Boolean'Pos (Muted);
      elsif Operation = Set_Output then
         Msg.tag.length := 1;
         Msg.words (0) := Output_Device'Enum_Rep (Target);
      end if;
      Msg.tag := capCall (Service, Msg, CuBit.Messages.Wait_Forever);
      Success := Msg.tag.label = 16#F000# and then Msg.tag.length = 4
        and then Msg.tag.protocol = 0 and then Msg.tag.reserved = 0
        and then Msg.words (0) <= 100 and then Msg.words (1) <= 1
        and then Msg.words (2) <= 1 and then Valid_Output_Word (Msg.words (3));
      if Success then
         Value := (Level          => Percent (Msg.words (0)),
                   Muted          => Msg.words (1) = 1,
                   Available      => Msg.words (2) = 1,
                   Active         => Active_Of (Msg.words (3)),
                   Has_HDA        => Has_HDA_Of (Msg.words (3)),
                   Has_USB        => Has_USB_Of (Msg.words (3)),
                   Has_Bluetooth  => Has_Bluetooth_Of (Msg.words (3)),
                   Capture_Active => Capture_Active_Of (Msg.words (3)));
      end if;
   end Exchange;
   procedure Read (Service : CuBit.Handles.Endpoint; Value : out State; Success : out Boolean) is
   begin
      Exchange (Service, Get_State, 0, False, Output_None, Value, Success);
   end Read;
   procedure Set (Service : CuBit.Handles.Endpoint; Level : Percent; Muted : Boolean;
                  Value : out State; Success : out Boolean) is
   begin
      Exchange (Service, Set_State, Level, Muted, Output_None, Value, Success);
   end Set;
   procedure Select_Output (Service : CuBit.Handles.Endpoint; Target : Output_Device;
                            Value : out State; Success : out Boolean) is
   begin
      Exchange (Service, Set_Output, 0, False, Target, Value, Success);
   end Select_Output;
end CuBit.Audio_Control;
