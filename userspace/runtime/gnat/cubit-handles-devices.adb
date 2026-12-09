------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Devices - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;
with Boot_Timeline_Layout;
with CuBit.Handles.Kernel;
with CuBit.Messages;

package body CuBit.Handles.Devices is

   package K renames CuBit.Handles.Kernel;
   package BT renames Boot_Timeline_Layout;

   Latency_Interactive : constant Unsigned_64 := 2;   --  kernel LATENCY_INTERACTIVE
   Latency_Realtime : constant Unsigned_64 := 3;   --  kernel LATENCY_REALTIME

   function Map_Device
     (Region : Device_Memory; Physical, Virtual, Pages : Unsigned_64;
      Read_Only       : Boolean;
      Write_Combining : Boolean := False;
      Large_Pages     : Boolean := False) return Boolean
   is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Flags  : constant Unsigned_64 :=
        (if Read_Only then ABI.Map_Device_Read_Only else 0)
        or (if Write_Combining then ABI.Map_Device_Write_Combining else 0)
        or (if Large_Pages then ABI.Map_Device_Large_Pages else 0);
      Result : Unsigned_64;
   begin
      if Pages > Unsigned_64 (Unsigned_32'Last) then
         return False;
      end if;
      Msg.tag.label := ABI.Map_Device_Label;
      Msg.tag.length := 4;
      Msg.words :=
        [Physical, Virtual, Pages or Shift_Left (Flags, 32), 0];
      Result := K.Call_Registers (K.Word (Region), Msg'Address);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = ABI.Map_Device_Label
        and then Msg.words (0) = 0;
   end Map_Device;

   function Map_Framebuffer (Region : Device_Memory) return Unsigned_64 is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := ABI.Map_Framebuffer_Label;
      Msg.tag.length := 0;
      Result := K.Call_Registers (K.Word (Region), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= ABI.Map_Framebuffer_Label
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (0);
   end Map_Framebuffer;

   function Port_Call
     (Ports : IO_Ports; Label : Unsigned_32; Port : Unsigned_16;
      Value : Unsigned_64 := 0) return Unsigned_64;
   function Port_Call
     (Ports : IO_Ports; Label : Unsigned_32; Port : Unsigned_16;
      Value : Unsigned_64 := 0) return Unsigned_64
   is
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := Label;
      Msg.tag.length := 2;
      Msg.words := [Unsigned_64 (Port), Value, 0, 0];
      Result := K.Call_Registers (K.Word (Ports), Msg'Address);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= Label
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (0);
   end Port_Call;

   function In_8 (Ports : IO_Ports; Port : Unsigned_16) return Unsigned_64 is
     (Port_Call (Ports, ABI.Port_In_8_Label, Port));
   function In_16 (Ports : IO_Ports; Port : Unsigned_16) return Unsigned_64 is
     (Port_Call (Ports, ABI.Port_In_16_Label, Port));
   function In_32 (Ports : IO_Ports; Port : Unsigned_16) return Unsigned_64 is
     (Port_Call (Ports, ABI.Port_In_32_Label, Port));
   function Out_8 (Ports : IO_Ports; Port : Unsigned_16; Value : Unsigned_8) return Boolean is
     (Port_Call (Ports, ABI.Port_Out_8_Label, Port, Unsigned_64 (Value)) = 0);
   function Out_16 (Ports : IO_Ports; Port : Unsigned_16; Value : Unsigned_16) return Boolean is
     (Port_Call (Ports, ABI.Port_Out_16_Label, Port, Unsigned_64 (Value)) = 0);
   function Out_32 (Ports : IO_Ports; Port : Unsigned_16; Value : Unsigned_32) return Boolean is
     (Port_Call (Ports, ABI.Port_Out_32_Label, Port, Unsigned_64 (Value)) = 0);

   function Register (Role : Unsigned_64; Authority : Notification) return Unsigned_64 is
      package SP renames System_Publications;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := SP.Publish_Role_Label;
      Msg.tag.length := 1;
      Msg.words (0) := Role;
      Result := K.Call (K.Call_Endpoint, K.Word (Authority),
                        Unsigned_64 (System.Storage_Elements.To_Integer (Msg'Address)),
                        0, CuBit.Messages.Wait_Forever);
      if Result = 0 or else Result = Unsigned_64'Last
        or else Msg.tag.label /= SP.Publish_Role_Label
      then
         return Unsigned_64'Last;
      end if;
      return Msg.words (0);
   end Register;

   function Map_Logstore (Authority : Notification) return Boolean is
      package SP renames System_Publications;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := SP.Map_Logstore_Label;
      Msg.tag.length := 0;
      Result := K.Call (K.Call_Endpoint, K.Word (Authority),
                        Unsigned_64 (System.Storage_Elements.To_Integer (Msg'Address)),
                        0, CuBit.Messages.Wait_Forever);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = SP.Map_Logstore_Label
        and then Msg.words (0) = 0;
   end Map_Logstore;

   function Publish
     (Authority : Notification;
      Value     : System_Publications.Published_Value;
      Word      : Unsigned_64) return Boolean
   is
      package SP renames System_Publications;
      Msg    : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := SP.Publish_Label;
      Msg.tag.length := 2;
      Msg.words (0) := SP.Published_Value'Enum_Rep (Value);
      Msg.words (1) := Word;
      Result := K.Call (K.Call_Endpoint, K.Word (Authority),
                        Unsigned_64 (System.Storage_Elements.To_Integer (Msg'Address)),
                        0, CuBit.Messages.Wait_Forever);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = SP.Publish_Label
        and then Msg.words (0) = 0;
   end Publish;

   function Reserve_Realtime
     (Period_Us, Budget_Us, Flags : Unsigned_64; Authority : Scheduling) return Unsigned_64 is
     (K.Call (K.Set_Latency_Contract, Latency_Realtime, Period_Us, Budget_Us, Flags,
              K.Word (Authority)));

   function Reserve_Interactive
     (Period_Us, Budget_Us : Unsigned_64; Authority : Scheduling;
      Flags : Unsigned_64 := 0) return Unsigned_64 is
     (K.Call (K.Set_Latency_Contract, Latency_Interactive, Period_Us, Budget_Us, Flags,
              K.Word (Authority)));

   function Mark_Milestone (Milestone : Unsigned_64; Authority : Notification)
     return Boolean
   is
      Msg : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Result : Unsigned_64;
   begin
      Msg.tag.label := BT.Mark_Label;
      Msg.tag.length := BT.Mark_Request_Words;
      Msg.words (BT.Milestone_Word) := Milestone;
      --  The one Call: the kernel resolves the notification handle and
      --  answers in Msg.
      Result := K.Call (K.Call_Endpoint, K.Word (Authority),
                        Unsigned_64 (System.Storage_Elements.To_Integer (Msg'Address)),
                        0, CuBit.Messages.Wait_Forever);
      return Result /= 0 and then Result /= Unsigned_64'Last
        and then Msg.tag.label = BT.Mark_Label
        and then Msg.tag.length = BT.Mark_Reply_Words
        and then Msg.words (BT.Outcome_Word) = BT.Mark_Outcome'Enum_Rep (BT.Marked);
   end Mark_Milestone;

end CuBit.Handles.Devices;
