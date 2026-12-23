------------------------------------------------------------------------------
--  CuBit Pure-SPARK UVC 1.0 / 1.1 / 1.5 Probe & Commit Control Codec Body
------------------------------------------------------------------------------
pragma Ada_2022;

package body UVC_Probe_Commit with
   SPARK_Mode => On
is
   procedure Put_U16_LE (Buf : in out Control_Wire_Buffer; Pos : Natural; Val : Unsigned_16)
   with Pre => Pos <= Control_Wire_Buffer'Last - 1
   is
   begin
      Buf (Pos)     := Unsigned_8 (Val and 16#FF#);
      Buf (Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
   end Put_U16_LE;

   procedure Put_U32_LE (Buf : in out Control_Wire_Buffer; Pos : Natural; Val : Unsigned_32)
   with Pre => Pos <= Control_Wire_Buffer'Last - 3
   is
   begin
      Buf (Pos)     := Unsigned_8 (Val and 16#FF#);
      Buf (Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      Buf (Pos + 2) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      Buf (Pos + 3) := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
   end Put_U32_LE;

   function Get_U16_LE (Buf : Byte_Array; Pos : Natural) return Unsigned_16 is
     (Unsigned_16 (Buf (Pos)) or Shift_Left (Unsigned_16 (Buf (Pos + 1)), 8))
   with Pre => Pos >= Buf'First and then Pos < Buf'Last;

   function Get_U32_LE (Buf : Byte_Array; Pos : Natural) return Unsigned_32 is
     (Unsigned_32 (Buf (Pos))
      or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (Pos + 3)), 24))
   with Pre => Pos >= Buf'First and then Buf'Last >= 3 and then Pos <= Buf'Last - 3;

   procedure Encode
     (Control : Stream_Control;
      Version : UVC_Version;
      Buffer  : out Control_Wire_Buffer;
      Length  : out Control_Length_Bytes)
   is
   begin
      Buffer := [others => 0];
      Length := Control_Length (Version);

      Put_U16_LE (Buffer, 0, Control.Hint);
      Buffer (2) := Unsigned_8 (Control.Format);
      Buffer (3) := Unsigned_8 (Control.Frame);
      Put_U32_LE (Buffer, 4, Unsigned_32 (Control.Frame_Interval));
      Put_U16_LE (Buffer, 8, Control.Key_Frame_Rate);
      Put_U16_LE (Buffer, 10, Control.P_Frame_Rate);
      Put_U16_LE (Buffer, 12, Control.Comp_Quality);
      Put_U16_LE (Buffer, 14, Control.Comp_Window_Size);
      Put_U16_LE (Buffer, 16, Control.Delay_Ms);
      Put_U32_LE (Buffer, 18, Unsigned_32 (Control.Max_Video_Frame_Size));
      Put_U32_LE (Buffer, 22, Unsigned_32 (Control.Max_Payload_Transfer_Size));

      if Length >= Size_UVC_1_1 then
         Put_U32_LE (Buffer, 26, Control.Clock_Frequency_Hz);
         Buffer (30) := Control.Framing_Info;
         Buffer (31) := Control.Preferred_Version;
         Buffer (32) := Control.Min_Version;
         Buffer (33) := Control.Max_Version;
      end if;

      if Length = Size_UVC_1_5 then
         Buffer (34) := Control.Usage;
         Buffer (35) := Control.Bit_Depth_Luma;
         Buffer (36) := Control.Settings;
         Buffer (37) := Control.Max_Number_Of_Ref_Frames;
         Put_U16_LE (Buffer, 38, Control.Rate_Control_Modes);
         Put_U32_LE (Buffer, 40, Control.Layout_Per_Stream_Lo);
         Put_U32_LE (Buffer, 44, Control.Layout_Per_Stream_Hi);
      end if;
   end Encode;

   procedure Decode
     (Data    : Byte_Array;
      Control : out Stream_Control;
      OK      : out Boolean)
   is
      Raw_Interval : Unsigned_32;
      Raw_Frame    : Unsigned_32;
      Raw_Payload  : Unsigned_32;
   begin
      Control := (others => <>);
      OK := False;

      if Data'Length < Size_UVC_1_0 then
         return;
      end if;

      declare
         Base : constant Natural := Data'First;
      begin
         Control.Hint := Get_U16_LE (Data, Base);
         Control.Format := Format_Index (Data (Base + 2));
         Control.Frame := Frame_Index (Data (Base + 3));

         Raw_Interval := Get_U32_LE (Data, Base + 4);
         if Raw_Interval > Unsigned_32 (Frame_Interval_100ns'Last) then
            Control.Frame_Interval := Frame_Interval_100ns'Last;
         else
            Control.Frame_Interval := Frame_Interval_100ns (Raw_Interval);
         end if;

         Control.Key_Frame_Rate := Get_U16_LE (Data, Base + 8);
         Control.P_Frame_Rate := Get_U16_LE (Data, Base + 10);
         Control.Comp_Quality := Get_U16_LE (Data, Base + 12);
         Control.Comp_Window_Size := Get_U16_LE (Data, Base + 14);
         Control.Delay_Ms := Get_U16_LE (Data, Base + 16);

         Raw_Frame := Get_U32_LE (Data, Base + 18);
         if Raw_Frame > Unsigned_32 (Max_Frame_Bytes'Last) then
            Control.Max_Video_Frame_Size := Max_Frame_Bytes'Last;
         else
            Control.Max_Video_Frame_Size := Max_Frame_Bytes (Raw_Frame);
         end if;

         Raw_Payload := Get_U32_LE (Data, Base + 22);
         if Raw_Payload > Unsigned_32 (Max_Payload_Bytes'Last) then
            Control.Max_Payload_Transfer_Size := Max_Payload_Bytes'Last;
         else
            Control.Max_Payload_Transfer_Size := Max_Payload_Bytes (Raw_Payload);
         end if;

         if Data'Length >= Size_UVC_1_1 then
            Control.Clock_Frequency_Hz := Get_U32_LE (Data, Base + 26);
            Control.Framing_Info := Data (Base + 30);
            Control.Preferred_Version := Data (Base + 31);
            Control.Min_Version := Data (Base + 32);
            Control.Max_Version := Data (Base + 33);
         end if;

         if Data'Length >= Size_UVC_1_5 then
            Control.Usage := Data (Base + 34);
            Control.Bit_Depth_Luma := Data (Base + 35);
            Control.Settings := Data (Base + 36);
            Control.Max_Number_Of_Ref_Frames := Data (Base + 37);
            Control.Rate_Control_Modes := Get_U16_LE (Data, Base + 38);
            Control.Layout_Per_Stream_Lo := Get_U32_LE (Data, Base + 40);
            Control.Layout_Per_Stream_Hi := Get_U32_LE (Data, Base + 44);
         end if;
      end;

      OK := True;
   end Decode;

end UVC_Probe_Commit;
