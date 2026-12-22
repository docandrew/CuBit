------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_HID with
   SPARK_Mode => On
is
   function To_Delta (B : Octet) return HID_Delta is
     (if B >= 128 then HID_Delta (Integer (B) - 256) else HID_Delta (Integer (B)));

   function Encode_HIDP_Header (Header : HIDP_Header) return Octet is
      Hi : constant Octet :=
        (case Header.Tx_Type is
           when Tx_Handshake    => 16#00#,
           when Tx_HID_Control  => 16#10#,
           when Tx_Get_Report   => 16#40#,
           when Tx_Set_Report   => 16#50#,
           when Tx_Get_Protocol => 16#60#,
           when Tx_Set_Protocol => 16#70#,
           when Tx_Data         => 16#A0#,
           when Tx_Unknown      => 16#F0#);
   begin
      return Hi or Header.Parameter;
   end Encode_HIDP_Header;

   function Decode_HIDP_Header (Byte : Octet) return HIDP_Header is
      Hi : constant Octet := Shift_Right (Byte, 4) and 16#0F#;
      Lo : constant Octet := Byte and 16#0F#;
   begin
      return
        (Tx_Type   => (case Hi is
                         when 16#0# => Tx_Handshake,
                         when 16#1# => Tx_HID_Control,
                         when 16#4# => Tx_Get_Report,
                         when 16#5# => Tx_Set_Report,
                         when 16#6# => Tx_Get_Protocol,
                         when 16#7# => Tx_Set_Protocol,
                         when 16#A# => Tx_Data,
                         when others => Tx_Unknown),
         Parameter => Lo);
   end Decode_HIDP_Header;

   procedure Decode_Boot_Keyboard
     (Data   : Octet_Array;
      Report : out Boot_Keyboard_Report;
      Status : out Decode_Status)
   is
      Offset : Natural := 0;
   begin
      Report := (others => <>);
      if Data'Length < 8 then
         Status := Truncated;
         return;
      end if;

      --  Accept HIDP DATA|INPUT (0xA1) framing with optional Report ID 0x01.
      if Data (Data'First) = 16#A1# then
         if Data'Length >= 10 and then Data (Data'First + 1) = 16#01# then
            Offset := 2;
         elsif Data'Length >= 9 then
            Offset := 1;
         else
            Status := Truncated;
            return;
         end if;
      end if;

      Report.Modifiers := HID_Modifier_Mask (Data (Data'First + Offset));
      for I in Key_Slot_Index loop
         declare
            K : constant HID_Key_Usage :=
              HID_Key_Usage (Data (Data'First + Offset + 1 + Natural (I)));
         begin
            Report.Keys (I) := K;
            if K = Key_Rollover then
               Report.Rollover := True;
            end if;
         end;
      end loop;
      Status := OK;
   end Decode_Boot_Keyboard;

   procedure Decode_Boot_Mouse
     (Data   : Octet_Array;
      Report : out Boot_Mouse_Report;
      Status : out Decode_Status)
   is
      Offset : Natural := 0;
      Rem_Len : Natural;
   begin
      Report := (others => <>);
      if Data'Length < 3 then
         Status := Truncated;
         return;
      end if;

      if Data (Data'First) = 16#A1# then
         if Data'Length >= 5 and then Data (Data'First + 1) = 16#02# then
            Offset := 2;
         elsif Data'Length >= 4 then
            Offset := 1;
         else
            Status := Truncated;
            return;
         end if;
      end if;

      Rem_Len := Data'Length - Offset;
      if Rem_Len < 3 then
         Status := Truncated;
         return;
      end if;

      Report.Buttons := HID_Button_Mask (Data (Data'First + Offset));
      Report.Delta_X := To_Delta (Data (Data'First + Offset + 1));
      Report.Delta_Y := To_Delta (Data (Data'First + Offset + 2));
      if Rem_Len >= 4 then
         Report.Wheel := To_Delta (Data (Data'First + Offset + 3));
         Report.Has_Wheel := True;
      end if;
      Status := OK;
   end Decode_Boot_Mouse;

   function Contains_Key (Keys : Key_Slot_Array; Usage : HID_Key_Usage) return Boolean is
     (Usage /= Key_None
      and then (for some I in Key_Slot_Index => Keys (I) = Usage));

   procedure Diff_Keyboard
     (Tracker : in out Keyboard_Tracker;
      Current : Boot_Keyboard_Report;
      Diff    : out Keyboard_Diff)
   is
      procedure Push (U : HID_Key_Usage; Released : Boolean) is
      begin
         if Diff.Count < Max_Key_Transitions then
            Diff.Count := Diff.Count + 1;
            Diff.Events (Diff.Count) := (Usage => U, Released => Released);
         end if;
      end Push;
   begin
      Diff := (Count => 0, Events => [others => (others => <>)]);
      if Current.Rollover then
         return;
      end if;

      --  1. Modifier transitions (HID usages 224 .. 231).
      for Bit in 0 .. 7 loop
         pragma Loop_Invariant (Diff.Count <= Bit);
         declare
            Mask : constant HID_Modifier_Mask :=
              HID_Modifier_Mask (Shift_Left (Unsigned_8 (1), Bit));
            Was_Down : constant Boolean := (Tracker.Previous.Modifiers and Mask) /= 0;
            Now_Down : constant Boolean := (Current.Modifiers and Mask) /= 0;
            Usage    : constant HID_Key_Usage := HID_Key_Usage (224 + Bit);
         begin
            if Was_Down and then not Now_Down then
               Push (Usage, Released => True);
            elsif not Was_Down and then Now_Down then
               Push (Usage, Released => False);
            end if;
         end;
      end loop;

      --  2. Released regular keys.
      for I in Key_Slot_Index loop
         pragma Loop_Invariant (Diff.Count <= Max_Key_Transitions);
         declare
            K : constant HID_Key_Usage := Tracker.Previous.Keys (I);
         begin
            if K /= Key_None and then not Contains_Key (Current.Keys, K) then
               Push (K, Released => True);
            end if;
         end;
      end loop;

      --  3. Pressed regular keys.
      for I in Key_Slot_Index loop
         pragma Loop_Invariant (Diff.Count <= Max_Key_Transitions);
         declare
            K : constant HID_Key_Usage := Current.Keys (I);
         begin
            if K /= Key_None and then not Contains_Key (Tracker.Previous.Keys, K) then
               Push (K, Released => False);
            end if;
         end;
      end loop;

      Tracker.Previous := Current;
   end Diff_Keyboard;

end CuBit.Bluetooth_HID;
