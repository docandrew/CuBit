------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_BLE with
   SPARK_Mode => On
is
   function Read_LE_I16 (Lo, Hi : Octet) return Integer is
      U : constant Unsigned_16 := Read_LE16 (Lo, Hi);
   begin
      if U >= 32_768 then
         return Integer (U) - 65_536;
      else
         return Integer (U);
      end if;
   end Read_LE_I16;

   function Read_BE_I16 (Hi, Lo : Octet) return Integer is
      U : constant Unsigned_16 := Read_BE16 (Hi, Lo);
   begin
      if U >= 32_768 then
         return Integer (U) - 65_536;
      else
         return Integer (U);
      end if;
   end Read_BE_I16;

   function Clamp_Centi_Celsius (V : Integer) return Centi_Celsius is
     (if V < Integer (Centi_Celsius'First) then Centi_Celsius'First
      elsif V > Integer (Centi_Celsius'Last) then Centi_Celsius'Last
      else Centi_Celsius (V));

   function Clamp_Centi_Percent (V : Integer) return Centi_Percent is
     (if V < Integer (Centi_Percent'First) then Centi_Percent'First
      elsif V > Integer (Centi_Percent'Last) then Centi_Percent'Last
      else Centi_Percent (V));

   function Classify_Appearance (App : GAP_Appearance) return BLE_Device_Category is
      V   : constant Unsigned_16 := Unsigned_16 (App);
      Cat : constant Unsigned_16 := Shift_Right (V, 6);
   begin
      if App = Appearance_Keyboard then
         return BLE_Cat_Keyboard;
      elsif App = Appearance_Mouse then
         return BLE_Cat_Mouse;
      elsif App = Appearance_Joystick or else App = Appearance_Gamepad then
         return BLE_Cat_Gamepad;
      elsif Cat = 16#0021# then
         --  0x0840..0x087F: Audio Sink (Earbud, Headset, Headphones, Speaker)
         return BLE_Cat_Audio;
      elsif Cat = 16#0003# then
         --  0x00C0..0x00FF: Watch / Sports Watch
         return BLE_Cat_Watch;
      elsif Cat in 16#000C# | 16#000D# | 16#0015# then
         --  Thermometer, Heart Rate, Generic Sensor
         return BLE_Cat_Sensor;
      elsif Cat = 16#000F# then
         --  Generic HID (default to Keyboard unless specialized above)
         return BLE_Cat_Keyboard;
      else
         return BLE_Cat_Generic;
      end if;
   end Classify_Appearance;

   procedure Set_Category_If_Generic
     (Result : in out Parsed_Adv_Data;
      Cat    : BLE_Device_Category)
   is
   begin
      if Result.Category = BLE_Cat_Generic and then Cat /= BLE_Cat_Generic then
         Result.Category := Cat;
      end if;
   end Set_Category_If_Generic;

   --  Decode Apple Continuity Proximity Pairing (0x07) battery nibbles
   --  (0..10 => 0%..100%; 15 = unavailable/disconnected).
   function Decode_Apple_Nibble (Nib : Octet) return Optional_Battery is
   begin
      if Nib <= 10 then
         return (Known => True, Percent => Battery_Level (Natural (Nib) * 10));
      else
         return No_Battery;
      end if;
   end Decode_Apple_Nibble;

   procedure Parse_BTHome_V2
     (Payload : Octet_Array;
      Result  : in out Parsed_Adv_Data)
   with Pre => Payload'Length <= 255
   is
      Pos : Natural;
   begin
      --  Byte 0 is BTHome Device Information: version in bits 7..5 (must be 2),
      --  bit 0 = encryption flag (skip encrypted payloads cleanly).
      if Payload'Length < 2 then
         return;
      end if;
      declare
         Info : constant Octet := Payload (Payload'First);
      begin
         if Shift_Right (Unsigned_8 (Info), 5) /= 2
           or else (Unsigned_8 (Info) and 16#01#) /= 0
         then
            return;
         end if;
      end;

      Result.Is_Sensor := True;
      Set_Category_If_Generic (Result, BLE_Cat_Sensor);
      Pos := 1;

      while Pos < Payload'Length loop
         pragma Loop_Variant (Increases => Pos);
         declare
            Obj_ID : constant Octet := Payload (Payload'First + Pos);
            Rem_B  : constant Natural := Payload'Length - Pos - 1;
         begin
            case Obj_ID is
               when 16#00# =>
                  --  Packet ID (uint8)
                  exit when Rem_B < 1;
                  Pos := Pos + 2;
               when 16#01# =>
                  --  Battery % (uint8, 0..100)
                  exit when Rem_B < 1;
                  declare
                     B : constant Octet := Payload (Payload'First + Pos + 1);
                  begin
                     if B <= 100 then
                        Result.Battery := (Known => True, Percent => Battery_Level (B));
                     end if;
                  end;
                  Pos := Pos + 2;
               when 16#02# =>
                  --  Temperature (sint16 LE, factor 0.01 deg C)
                  exit when Rem_B < 2;
                  declare
                     Raw : constant Integer :=
                       Read_LE_I16
                         (Payload (Payload'First + Pos + 1),
                          Payload (Payload'First + Pos + 2));
                  begin
                     Result.Has_Temperature := True;
                     Result.Temperature := Clamp_Centi_Celsius (Raw);
                  end;
                  Pos := Pos + 3;
               when 16#03# =>
                  --  Humidity (uint16 LE, factor 0.01 % RH)
                  exit when Rem_B < 2;
                  declare
                     Raw : constant Unsigned_16 :=
                       Read_LE16
                         (Payload (Payload'First + Pos + 1),
                          Payload (Payload'First + Pos + 2));
                  begin
                     Result.Has_Humidity := True;
                     Result.Humidity := Clamp_Centi_Percent (Integer (Raw));
                  end;
                  Pos := Pos + 3;
               when 16#04# =>
                  --  Pressure (uint24 LE, factor 0.01 hPa -> convert to 0.1 hPa)
                  exit when Rem_B < 3;
                  declare
                     P0 : constant Unsigned_32 := Unsigned_32 (Payload (Payload'First + Pos + 1));
                     P1 : constant Unsigned_32 := Unsigned_32 (Payload (Payload'First + Pos + 2));
                     P2 : constant Unsigned_32 := Unsigned_32 (Payload (Payload'First + Pos + 3));
                     Raw_Centi_HPa : constant Unsigned_32 :=
                       P0 or Shift_Left (P1, 8) or Shift_Left (P2, 16);
                     Deci : constant Unsigned_32 := Raw_Centi_HPa / 10;
                  begin
                     if Deci <= Unsigned_32 (Deci_Hectopascals'Last) then
                        Result.Has_Pressure := True;
                        Result.Pressure := Deci_Hectopascals (Deci);
                     end if;
                  end;
                  Pos := Pos + 4;
               when 16#05# =>
                  --  Illuminance (uint24)
                  exit when Rem_B < 3;
                  Pos := Pos + 4;
               when 16#0C# =>
                  --  Voltage (uint16)
                  exit when Rem_B < 2;
                  Pos := Pos + 3;
               when 16#12# =>
                  --  CO2 concentration (uint16 LE, ppm)
                  exit when Rem_B < 2;
                  declare
                     Raw : constant Unsigned_16 :=
                       Read_LE16
                         (Payload (Payload'First + Pos + 1),
                          Payload (Payload'First + Pos + 2));
                  begin
                     Result.Has_CO2 := True;
                     Result.CO2 := CO2_PPM (Raw);
                  end;
                  Pos := Pos + 3;
               when 16#2E# =>
                  --  Humidity (uint8, factor 1 % RH)
                  exit when Rem_B < 1;
                  declare
                     H : constant Octet := Payload (Payload'First + Pos + 1);
                  begin
                     if H <= 100 then
                        Result.Has_Humidity := True;
                        Result.Humidity := Centi_Percent (Natural (H) * 100);
                     end if;
                  end;
                  Pos := Pos + 2;
               when 16#45# =>
                  --  Temperature (sint16 LE, factor 0.1 deg C)
                  exit when Rem_B < 2;
                  declare
                     Raw : constant Integer :=
                       Read_LE_I16
                         (Payload (Payload'First + Pos + 1),
                          Payload (Payload'First + Pos + 2));
                  begin
                     Result.Has_Temperature := True;
                     Result.Temperature := Clamp_Centi_Celsius (Raw * 10);
                  end;
                  Pos := Pos + 3;
               when others =>
                  --  Unknown BTHome object ID: stop cleanly (length unknown).
                  exit;
            end case;
         end;
      end loop;
   end Parse_BTHome_V2;

   procedure Parse_Ruuvi_V5
     (Payload : Octet_Array;
      Result  : in out Parsed_Adv_Data)
   with Pre => Payload'Length <= 255
   is
   begin
      --  Ruuvi Data Format 5 (RAWv2): 24 bytes starting with format byte 0x05.
      if Payload'Length < 15 or else Payload (Payload'First) /= 16#05# then
         return;
      end if;
      Result.Is_Sensor := True;
      Set_Category_If_Generic (Result, BLE_Cat_Sensor);

      --  Bytes 1..2: Temperature sint16 BE in 0.005 deg C (0x8000 = invalid).
      declare
         T_Raw : constant Integer :=
           Read_BE_I16 (Payload (Payload'First + 1), Payload (Payload'First + 2));
      begin
         if T_Raw /= -32_768 then
            Result.Has_Temperature := True;
            Result.Temperature := Clamp_Centi_Celsius (T_Raw / 2);
         end if;
      end;

      --  Bytes 3..4: Humidity uint16 BE in 0.0025 % (0xFFFF = invalid).
      declare
         H_Raw : constant Unsigned_16 :=
           Read_BE16 (Payload (Payload'First + 3), Payload (Payload'First + 4));
      begin
         if H_Raw /= 16#FFFF# then
            Result.Has_Humidity := True;
            Result.Humidity := Clamp_Centi_Percent (Integer (H_Raw) / 4);
         end if;
      end;

      --  Bytes 13..14: Power info (top 11 bits = voltage - 1600 mV, 2047 = invalid).
      declare
         P_Raw : constant Unsigned_16 :=
           Read_BE16 (Payload (Payload'First + 13), Payload (Payload'First + 14));
         V_Code : constant Unsigned_16 := Shift_Right (P_Raw, 5);
      begin
         if V_Code < 2047 then
            declare
               Mv : constant Natural := 1600 + Natural (V_Code);
            begin
               if Mv <= 2000 then
                  Result.Battery := (Known => True, Percent => 0);
               elsif Mv >= 3000 then
                  Result.Battery := (Known => True, Percent => 100);
               else
                  Result.Battery := (Known => True, Percent => Battery_Level ((Mv - 2000) / 10));
               end if;
            end;
         end if;
      end;
   end Parse_Ruuvi_V5;

   procedure Parse_Aranet
     (Payload : Octet_Array;
      Result  : in out Parsed_Adv_Data)
   with Pre => Payload'Length <= 255
   is
      Len   : constant Natural := Payload'Length;
   begin
      if Len < 2 then
         return;
      end if;
      declare
         First : constant Positive := Payload'First;
         B0    : constant Unsigned_8 := Unsigned_8 (Payload (First));
      begin
         Result.Is_Sensor := True;
         Set_Category_If_Generic (Result, BLE_Cat_Sensor);
         --  Aranet2 (Temp + Humidity): byte 0 = 0x01 (device type), byte 1 = flags
         --  (bit 5 = Smart Home Integration enabled), 22+ bytes total.
         if B0 = 16#01# then
            declare
               Flags : constant Unsigned_8 := Unsigned_8 (Payload (First + 1));
            begin
               if (Flags and 16#20#) = 0 or else Len < 22 then
                  return;
               end if;
               declare
                  T_Raw : constant Unsigned_16 :=
                    Read_LE16 (Payload (First + 10), Payload (First + 11));
                  H_Raw : constant Unsigned_16 :=
                    Read_LE16 (Payload (First + 14), Payload (First + 15));
                  Batt  : constant Octet := Payload (First + 16);
                  Age   : constant Unsigned_16 :=
                    Read_LE16 (Payload (First + 20), Payload (First + 21));
               begin
                  if T_Raw /= 16#FFFF# then
                     Result.Has_Temperature := True;
                     Result.Temperature := Clamp_Centi_Celsius (Integer (T_Raw) * 5);
                  end if;
                  if H_Raw /= 16#FFFF# and then H_Raw <= 1_000 then
                     Result.Has_Humidity := True;
                     Result.Humidity := Centi_Percent (Natural (H_Raw) * 10);
                  end if;
                  if Batt <= 100 then
                     Result.Battery := (Known => True, Percent => Battery_Level (Batt));
                  end if;
                  Result.Age_Seconds := Sensor_Age_Seconds (Age);
               end;
            end;
            return;
         end if;

         --  Aranet4 (CO2 + Temp + Pressure + Humidity): byte 0 = flags
         --  (bit 5 = Smart Home Integration enabled), 21..22 bytes total.
         if (B0 and 16#20#) = 0 or else Len < 21 then
            return;
         end if;
         declare
            CO2_Raw : constant Unsigned_16 :=
              Read_LE16 (Payload (First + 8), Payload (First + 9));
            T_Raw   : constant Unsigned_16 :=
              Read_LE16 (Payload (First + 10), Payload (First + 11));
            P_Raw   : constant Unsigned_16 :=
              Read_LE16 (Payload (First + 12), Payload (First + 13));
            H_Raw   : constant Octet := Payload (First + 14);
            Batt    : constant Octet := Payload (First + 15);
            Status  : constant Octet := Payload (First + 16);
            Age     : constant Unsigned_16 :=
              Read_LE16 (Payload (First + 19), Payload (First + 20));
         begin
            if CO2_Raw /= 16#FFFF# and then CO2_Raw > 0 then
               Result.Has_CO2 := True;
               Result.CO2 := CO2_PPM (CO2_Raw);
            end if;
            if T_Raw /= 16#FFFF# then
               Result.Has_Temperature := True;
               Result.Temperature := Clamp_Centi_Celsius (Integer (T_Raw) * 5);
            end if;
            if P_Raw /= 16#FFFF# and then P_Raw > 0 then
               Result.Has_Pressure := True;
               Result.Pressure := Deci_Hectopascals (P_Raw);
            end if;
            if H_Raw <= 100 then
               Result.Has_Humidity := True;
               Result.Humidity := Centi_Percent (Natural (H_Raw) * 100);
            end if;
            if Batt <= 100 then
               Result.Battery := (Known => True, Percent => Battery_Level (Batt));
            end if;
            case Status is
               when 1 => Result.Air_Quality := AQ_Green;
               when 2 => Result.Air_Quality := AQ_Amber;
               when 3 => Result.Air_Quality := AQ_Red;
               when others => Result.Air_Quality := AQ_Unknown;
            end case;
            Result.Age_Seconds := Sensor_Age_Seconds (Age);
         end;
      end;
   end Parse_Aranet;

   procedure Parse_Apple_Continuity
     (Payload : Octet_Array;
      Result  : in out Parsed_Adv_Data)
   with Pre => Payload'Length <= 255
   is
   begin
      if Payload'Length < 2 then
         return;
      end if;
      declare
         Msg_Type : constant Octet := Payload (Payload'First);
      begin
         if Msg_Type = 16#12# then
            --  Apple Find My / AirTag offline finding beacon.
            Result.Is_Tracker := True;
            Result.Category := BLE_Cat_Tracker;
         elsif Msg_Type = 16#07#
           and then Payload'Length >= 10
           and then Payload (Payload'First + 1) = 16#19#
           and then Payload (Payload'First + 2) = 16#01#
         then
            --  Apple Proximity Pairing (AirPods / Beats):
            --  [0]=0x07, [1]=0x19 (len=25), [2]=0x01 (prefix), [3..4]=model,
            --  [5]=status (bit 5 = 0x20 flipped flag),
            --  [6]=left/right battery nibbles, [7]=charge/case nibbles.
            Result.Has_Audio_Service := True;
            Result.Category := BLE_Cat_Audio;
            declare
               Status_B : constant Octet := Payload (Payload'First + 5);
               Batt_LR  : constant Octet := Payload (Payload'First + 6);
               Batt_C   : constant Octet := Payload (Payload'First + 7);
               Flipped  : constant Boolean := (Unsigned_8 (Status_B) and 16#20#) = 0;
               Hi_Nib   : constant Octet := Octet (Shift_Right (Unsigned_8 (Batt_LR), 4) and 16#0F#);
               Lo_Nib   : constant Octet := Octet (Unsigned_8 (Batt_LR) and 16#0F#);
               Case_Nib : constant Octet := Octet (Unsigned_8 (Batt_C) and 16#0F#);
            begin
               if Flipped then
                  Result.Left_Battery := Decode_Apple_Nibble (Hi_Nib);
                  Result.Right_Battery := Decode_Apple_Nibble (Lo_Nib);
               else
                  Result.Left_Battery := Decode_Apple_Nibble (Lo_Nib);
                  Result.Right_Battery := Decode_Apple_Nibble (Hi_Nib);
               end if;
               Result.Case_Battery := Decode_Apple_Nibble (Case_Nib);

               --  Summarize primary battery as the lowest known earbud (or case).
               if Result.Left_Battery.Known and then Result.Right_Battery.Known then
                  Result.Battery :=
                    (Known   => True,
                     Percent => Battery_Level'Min
                       (Result.Left_Battery.Percent, Result.Right_Battery.Percent));
               elsif Result.Left_Battery.Known then
                  Result.Battery := Result.Left_Battery;
               elsif Result.Right_Battery.Known then
                  Result.Battery := Result.Right_Battery;
               elsif Result.Case_Battery.Known then
                  Result.Battery := Result.Case_Battery;
               end if;
            end;
         end if;
      end;
   end Parse_Apple_Continuity;

   procedure Parse_Advertising_Data
     (Data   : Octet_Array;
      Result : out Parsed_Adv_Data)
   is
      Pos : Natural := 0;
   begin
      Result := Empty_Adv_Data;
      while Pos < Data'Length loop
         pragma Loop_Variant (Increases => Pos);
         declare
            Field_Len : constant Natural := Natural (Data (Data'First + Pos));
         begin
            exit when Field_Len = 0;
            exit when Field_Len > Data'Length - Pos - 1;
            declare
               AD_Type    : constant Octet := Data (Data'First + Pos + 1);
               Payload_Lo : constant Natural := Pos + 2;
               Payload_Sz : constant Natural := Field_Len - 1;
            begin
               case AD_Type is
                  when AD_Name_Shortened | AD_Name_Complete =>
                     if Payload_Sz > 0
                       and then (AD_Type = AD_Name_Complete or else Result.Name.Length = 0)
                     then
                        declare
                           Copy_Len : constant Device_Name_Length :=
                             Natural'Min (Payload_Sz, Max_Device_Name_Length);
                        begin
                           Result.Name := Empty_Device_Name;
                           Result.Name.Length := Copy_Len;
                           for I in 1 .. Copy_Len loop
                              declare
                                 B : constant Octet := Data (Data'First + (Payload_Lo + (I - 1)));
                              begin
                                 if B in 32 .. 126 then
                                    Result.Name.Text (I) := Character'Val (Natural (B));
                                 else
                                    Result.Name.Text (I) := '?';
                                 end if;
                              end;
                           end loop;
                        end;
                     end if;

                  when AD_Appearance =>
                     if Payload_Sz >= 2 then
                        Result.Appearance :=
                          GAP_Appearance
                            (Read_LE16
                               (Data (Data'First + Payload_Lo),
                                Data (Data'First + Payload_Lo + 1)));
                        declare
                           Cat : constant BLE_Device_Category :=
                             Classify_Appearance (Result.Appearance);
                        begin
                           if Cat /= BLE_Cat_Generic then
                              Result.Category := Cat;
                           end if;
                           if Cat in BLE_Cat_Keyboard | BLE_Cat_Mouse | BLE_Cat_Gamepad then
                              Result.Has_HID_Service := True;
                           elsif Cat = BLE_Cat_Audio then
                              Result.Has_Audio_Service := True;
                           elsif Cat = BLE_Cat_Sensor then
                              Result.Is_Sensor := True;
                           end if;
                        end;
                     end if;

                  when AD_UUID16_Incomplete | AD_UUID16_Complete =>
                     declare
                        Off : Natural := 0;
                     begin
                        while Off + 2 <= Payload_Sz loop
                           pragma Loop_Variant (Increases => Off);
                           declare
                              U : constant GATT_UUID16 :=
                                GATT_UUID16
                                  (Read_LE16
                                     (Data (Data'First + Payload_Lo + Off),
                                      Data (Data'First + Payload_Lo + Off + 1)));
                           begin
                              if U = UUID_Service_HID then
                                 Result.Has_HID_Service := True;
                                 Set_Category_If_Generic (Result, BLE_Cat_Keyboard);
                              elsif U = UUID_Service_Battery then
                                 Result.Has_Battery_Service := True;
                              elsif U = UUID_Service_Audio then
                                 Result.Has_Audio_Service := True;
                                 Set_Category_If_Generic (Result, BLE_Cat_Audio);
                              elsif U in UUID_Service_Env_Sense | UUID_Service_HeartRate
                                       | UUID_Service_BTHome | UUID_Service_Aranet
                              then
                                 Result.Is_Sensor := True;
                                 Set_Category_If_Generic (Result, BLE_Cat_Sensor);
                              elsif U in UUID_Service_Tile | UUID_Service_SmartTag | UUID_Service_FMDN then
                                 Result.Is_Tracker := True;
                                 Result.Category := BLE_Cat_Tracker;
                              end if;
                           end;
                           Off := Off + 2;
                        end loop;
                     end;

                  when AD_Service_Data_16 =>
                     if Payload_Sz >= 3 then
                        declare
                           Svc_UUID : constant GATT_UUID16 :=
                             GATT_UUID16
                               (Read_LE16
                                  (Data (Data'First + Payload_Lo),
                                   Data (Data'First + (Payload_Lo + 1))));
                           Data_Len : constant Positive := Payload_Sz - 2;
                           Data_Pos : constant Positive := Data'First + (Payload_Lo + 2);
                        begin
                           if Svc_UUID = UUID_Service_Battery then
                              Result.Has_Battery_Service := True;
                              if Data (Data_Pos) <= 100 then
                                 Result.Battery :=
                                   (Known => True, Percent => Battery_Level (Data (Data_Pos)));
                              end if;
                           elsif Svc_UUID = UUID_Service_BTHome and then Data_Len >= 2 then
                              Parse_BTHome_V2
                                (Data (Data_Pos .. Data_Pos + (Data_Len - 1)), Result);
                           elsif Svc_UUID = UUID_Service_Env_Sense and then Data_Len >= 13 then
                              --  ATC1441 (13 B): [0..5]=MAC, [6..7]=Temp(BE 0.1C), [8]=Hum(%), [9]=Batt(%)
                              --  PVVX (15 B):    [0..5]=MAC, [6..7]=Temp(LE 0.01C), [8..9]=Hum(LE 0.01%), [12]=Batt(%)
                              Result.Is_Sensor := True;
                              Set_Category_If_Generic (Result, BLE_Cat_Sensor);
                              if Data_Len >= 15 then
                                 declare
                                    T_Raw : constant Integer :=
                                      Read_LE_I16 (Data (Data_Pos + 6), Data (Data_Pos + 7));
                                    H_Raw : constant Unsigned_16 :=
                                      Read_LE16 (Data (Data_Pos + 8), Data (Data_Pos + 9));
                                    B_Raw : constant Octet := Data (Data_Pos + 12);
                                 begin
                                    Result.Has_Temperature := True;
                                    Result.Temperature := Clamp_Centi_Celsius (T_Raw);
                                    Result.Has_Humidity := True;
                                    Result.Humidity := Clamp_Centi_Percent (Integer (H_Raw));
                                    if B_Raw <= 100 then
                                       Result.Battery :=
                                         (Known => True, Percent => Battery_Level (B_Raw));
                                    end if;
                                 end;
                              else
                                 declare
                                    T_Raw : constant Integer :=
                                      Read_BE_I16 (Data (Data_Pos + 6), Data (Data_Pos + 7));
                                    H_Raw : constant Octet := Data (Data_Pos + 8);
                                    B_Raw : constant Octet := Data (Data_Pos + 9);
                                 begin
                                    Result.Has_Temperature := True;
                                    Result.Temperature := Clamp_Centi_Celsius (T_Raw * 10);
                                    if H_Raw <= 100 then
                                       Result.Has_Humidity := True;
                                       Result.Humidity := Centi_Percent (Natural (H_Raw) * 100);
                                    end if;
                                    if B_Raw <= 100 then
                                       Result.Battery :=
                                         (Known => True, Percent => Battery_Level (B_Raw));
                                    end if;
                                 end;
                              end if;
                           elsif Svc_UUID in UUID_Service_Tile | UUID_Service_SmartTag | UUID_Service_FMDN then
                              Result.Is_Tracker := True;
                              Result.Category := BLE_Cat_Tracker;
                           end if;
                        end;
                     end if;

                  when AD_Manufacturer_Data =>
                     if Payload_Sz >= 2 then
                        declare
                           Company  : constant Unsigned_16 :=
                             Read_LE16
                               (Data (Data'First + Payload_Lo),
                                Data (Data'First + (Payload_Lo + 1)));
                           Data_Len : constant Natural := Payload_Sz - 2;
                           Copy_Len : constant Mfg_Data_Length :=
                             Natural'Min (Data_Len, Max_Mfg_Data_Bytes);
                        begin
                           Result.Has_Mfg_Data := True;
                           Result.Mfg_Company := Company;
                           Result.Mfg_Len := Copy_Len;
                           Result.Mfg_Data := [others => 0];
                           for I in 1 .. Copy_Len loop
                              Result.Mfg_Data (I) :=
                                Data (Data'First + (Payload_Lo + 2) + (I - 1));
                           end loop;

                           if Data_Len >= 2 then
                              declare
                                 Data_Pos : constant Positive :=
                                   Data'First + (Payload_Lo + 2);
                              begin
                                 if Company = Company_Apple then
                                    Parse_Apple_Continuity
                                      (Data (Data_Pos .. Data_Pos + (Data_Len - 1)), Result);
                                 elsif Company = Company_Ruuvi and then Data_Len >= 15 then
                                    Parse_Ruuvi_V5
                                      (Data (Data_Pos .. Data_Pos + (Data_Len - 1)), Result);
                                 elsif Company = Company_SAF_Tehnika then
                                    Parse_Aranet
                                      (Data (Data_Pos .. Data_Pos + (Data_Len - 1)), Result);
                                 end if;
                              end;
                           end if;
                        end;
                     end if;

                  when others =>
                     null;
               end case;
            end;
            Pos := Pos + 1 + Field_Len;
         end;
      end loop;
   end Parse_Advertising_Data;

end CuBit.Bluetooth_BLE;
