------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK BLE Advertising & Scan Response Data Parser (GAP AD structures,
--  Appearance, Service UUIDs, Battery Service 0x180F, Apple Continuity
--  AirPods/Beats battery & Find My/AirTag trackers, BTHome v2, ATC/PVVX,
--  and RuuviTag Data Format 5 environmental sensors).
--
--  @description
--  Single-pass, bounded, allocation-free parser verified at GNATprove Level 2
--  (0 unproved VCs, 0 pragma Assume). Turns raw BLE advertising octets into
--  strongly typed CuBit peripheral classification, battery levels, and
--  environmental telemetry.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_BLE with
   SPARK_Mode => On
is
   --  Bluetooth SIG Company Identifiers (little-endian in AD type 0xFF)
   Company_Apple       : constant Unsigned_16 := 16#004C#;
   Company_Microsoft   : constant Unsigned_16 := 16#0006#;
   Company_Ruuvi       : constant Unsigned_16 := 16#0499#;
   Company_SAF_Tehnika : constant Unsigned_16 := 16#0702#;  --  Aranet4 / Aranet2

   --  Standard GAP AD Type codes (Core Spec Supplement)
   AD_UUID16_Incomplete : constant Octet := 16#02#;
   AD_UUID16_Complete   : constant Octet := 16#03#;
   AD_Name_Shortened    : constant Octet := 16#08#;
   AD_Name_Complete     : constant Octet := 16#09#;
   AD_Service_Data_16   : constant Octet := 16#16#;
   AD_Appearance        : constant Octet := 16#19#;
   AD_Manufacturer_Data : constant Octet := 16#FF#;

   type Parsed_Adv_Data is record
      Name                : Device_Name         := Empty_Device_Name;
      Appearance          : GAP_Appearance      := Appearance_Unknown;
      Category            : BLE_Device_Category := BLE_Cat_Generic;
      Has_HID_Service     : Boolean             := False;
      Has_Battery_Service : Boolean             := False;
      Has_Audio_Service   : Boolean             := False;
      Is_Tracker          : Boolean             := False;
      Is_Sensor           : Boolean             := False;
      Battery             : Optional_Battery    := No_Battery;
      Left_Battery        : Optional_Battery    := No_Battery;
      Right_Battery       : Optional_Battery    := No_Battery;
      Case_Battery        : Optional_Battery    := No_Battery;
      Has_Temperature     : Boolean             := False;
      Temperature         : Centi_Celsius       := 0;
      Has_Humidity        : Boolean             := False;
      Humidity            : Centi_Percent       := 0;
      Has_CO2             : Boolean             := False;
      CO2                 : CO2_PPM             := 0;
      Has_Pressure        : Boolean             := False;
      Pressure            : Deci_Hectopascals   := 0;
      Air_Quality         : Air_Quality_Level   := AQ_Unknown;
      Age_Seconds         : Sensor_Age_Seconds  := 0;
      Has_Mfg_Data        : Boolean             := False;
      Mfg_Company         : Unsigned_16         := 0;
      Mfg_Len             : Mfg_Data_Length     := 0;
      Mfg_Data            : Mfg_Data_Array      := [others => 0];
   end record;

   Empty_Adv_Data : constant Parsed_Adv_Data := (others => <>);

   --  Map a 16-bit Bluetooth SIG GAP Appearance code to a CuBit BLE category.
   function Classify_Appearance (App : GAP_Appearance) return BLE_Device_Category
   with Global => null;

   --  Convert a 16-bit signed two's-complement wire word to Integer (-32768..32767).
   function Read_LE_I16 (Lo, Hi : Octet) return Integer
   with
      Global => null,
      Post   => Read_LE_I16'Result in -32_768 .. 32_767;

   function Read_BE_I16 (Hi, Lo : Octet) return Integer
   with
      Global => null,
      Post   => Read_BE_I16'Result in -32_768 .. 32_767;

   --  Parse a raw BLE advertising / scan-response payload (bounded <= 255 B).
   --  Malformed or truncated AD elements terminate parsing safely without
   --  discarding already-parsed fields.
   procedure Parse_Advertising_Data
     (Data   : Octet_Array;
      Result : out Parsed_Adv_Data)
   with
      Global => null,
      Pre    => Data'Length <= 255;

end CuBit.Bluetooth_BLE;
