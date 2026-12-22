------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Typed Bluetooth & raw BLE beacon interface for CCL (`bluetooth.devices`,
--  `bluetooth.beacons`, `bluetooth.beacons-by-company`, `bluetooth.scan`).
--
--  @description
--  Exposes discovered/paired Bluetooth Classic and BLE devices plus raw
--  BLE Manufacturer Specific Data payloads (`company_id` + `bytes : List<Integer>`)
--  directly from bluetooth.svc so pure CCL scripts and live circuits can parse
--  any BLE sensor protocol (Aranet4, Aranet2, BTHome, Ruuvi, custom beacons)
--  without touching Ada or kernel code. Never exposes link keys or LTKs.
------------------------------------------------------------------------------
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;

package CCL.Interfaces.Bluetooth with SPARK_Mode is
   use Standard.Interfaces;

   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS    : constant := 4;
   PUBLISHED_TYPES      : constant := 6;

   TYPE_SOURCE : constant String :=
     "(type Bluetooth_Kind (enum Unknown Audio Keyboard Mouse Gamepad Sensor Tracker Watch)) " &
     "(type Bluetooth_Device (record " &
     "(address String) (name String) (kind Bluetooth_Kind) (rssi_dbm Integer) " &
     "(battery_pct Integer) (paired Boolean) (connected Boolean) " &
     "(company_id Integer) (mfg_len Integer))) " &
     "(type Bluetooth_Beacon (record " &
     "(address String) (name String) (rssi_dbm Integer) " &
     "(company_id Integer) (bytes (List Integer))))";

   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#FF25_A23E_3A35_DB2E#,
      16#7534_7392_0482_5139#,
      16#2259_FD7B_51CF_DC5A#,
      16#29E5_024C_1CB5_A828#];
   DEVICE_KEY : constant CCL.Objects.Schema_Key :=
     [16#3A56_FA11_16A6_A762#,
      16#6162_EA2E_5CE5_FDFC#,
      16#28C1_AC73_7C03_D0CC#,
      16#34E6_F525_1D61_BF6C#];
   DEVICES_KEY : constant CCL.Objects.Schema_Key :=
     [16#80D7_2560_4FC5_4233#,
      16#CFDA_7E2F_368C_A753#,
      16#4314_E3FD_3F55_F259#,
      16#2F67_E179_AFF6_030B#];
   BEACON_KEY : constant CCL.Objects.Schema_Key :=
     [16#21B4_8F0D_2F36_C3D6#,
      16#E105_225C_EAAA_DB08#,
      16#5231_3635_8183_4399#,
      16#883C_3B44_9E1D_3125#];
   BEACONS_KEY : constant CCL.Objects.Schema_Key :=
     [16#B12D_9BC4_BEC4_065B#,
      16#9511_033E_CB58_4205#,
      16#1018_1BD4_24C2_9172#,
      16#ECBE_DE1C_4752_3D65#];

   DEVICE_FIELDS  : constant := 9;
   DEVICE_CELLS   : constant := 1 + 2 + 2 + 1 + 1 + 2 + 2;
   MAXIMUM_DEVICES : constant := 32;

   BEACON_FIELDS  : constant := 5;
   MAX_BEACON_BYTES : constant := 24;
   BEACON_MAX_CELLS : constant := 1 + 2 + 1 + 1 + 1 + MAX_BEACON_BYTES;
   MAXIMUM_BEACONS  : constant := (CCL.Objects.Maximum_Cells - 1) / BEACON_MAX_CELLS;

   type Device_Kind is
     (Kind_Unknown, Kind_Audio, Kind_Keyboard, Kind_Mouse,
      Kind_Gamepad, Kind_Sensor, Kind_Tracker, Kind_Watch);

   subtype Address_String is String (1 .. 17);
   subtype Name_String    is String (1 .. 48);
   subtype Name_Length    is Natural range 0 .. 48;
   subtype Byte_Length    is Natural range 0 .. MAX_BEACON_BYTES;
   type Byte_Array is array (1 .. MAX_BEACON_BYTES) of Unsigned_8;

   type Device_Info is record
      Address     : Address_String := "00:00:00:00:00:00";
      Name        : Name_String    := [others => ' '];
      Name_Len    : Name_Length    := 0;
      Kind        : Device_Kind    := Kind_Unknown;
      RSSI_dBm    : Integer        := 0;
      Battery_Pct : Integer        := -1;
      Paired      : Boolean        := False;
      Connected   : Boolean        := False;
      Company_ID  : Natural        := 0;
      Mfg_Len     : Byte_Length    := 0;
   end record;

   subtype Device_Count is Natural range 0 .. MAXIMUM_DEVICES;
   type Device_Array is array (1 .. MAXIMUM_DEVICES) of Device_Info;

   type Beacon_Info is record
      Address    : Address_String := "00:00:00:00:00:00";
      Name       : Name_String    := [others => ' '];
      Name_Len   : Name_Length    := 0;
      RSSI_dBm   : Integer        := 0;
      Company_ID : Natural        := 0;
      Length     : Byte_Length    := 0;
      Bytes      : Byte_Array     := [others => 0];
   end record;

   subtype Beacon_Count is Natural range 0 .. MAXIMUM_BEACONS;
   type Beacon_Array is array (1 .. MAXIMUM_BEACONS) of Beacon_Info;

   type Operation is (Devices, Beacons, Beacons_By_Company, Scan);
   function Name (Item : Operation) return String is
     (case Item is
         when Devices            => "devices",
         when Beacons            => "beacons",
         when Beacons_By_Company => "beacons-by-company",
         when Scan               => "scan");

   FIRST_BINDING : constant Unsigned_32 :=
     CCL.Binding_Blocks.First (CCL.Binding_Blocks.Bluetooth);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Device, Devices, Beacon, Beacons : CCL.Objects.Binding;
   end record;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);
   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);

   procedure Devices_Value
     (Contract : CCL.Objects.Binding;
      Items    : Device_Array;
      Count    : Device_Count;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

   procedure Beacons_Value
     (Contract : CCL.Objects.Binding;
      Items    : Beacon_Array;
      Count    : Beacon_Count;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);
end CCL.Interfaces.Bluetooth;
