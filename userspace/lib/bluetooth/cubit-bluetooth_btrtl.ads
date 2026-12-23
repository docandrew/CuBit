------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Realtek btrtl v1 ("Realtech") & v2 ("RTBTCore") Bluetooth
--  firmware patch parser, config appender, and 0xFC20 fragment builder.
--
--  @description
--  Proved at GNATprove Level 2 (0 unproved VCs, 0 pragma Assume). Tested
--  directly against the vendored Realtek RTL8852BE (0BDA:4853) firmware
--  firmware/rtl_bt/rtl8852bu_fw.bin + rtl8852bu_config.bin.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;
with CuBit.Bluetooth_HCI;

package CuBit.Bluetooth_BTRTL with
   SPARK_Mode => On
is
   package HCI renames CuBit.Bluetooth_HCI;

   Max_Firmware_Bytes : constant := 262_144;
   Max_Config_Bytes   : constant := 4_096;

   --  Realtek config blob magic (0x8723AB55 little-endian: 55 AB 23 87).
   RTL_Config_Magic : constant Unsigned_32 := 16#8723_AB55#;

   --  RTBTCore v2 section opcodes (Linux drivers/bluetooth/btrtl.c).
   RTL_V2_Op_Patch_Image  : constant Unsigned_32 := 1;
   RTL_V2_Op_Dummy_Header : constant Unsigned_32 := 8;

   type Patch_Format is (Format_Unknown, Format_EPatch_V1, Format_RTBTCore_V2);

   type Patch_Slice is record
      Format       : Patch_Format := Format_Unknown;
      FW_Version   : Unsigned_32  := 0;
      Matched_ROM  : Octet        := 0;
      Offset       : Natural range 0 .. Max_Firmware_Bytes := 0;
      Length       : Natural range 0 .. Max_Firmware_Bytes := 0;
   end record;

   function Is_Valid_Config (Config : Octet_Array) return Boolean
   with Global => null;

   --  Parses either a Realtek v2 ("RTBTCore") or v1 ("Realtech") firmware
   --  image and locates the patch payload matching ROM_Version (1-based).
   --  If ROM_Version = 0 or no exact match is found and Fallback_First = True,
   --  selects the first valid patch entry.
   procedure Find_Patch
     (FW             : Octet_Array;
      ROM_Version    : Octet;
      Slice          : out Patch_Slice;
      Status         : out Decode_Status;
      Fallback_First : Boolean := False)
   with
      Global => null,
      Pre    => FW'Length <= Max_Firmware_Bytes,
      Post   => (if Status = OK then
                   Slice.Format /= Format_Unknown
                   and then Slice.Length > 0
                   and then Slice.Offset <= FW'Length
                   and then Slice.Length <= FW'Length - Slice.Offset
                 else
                   Slice.Length = 0);

   function Total_Download_Bytes
     (Patch_Len  : Positive;
      Config_Len : Natural) return Positive
   is (Patch_Len + Config_Len)
   with
      Global => null,
      Pre    => Patch_Len <= Max_Firmware_Bytes and then Config_Len <= Max_Config_Bytes;

   function Download_Fragment_Count (Total_Bytes : Positive) return Positive is
     ((Total_Bytes - 1) / HCI.RTL_Max_Fragment_Payload + 1)
   with
      Global => null,
      Pre    => Total_Bytes <= Max_Firmware_Bytes + Max_Config_Bytes;

   --  Exact Realtek btrtl.c wire fragment index:
   --    Seq = 0          -> 0x00
   --    Seq = 1 .. 127   -> 0x01 .. 0x7F
   --    Seq = 128        -> 0x01 (never re-emits 0x00 mid-stream!)
   --    Is_Last = True   -> sets bit 7 (0x80) end-of-download marker.
   function Wire_Fragment_Index
     (Seq     : Natural;
      Is_Last : Boolean) return Octet
   is
     ((if Seq = 0 then Octet (0)
       else Octet (((Seq - 1) mod 127) + 1))
      or (if Is_Last then Octet (16#80#) else Octet (0)))
   with Global => null;

   --  Extracts fragment Seq (0 .. Download_Fragment_Count - 1) spanning
   --  FW(Slice) followed by Config (when Include_Config = True), producing
   --  a ready-to-send 0xFC20 HCI_Command_Packet.
   procedure Build_Patch_Fragment
     (FW             : Octet_Array;
      Slice          : Patch_Slice;
      Config         : Octet_Array;
      Include_Config : Boolean;
      Seq            : Natural;
      Packet         : out HCI.HCI_Command_Packet;
      Is_Last        : out Boolean;
      Status         : out Decode_Status)
   with
      Global => null,
      Pre    => FW'Length <= Max_Firmware_Bytes
                and then Config'Length <= Max_Config_Bytes
                and then Slice.Length > 0
                and then Slice.Offset <= FW'Length
                and then Slice.Length <= FW'Length - Slice.Offset,
      Post   => (if Status = OK then
                   Packet.Length in 5 .. HCI.RTL_Max_Fragment_Payload + 4
                   and then Packet.Data (1) = LE16_Lo (Unsigned_16 (Op_RTL_Download_Fragment))
                   and then Packet.Data (2) = LE16_Hi (Unsigned_16 (Op_RTL_Download_Fragment))
                 else
                   Packet.Length = 0);

end CuBit.Bluetooth_BTRTL;
