------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded pure-SPARK USB HID Consumer Control (Usage Page 0x0C) report
--  descriptor parser and packet decoder for keyboard volume knobs and media
--  keys (Mute 0xE2, Volume Increment 0xE9, Volume Decrement 0xEA).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_Consumer_Report with Pure, SPARK_Mode is

   Max_Descriptor_Bytes : constant := 512;
   Max_Report_Bytes     : constant := 64;
   Max_Report_Bits      : constant := Max_Report_Bytes * 8;

   type Byte_Array is array (Natural range <>) of Unsigned_8;
   subtype Bit_Offset is Natural range 0 .. Max_Report_Bits;

   type Report_Mode is (Mode_None, Mode_Bitmap, Mode_Array);

   type Layout is record
      Valid         : Boolean := False;
      Mode          : Report_Mode := Mode_None;
      Has_Report_ID : Boolean := False;
      Report_ID     : Unsigned_8 := 0;
      --  Bitmap (Variable) mode: 1-bit flag offsets for each usage.
      Has_Mute      : Boolean := False;
      Mute_Bit      : Bit_Offset := 0;
      Has_Vol_Up    : Boolean := False;
      Vol_Up_Bit    : Bit_Offset := 0;
      Has_Vol_Down  : Boolean := False;
      Vol_Down_Bit  : Bit_Offset := 0;
      --  Array (Selector) mode: bit offset, element width (8 or 16), count.
      Array_Bit     : Bit_Offset := 0;
      Array_Bits    : Natural range 0 .. 16 := 0;
      Array_Count   : Natural range 0 .. 8 := 0;
      Usage_Min     : Unsigned_32 := 0;
      Logical_Min   : Unsigned_32 := 0;
      Min_Bytes     : Natural range 0 .. Max_Report_Bytes := 0;
   end record;

   Empty_Layout : constant Layout := (others => <>);

   --  Parse a HID Report Descriptor for a Consumer Control (Usage Page 0x0C)
   --  input report carrying Mute (0xE2), Volume Increment (0xE9), and/or
   --  Volume Decrement (0xEA). Supports both Variable bitmap flags and Array
   --  usage-selector reports (e.g. Das Keyboard 4, QMK, Logitech).
   procedure Parse (Data : Byte_Array; Result : out Layout)
   with Pre => Data'First = 0
               and then Data'Last < Max_Descriptor_Bytes;

   --  Decode one Interrupt-IN Consumer Control packet using a Valid layout.
   --  Returns OK => False if packet length or Report ID does not match.
   procedure Decode
     (L        : Layout;
      Packet   : Byte_Array;
      Mute     : out Boolean;
      Vol_Up   : out Boolean;
      Vol_Down : out Boolean;
      OK       : out Boolean)
   with Pre => L.Valid
               and then Packet'First = 0
               and then Packet'Last < Max_Report_Bytes;

end USB_Consumer_Report;
