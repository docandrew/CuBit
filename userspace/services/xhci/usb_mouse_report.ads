------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Bounded pure SPARK USB HID Mouse Report Descriptor parser and report
--  decoder (INPUT-001.1).
--
--  @description
--  USB HID Boot Protocol (protocol 0) is standardized as 3 bytes (buttons,
--  dx, dy) with no scroll wheel. Most physical USB mice suppress wheel
--  deltas in Boot Protocol and only emit them in Report Protocol (protocol 1),
--  often with an optional Report ID byte or 12/16-bit X/Y fields. This
--  package parses a mouse interface's HID Report Descriptor into a fixed
--  bit-field layout and decodes incoming interrupt-IN packets safely.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_Mouse_Report with Pure, SPARK_Mode is

   Max_Descriptor_Bytes : constant := 512;
   Max_Report_Bytes     : constant := 64;
   Max_Report_Bits      : constant := Max_Report_Bytes * 8;

   subtype Descriptor_Index is Natural range 0 .. Max_Descriptor_Bytes - 1;
   type Byte_Array is array (Natural range <>) of Unsigned_8;

   subtype Bit_Offset is Natural range 0 .. Max_Report_Bits;
   subtype Axis_Bits  is Natural range 0 .. 16;

   type Layout is record
      Valid         : Boolean := False;
      Has_Report_ID : Boolean := False;
      Report_ID     : Unsigned_8 := 0;
      Buttons_Bit   : Bit_Offset := 0;
      Buttons_Count : Natural range 0 .. 8 := 0;
      X_Bit         : Bit_Offset := 0;
      X_Size        : Axis_Bits := 0;
      Y_Bit         : Bit_Offset := 0;
      Y_Size        : Axis_Bits := 0;
      Has_Wheel     : Boolean := False;
      Wheel_Bit     : Bit_Offset := 0;
      Wheel_Size    : Axis_Bits := 0;
      Min_Bytes     : Natural range 0 .. Max_Report_Bytes := 0;
   end record;

   Boot_Fallback : constant Layout := (others => <>);

   --  Parse a raw USB HID Report Descriptor and extract the Mouse collection's
   --  button, X, Y, and Wheel field bit positions. Sets Result.Valid => True
   --  only when Buttons, X, Y, and Wheel are all found within Max_Report_Bytes.
   procedure Parse (Data : Byte_Array; Result : out Layout)
   with Pre => Data'First = 0 and then Data'Length <= Max_Descriptor_Bytes;

   --  Decode one Report-Protocol mouse packet using a Valid layout.
   --  Returns OK => False if the packet is too short or carries a different
   --  Report ID (e.g., consumer-control or battery report on a composite dongle).
   procedure Decode
     (L       : Layout;
      Packet  : Byte_Array;
      Buttons : out Unsigned_8;
      DX      : out Integer;
      DY      : out Integer;
      DZ      : out Integer;
      OK      : out Boolean)
   with Pre => L.Valid and then Packet'First = 0 and then Packet'Length <= Max_Report_Bytes;

end USB_Mouse_Report;
