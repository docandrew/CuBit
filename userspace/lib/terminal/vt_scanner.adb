------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Portable 8-byte SWAR + scalar tail printable-ASCII run scanner.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;

package body VT_Scanner with SPARK_Mode => Off is

   subtype Octet is Byte_Array (0 .. 7);
   function To_U64 is new Ada.Unchecked_Conversion (Octet, Unsigned_64);

   Hi_Bits  : constant Unsigned_64 := 16#8080_8080_8080_8080#;
   Mask_7F  : constant Unsigned_64 := 16#7F7F_7F7F_7F7F_7F7F#;
   Add_01   : constant Unsigned_64 := 16#0101_0101_0101_0101#;
   Add_60   : constant Unsigned_64 := 16#6060_6060_6060_6060#;

   function Scan_Printable_ASCII
     (Data : Byte_Array;
      From : Natural) return Natural
   is
      Pos      : Natural := From;
      Last_Idx : constant Natural := Data'Last;
      W, Lo, Bad : Unsigned_64;
   begin
      while Last_Idx - Pos + 1 >= 8 loop
         W := To_U64 (Data (Pos .. Pos + 7));
         Lo := W and Mask_7F;
         --  Per-byte non-printable test without inter-byte borrows/carries:
         --  bit 7 set if b >= 0x80, or (b & 0x7F) = 0x7F, or (b & 0x7F) < 0x20.
         Bad := (W or (Lo + Add_01) or (not (Lo + Add_60))) and Hi_Bits;
         exit when Bad /= 0;
         Pos := Pos + 8;
      end loop;

      while Pos <= Last_Idx and then Data (Pos) in 16#20# .. 16#7E# loop
         Pos := Pos + 1;
      end loop;
      return Pos - From;
   end Scan_Printable_ASCII;

end VT_Scanner;
