------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  AVX2 (32 bytes/iter) + scalar tail printable-ASCII run scanner.
--  Note: The AVX2 inline asm runs in SPARK_Mode => Off behind the proved
--  VT_Scanner specification; a pure-SPARK reference version is cross-checked
--  in tests/terminal/.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code; use System.Machine_Code;

package body VT_Scanner with SPARK_Mode => Off is

   Lo_Vec  : constant array (0 .. 31) of Unsigned_8 := [others => 16#1F#]
     with Alignment => 32;
   Del_Vec : constant array (0 .. 31) of Unsigned_8 := [others => 16#7F#]
     with Alignment => 32;

   function Scan_Printable_ASCII
     (Data : Byte_Array;
      From : Natural) return Natural
   is
      Pos       : Natural := From;
      Last_Idx  : constant Natural := Data'Last;
      Mask      : Unsigned_32;
      Count     : Unsigned_32;
      Ptr       : System.Address;
   begin
      while Last_Idx - Pos + 1 >= 32 loop
         Ptr := Data (Pos)'Address;
         Asm
           ("vmovdqu (%1), %%ymm0" & ASCII.LF &
            "vpcmpgtb %2, %%ymm0, %%ymm1" & ASCII.LF &
            "vpcmpeqb %3, %%ymm0, %%ymm2" & ASCII.LF &
            "vpandn %%ymm1, %%ymm2, %%ymm0" & ASCII.LF &
            "vpmovmskb %%ymm0, %0",
            Outputs  => Unsigned_32'Asm_Output ("=r", Mask),
            Inputs   => [System.Address'Asm_Input ("r", Ptr),
                         Unsigned_8'Asm_Input ("m", Lo_Vec (0)),
                         Unsigned_8'Asm_Input ("m", Del_Vec (0))],
            Clobber  => "ymm0,ymm1,ymm2",
            Volatile => False);
         if Mask = 16#FFFF_FFFF# then
            Pos := Pos + 32;
         else
            Mask := not Mask;
            Asm
              ("tzcntl %1, %0",
               Outputs  => Unsigned_32'Asm_Output ("=r", Count),
               Inputs   => Unsigned_32'Asm_Input ("r", Mask),
               Clobber  => "cc",
               Volatile => False);
            return (Pos - From) + Natural (Count);
         end if;
      end loop;

      while Pos <= Last_Idx and then Data (Pos) in 16#20# .. 16#7E# loop
         Pos := Pos + 1;
      end loop;
      return Pos - From;
   end Scan_Printable_ASCII;

end VT_Scanner;
