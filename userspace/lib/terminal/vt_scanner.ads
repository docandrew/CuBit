------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-speed AVX2 / SWAR printable-ASCII run scanner for VT_Parser.
--
--  @description
--  Scans consecutive pure-printable ASCII bytes (0x20 .. 0x7E) in Ground
--  state so VT_Parser can bulk-blast entire runs into VT_Screen without
--  per-byte state transitions or cursor-wrap checks.
--
--  The pure-SPARK SWAR implementation scans 8 bytes/iteration; on x86-64-v3
--  (CuBit's mandatory CPU floor), the AVX2 fast-path scans 32 bytes/iteration
--  using 4 vector instructions (vmovdqu, vpcmpgtb x2, vpmovmskb + tzcnt).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package VT_Scanner with SPARK_Mode => On is

   type Byte_Array is array (Natural range <>) of Unsigned_8;

   --  Returns the length of the longest prefix of Data starting at From
   --  whose bytes all lie in 16#20# .. 16#7E# (printable 7-bit ASCII).
   function Scan_Printable_ASCII
     (Data : Byte_Array;
      From : Natural) return Natural
   with Pre  => From in Data'Range and then Data'Last < Natural'Last,
        Post => Scan_Printable_ASCII'Result <= Data'Last - From + 1
                and then
                (for all K in 0 .. Scan_Printable_ASCII'Result - 1 =>
                   Data (From + K) in 16#20# .. 16#7E#);

end VT_Scanner;
