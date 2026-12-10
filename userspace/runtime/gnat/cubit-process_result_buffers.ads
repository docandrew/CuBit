------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Launcher-owned 4096-byte page carrying a child process's typed result.
--
--  @description
--  When a program declares (result (Result_Signature.Declared "My_Result"))
--  in its manifest, its launcher lends it one writable 4096-byte page via the
--  launch block's ring table (CuBit.Outlet_Rings) at reserved index
--  Ring_Index (16#FE#). Before exiting cleanly with status 0, the child
--  writes its canonical CCL result value and its 32-byte result signature
--  identity into the page and sets State = State_Published. Because the
--  launcher owns the backing page, the result survives process exit with
--  zero races and zero kernel exit-ABI changes.
--
--  Page layout (little-endian, 4096 bytes):
--     0  4   magic "PRES"
--     4  u16 format version (Format_Version = 1)
--     6  u16 value bytes V (0 when Empty; 1 .. Maximum_Value_Bytes when Published)
--     8  u32 state (0 = Empty, 1 = Published)
--    12  u32 reserved (0)
--    16  32  identity: SHA-256 of the canonical result signature
--    48  V   canonical CCL value source, printable ASCII
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Canonical_Writers;
with CuBit.Result_Signatures;

package CuBit.Process_Result_Buffers with Pure, SPARK_Mode is

   --  Reserved ring-table slot (CuBit.Outlet_Rings.Outlet_Number): above all
   --  connectors (0 .. 15) and service publications (16#F0# ..).
   Ring_Index : constant := 16#FE#;

   Page_Bytes          : constant := 4_096;
   Header_Bytes        : constant := 48;
   Maximum_Value_Bytes : constant := CuBit.Canonical_Writers.Maximum_Canonical;
   pragma Compile_Time_Error
     (Header_Bytes + Maximum_Value_Bytes > Page_Bytes,
      "process result header and canonical value must fit in one 4096-byte page");

   Format_Version : constant Unsigned_16 := 1;
   Magic_0        : constant Unsigned_8 := Character'Pos ('P');
   Magic_1        : constant Unsigned_8 := Character'Pos ('R');
   Magic_2        : constant Unsigned_8 := Character'Pos ('E');
   Magic_3        : constant Unsigned_8 := Character'Pos ('S');

   Version_Offset  : constant := 4;
   Length_Offset   : constant := 6;
   State_Offset    : constant := 8;
   Reserved_Offset : constant := 12;
   Identity_Offset : constant := 16;

   State_Empty     : constant Unsigned_32 := 0;
   State_Published : constant Unsigned_32 := 1;

   subtype Value_Length is Natural range 0 .. Maximum_Value_Bytes;
   subtype Page_Index is Positive range 1 .. Page_Bytes;
   type Page_Array is array (Page_Index) of Unsigned_8;

   type Buffer_State is (Empty, Published, Wrong_Signature, Malformed);

   procedure Initialize (Page : out Page_Array);

   procedure Write_Value
     (Page     : in out Page_Array;
      Digest   : CuBit.Result_Signatures.Identity;
      Value    : String;
      Accepted : out Boolean);

   procedure Read_Value
     (Page     : Page_Array;
      Expected : CuBit.Result_Signatures.Identity;
      Value    : out String;
      Length   : out Value_Length;
      State    : out Buffer_State)
   with Pre  => Value'First = 1 and then Value'Length >= Maximum_Value_Bytes,
        Post => (if State /= Published then Length = 0);

end CuBit.Process_Result_Buffers;
