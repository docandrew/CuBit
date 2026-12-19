------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CVIF v1 zero-heap, SPARK-proved binary encoder, decoder, and pack reader
--
--  @description
--  Implements the exact binary specification in docs/cvif.md:
--    - Single-icon .cvif files (Kind = 0)
--    - Multi-icon .cvif packs (Kind = 1) up to 65,535 icons / 32 MiB with
--      zero-RAM-copy O(log N) binary search by name, optional Unicode
--      codepoint lookup, and strict contiguity / exact-EOF validation.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.CVIF.Codec with Pure, SPARK_Mode is
   Format_Version    : constant Unsigned_8 := 1;
   Kind_Single_Icon  : constant Unsigned_8 := 0;
   Kind_Icon_Pack    : constant Unsigned_8 := 1;

   Flag_Tintable_Bit : constant Unsigned_8 := 1;

   File_Header_Bytes : constant := 12;
   Pack_Entry_Bytes  : constant := 48;
   Pack_Name_Max     : constant := 32;
   Icon_Header_Bytes : constant := 8;
   Cmd_Header_Bytes  : constant := 14;

   Max_Icon_Bytes    : constant := 8_192;
   Max_Pack_Icons    : constant := 65_535;
   Max_Pack_Bytes    : constant := 33_554_432;

   subtype Byte_Index is Natural range 0 .. Max_Pack_Bytes - 1;
   type Byte_Array is array (Byte_Index range <>) of Unsigned_8;

   subtype Pack_Icon_Count is Natural range 0 .. Max_Pack_Icons;
   subtype Pack_Icon_Index is Positive range 1 .. Max_Pack_Icons;
   subtype Pack_Name_Length is Natural range 0 .. Pack_Name_Max;

   type Decode_Status is
     (OK,
      Too_Small,
      Too_Large,
      Bad_Magic,
      Unsupported_Version,
      Bad_Kind,
      Bad_Flags,
      Bad_Count,
      Bad_Design_Units,
      Bad_Op,
      Bad_Axis,
      Bad_Coord,
      Bad_Radius,
      Bad_Stroke,
      Bad_Segment,
      Segment_Overflow,
      Truncated,
      Trailing_Bytes,
      Bad_Pack_Name,
      Unsorted_Pack_Names,
      Bad_Codepoint,
      Bad_Pack_Layout,
      Buffer_Too_Small,
      Invalid_Program);

   type Pack_View is record
      Valid       : Boolean         := False;
      Icon_Count  : Pack_Icon_Count := 0;
      Data_Start  : Natural         := 0;
      Total_Bytes : Natural         := 0;
   end record;

   Empty_Pack : constant Pack_View := (others => <>);

   type Pack_Entry_Info is record
      Name      : String (1 .. Pack_Name_Max) := [others => ' '];
      Name_Len  : Pack_Name_Length            := 0;
      Codepoint : Unsigned_32                 := 0;
      Offset    : Natural                     := 0;
      Length    : Natural                     := 0;
      Tintable  : Boolean                     := False;
   end record;

   function Valid_Pack_View (Bytes : Byte_Array; Pack : Pack_View) return Boolean is
     (Pack.Valid
        and then Pack.Icon_Count >= 1
        and then Pack.Total_Bytes = Bytes'Length
        and then Bytes'Length <= Max_Pack_Bytes
        and then Pack.Data_Start = File_Header_Bytes + Pack.Icon_Count * Pack_Entry_Bytes
        and then Pack.Data_Start <= Pack.Total_Bytes);

   function Valid_Pack_Name_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.');

   function Valid_Unicode_Scalar (CP : Unsigned_32) return Boolean is
     (CP = 0
        or else (CP <= 16#10FFFF#
                   and then (CP < 16#D800# or else CP > 16#DFFF#)));

   --  Encode a single Icon_Program as a complete Kind = 0 .cvif file.
   procedure Encode_Icon
     (Program   : Icon_Program;
      Out_Bytes : out Byte_Array;
      Written   : out Natural;
      Status    : out Decode_Status)
     with Pre  => Out_Bytes'First = 0
            and then Out_Bytes'Length <= Max_Pack_Bytes,
          Post => Written <= Out_Bytes'Length;

   --  Encode just an Icon Record (without 12-byte file header) into Out_Bytes
   --  starting at Start_At. Useful when building .cvif icon packs.
   procedure Encode_Icon_Record
     (Program   : Icon_Program;
      Out_Bytes : in out Byte_Array;
      Start_At  : Natural;
      Written   : out Natural;
      Status    : out Decode_Status)
     with Pre  => Out_Bytes'First = 0
            and then Out_Bytes'Length <= Max_Pack_Bytes
            and then Start_At <= Out_Bytes'Length,
          Post => Written <= Out_Bytes'Length - Start_At;

   --  Decode a complete Kind = 0 single-icon .cvif file. Fails closed on any
   --  malformed field, invalid range, truncation, or trailing bytes.
   procedure Decode_Icon
     (Bytes   : Byte_Array;
      Program : out Icon_Program;
      Status  : out Decode_Status)
     with Pre  => Bytes'First = 0 and then Bytes'Length <= Max_Pack_Bytes,
          Post => (if Status = OK then Valid_Program (Program));

   --  Validate a Kind = 1 .cvif icon pack in one O(Icon_Count) pass with zero
   --  RAM copy of the directory. Proves names are strictly ascending, offsets
   --  are contiguous and non-overlapping, and the last entry ends at exact EOF.
   procedure Inspect_Pack
     (Bytes  : Byte_Array;
      Pack   : out Pack_View;
      Status : out Decode_Status)
     with Pre  => Bytes'First = 0 and then Bytes'Length <= Max_Pack_Bytes,
          Post => (if Status = OK then Valid_Pack_View (Bytes, Pack)
                   else not Pack.Valid);

   --  Read metadata for pack entry Index (1 .. Pack.Icon_Count) in O(1).
   procedure Read_Pack_Entry
     (Bytes : Byte_Array;
      Pack  : Pack_View;
      Index : Pack_Icon_Index;
      Info  : out Pack_Entry_Info)
     with Pre => Bytes'First = 0
            and then Valid_Pack_View (Bytes, Pack)
            and then Index <= Pack.Icon_Count;

   --  O(log Icon_Count) binary search by ASCII name directly over Bytes.
   procedure Find_Pack_Icon_By_Name
     (Bytes : Byte_Array;
      Pack  : Pack_View;
      Name  : String;
      Found : out Boolean;
      Index : out Pack_Icon_Count)
     with Pre  => Bytes'First = 0
            and then Valid_Pack_View (Bytes, Pack),
          Post => (if Found then Index in 1 .. Pack.Icon_Count else Index = 0);

   --  Linear directory lookup by Unicode codepoint (Codepoint > 0).
   procedure Find_Pack_Icon_By_Codepoint
     (Bytes     : Byte_Array;
      Pack      : Pack_View;
      Codepoint : Unsigned_32;
      Found     : out Boolean;
      Index     : out Pack_Icon_Count)
     with Pre  => Bytes'First = 0
            and then Valid_Pack_View (Bytes, Pack),
          Post => (if Found then Index in 1 .. Pack.Icon_Count else Index = 0);

   --  Decode icon Index (1 .. Pack.Icon_Count) directly from a validated pack.
   procedure Decode_Pack_Icon
     (Bytes   : Byte_Array;
      Pack    : Pack_View;
      Index   : Pack_Icon_Index;
      Program : out Icon_Program;
      Status  : out Decode_Status)
     with Pre  => Bytes'First = 0
            and then Valid_Pack_View (Bytes, Pack)
            and then Index <= Pack.Icon_Count,
          Post => (if Status = OK then Valid_Program (Program));

   --  Write the 12-byte Kind = 1 pack file header at offset 0.
   procedure Write_Pack_Header
     (Out_Bytes  : in out Byte_Array;
      Icon_Count : Pack_Icon_Index;
      Status     : out Decode_Status)
     with Pre => Out_Bytes'First = 0 and then Out_Bytes'Length <= Max_Pack_Bytes;

   --  Write one 48-byte pack directory entry at slot Index (1 .. Icon_Count).
   procedure Write_Pack_Entry
     (Out_Bytes : in out Byte_Array;
      Index     : Pack_Icon_Index;
      Name      : String;
      Codepoint : Unsigned_32;
      Offset    : Natural;
      Length    : Natural;
      Tintable  : Boolean;
      Status    : out Decode_Status)
     with Pre => Out_Bytes'First = 0
            and then Out_Bytes'Length <= Max_Pack_Bytes;
end CuBit.CVIF.Codec;
