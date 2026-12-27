------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK binary codec for Powerbox (file-picker.app) request descriptors
--  and multi-file path replies.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.File_Picker_Protocol;

package CuBit.File_Picker_Codec with
   Pure,
   SPARK_Mode => On
is
   package FPP renames CuBit.File_Picker_Protocol;

   Max_Title_Bytes        : constant := 64;
   Max_Folder_Bytes       : constant := FPP.Max_Path_Bytes;
   Max_Suggested_Bytes    : constant := FPP.Max_Name_Bytes;
   Max_Kind_Bytes         : constant := 64;
   Max_Empty_Bytes        : constant := 64;
   Max_Filter_Label_Bytes : constant := 48;
   Max_Filter_Ext_Bytes   : constant := FPP.Max_Filter_Bytes;
   Max_Multi_Paths        : constant := 1_024;

   subtype Buffer_Length is Natural range 0 .. FPP.Interactive_Loan_Bytes;
   subtype Buffer_Index  is Positive range 1 .. FPP.Interactive_Loan_Bytes;
   type Byte_Buffer is array (Positive range <>) of Unsigned_8;

   type Pick_Descriptor is record
      Title            : String (1 .. Max_Title_Bytes)        := [others => ' '];
      Title_Len        : Natural range 0 .. Max_Title_Bytes   := 0;
      Default_Folder   : String (1 .. Max_Folder_Bytes)       := [others => ' '];
      Folder_Len       : Natural range 0 .. Max_Folder_Bytes  := 0;
      Suggested_Name   : String (1 .. Max_Suggested_Bytes)    := [others => ' '];
      Suggested_Len    : Natural range 0 .. Max_Suggested_Bytes := 0;
      Kind_Label       : String (1 .. Max_Kind_Bytes)         := [others => ' '];
      Kind_Len         : Natural range 0 .. Max_Kind_Bytes    := 0;
      Empty_Label      : String (1 .. Max_Empty_Bytes)        := [others => ' '];
      Empty_Len        : Natural range 0 .. Max_Empty_Bytes   := 0;
      Filter_Label     : String (1 .. Max_Filter_Label_Bytes) := [others => ' '];
      Filter_Label_Len : Natural range 0 .. Max_Filter_Label_Bytes := 0;
      Filter_Ext       : String (1 .. Max_Filter_Ext_Bytes)   := [others => ' '];
      Filter_Ext_Len   : Natural range 0 .. Max_Filter_Ext_Bytes := 0;
   end record;

   Empty_Descriptor : constant Pick_Descriptor := (others => <>);

   procedure Set_Field
     (Dst : out String;
      Len : out Natural;
      Src : String)
   with
      Global => null,
      Pre    => Dst'First = 1 and then Dst'Length <= 256,
      Post   => Len <= Dst'Length;

   --  Encode a Pick_Descriptor ("FPK1" v1) into Buf (1 .. Len).
   procedure Encode_Request
     (Desc : Pick_Descriptor;
      Buf  : out Byte_Buffer;
      Len  : out Natural;
      OK   : out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1 and then Buf'Length <= FPP.Interactive_Loan_Bytes,
      Post   => Len <= Buf'Length and then (if OK then Len >= 8);

   --  Decode a Pick_Descriptor ("FPK1" v1) from Buf (1 .. Used_Len).
   procedure Decode_Request
     (Buf      : Byte_Buffer;
      Used_Len : Natural;
      Desc     : out Pick_Descriptor;
      Valid    : out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Used_Len <= Buf'Length;

   --  Multi-path reply ("FPL1") streaming encoder/decoder:
   --    [1..4] = "FPL1"
   --    [5..6] = Count (u16 LE)
   --    [7..8] = Dir_Len (u16 LE)
   --    [9 .. 8 + Dir_Len] = Dir bytes
   --    repeated Count times: [u16 LE Name_Len] [Name bytes]
   procedure Begin_Multi_Paths
     (Buf     : out Byte_Buffer;
      Dir     : String;
      Used    : out Natural;
      Count   : out Natural;
      OK      : out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length >= 8
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Dir'Length <= Max_Folder_Bytes,
      Post   => Count = 0
                and then Used <= Buf'Length
                and then (if OK then Used >= 8);

   procedure Append_Multi_Path
     (Buf   : in out Byte_Buffer;
      Used  : in out Natural;
      Count : in out Natural;
      Name  : String;
      OK    : out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length >= 8
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Used >= 8
                and then Used <= Buf'Length
                and then Count <= Max_Multi_Paths
                and then Name'Length <= FPP.Max_Name_Bytes,
      Post   => Used <= Buf'Length and then Count <= Max_Multi_Paths;

   procedure Check_Multi_Paths
     (Buf       : Byte_Buffer;
      Used_Len  : Natural;
      Dir       : out String;
      Dir_Len   : out Natural;
      Count     : out Natural;
      First_Off : out Positive;
      Valid     : out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Used_Len <= Buf'Length
                and then Dir'First = 1
                and then Dir'Length = Max_Folder_Bytes,
      Post   => Dir_Len <= Max_Folder_Bytes
                and then Count <= Max_Multi_Paths
                and then (if Valid then First_Off <= Used_Len + 1);

   procedure Next_Multi_Path
     (Buf      : Byte_Buffer;
      Used_Len : Natural;
      Offset   : Positive;
      Name     : out String;
      Name_Len : out Natural;
      Next_Off : out Positive;
      Valid    : out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Used_Len <= Buf'Length
                and then Offset <= Used_Len + 1
                and then Name'First = 1
                and then Name'Length = FPP.Max_Name_Bytes,
      Post   => Name_Len <= FPP.Max_Name_Bytes
                and then (if Valid then Next_Off > Offset and then Next_Off <= Used_Len + 1);

end CuBit.File_Picker_Codec;
