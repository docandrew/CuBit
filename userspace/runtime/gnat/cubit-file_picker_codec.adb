------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.File_Picker_Codec with
   SPARK_Mode => On
is
   Magic_Req_0 : constant Unsigned_8 := 16#46#; -- 'F'
   Magic_Req_1 : constant Unsigned_8 := 16#50#; -- 'P'
   Magic_Req_2 : constant Unsigned_8 := 16#4B#; -- 'K'
   Magic_Req_3 : constant Unsigned_8 := 16#31#; -- '1'

   Magic_Lst_0 : constant Unsigned_8 := 16#46#; -- 'F'
   Magic_Lst_1 : constant Unsigned_8 := 16#50#; -- 'P'
   Magic_Lst_2 : constant Unsigned_8 := 16#4C#; -- 'L'
   Magic_Lst_3 : constant Unsigned_8 := 16#31#; -- '1'

   procedure Put_U16_LE
     (Buf : in out Byte_Buffer;
      Off : Positive;
      Val : Natural)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length >= 2
                and then Off <= Buf'Last - 1
                and then Val <= 65_535;

   procedure Put_U16_LE
     (Buf : in out Byte_Buffer;
      Off : Positive;
      Val : Natural)
   is
   begin
      Buf (Off)     := Unsigned_8 (Val mod 256);
      Buf (Off + 1) := Unsigned_8 (Val / 256);
   end Put_U16_LE;

   function Get_U16_LE (Buf : Byte_Buffer; Off : Positive) return Natural
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length >= 2
                and then Off <= Buf'Last - 1,
      Post   => Get_U16_LE'Result <= 65_535;

   function Get_U16_LE (Buf : Byte_Buffer; Off : Positive) return Natural
   is
   begin
      return Natural (Buf (Off)) + Natural (Buf (Off + 1)) * 256;
   end Get_U16_LE;

   procedure Set_Field
     (Dst : out String;
      Len : out Natural;
      Src : String)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      Len := N;
      if N > 0 then
         for I in 0 .. N - 1 loop
            Dst (1 + I) := Src (Src'First + I);
         end loop;
      end if;
   end Set_Field;

   procedure Write_Field
     (Buf  : in out Byte_Buffer;
      Pos  : in out Natural;
      Text : String;
      Len  : Natural;
      OK   : in out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Pos <= Buf'Length
                and then Text'First = 1
                and then Len <= Text'Length
                and then Len <= 256,
      Post   => Pos >= Pos'Old and then Pos <= Buf'Length;

   procedure Write_Field
     (Buf  : in out Byte_Buffer;
      Pos  : in out Natural;
      Text : String;
      Len  : Natural;
      OK   : in out Boolean)
   is
   begin
      if not OK then
         return;
      end if;
      if Buf'Length - Pos < 2 + Len then
         OK := False;
         return;
      end if;
      Put_U16_LE (Buf, Pos + 1, Len);
      Pos := Pos + 2;
      for I in 1 .. Len loop
         Buf (Pos + I) := Unsigned_8 (Character'Pos (Text (I)));
      end loop;
      Pos := Pos + Len;
   end Write_Field;

   procedure Read_Field
     (Buf      : Byte_Buffer;
      Used_Len : Natural;
      Pos      : in out Natural;
      Dst      : out String;
      Len      : out Natural;
      Valid    : in out Boolean)
   with
      Global => null,
      Pre    => Buf'First = 1
                and then Buf'Length <= FPP.Interactive_Loan_Bytes
                and then Used_Len <= Buf'Length
                and then Pos <= Used_Len
                and then Dst'First = 1
                and then Dst'Length <= 256,
      Post   => Pos <= Used_Len and then Len <= Dst'Length;

   procedure Read_Field
     (Buf      : Byte_Buffer;
      Used_Len : Natural;
      Pos      : in out Natural;
      Dst      : out String;
      Len      : out Natural;
      Valid    : in out Boolean)
   is
      Raw_Len : Natural;
   begin
      Dst := [others => ' '];
      Len := 0;
      if not Valid then
         return;
      end if;
      if Used_Len - Pos < 2 then
         Valid := False;
         return;
      end if;
      Raw_Len := Get_U16_LE (Buf, Pos + 1);
      Pos := Pos + 2;
      if Raw_Len > Dst'Length or else Used_Len - Pos < Raw_Len then
         Valid := False;
         return;
      end if;
      for I in 1 .. Raw_Len loop
         Dst (I) := Character'Val (Buf (Pos + I));
      end loop;
      Pos := Pos + Raw_Len;
      Len := Raw_Len;
   end Read_Field;

   procedure Encode_Request
     (Desc : Pick_Descriptor;
      Buf  : out Byte_Buffer;
      Len  : out Natural;
      OK   : out Boolean)
   is
      Pos : Natural;
   begin
      Buf := [others => 0];
      Len := 0;
      OK  := False;
      if Buf'Length < 8 then
         return;
      end if;
      Buf (1) := Magic_Req_0;
      Buf (2) := Magic_Req_1;
      Buf (3) := Magic_Req_2;
      Buf (4) := Magic_Req_3;
      Buf (5) := 1; -- version
      Buf (6) := 0;
      Buf (7) := 0;
      Buf (8) := 0;
      Pos := 8;
      OK  := True;

      Write_Field (Buf, Pos, Desc.Title, Desc.Title_Len, OK);
      Write_Field (Buf, Pos, Desc.Default_Folder, Desc.Folder_Len, OK);
      Write_Field (Buf, Pos, Desc.Suggested_Name, Desc.Suggested_Len, OK);
      Write_Field (Buf, Pos, Desc.Kind_Label, Desc.Kind_Len, OK);
      Write_Field (Buf, Pos, Desc.Empty_Label, Desc.Empty_Len, OK);
      Write_Field (Buf, Pos, Desc.Filter_Label, Desc.Filter_Label_Len, OK);
      Write_Field (Buf, Pos, Desc.Filter_Ext, Desc.Filter_Ext_Len, OK);

      if OK then
         Len := Pos;
      else
         Len := 0;
      end if;
   end Encode_Request;

   procedure Decode_Request
     (Buf      : Byte_Buffer;
      Used_Len : Natural;
      Desc     : out Pick_Descriptor;
      Valid    : out Boolean)
   is
      Pos : Natural := 8;
      L   : Natural;
   begin
      Desc  := Empty_Descriptor;
      Valid := False;
      if Used_Len < 8 then
         return;
      end if;
      if Buf (1) /= Magic_Req_0 or else Buf (2) /= Magic_Req_1
        or else Buf (3) /= Magic_Req_2 or else Buf (4) /= Magic_Req_3
        or else Buf (5) /= 1
      then
         return;
      end if;

      Valid := True;
      Read_Field (Buf, Used_Len, Pos, Desc.Title, L, Valid);
      Desc.Title_Len := L;
      Read_Field (Buf, Used_Len, Pos, Desc.Default_Folder, L, Valid);
      Desc.Folder_Len := L;
      Read_Field (Buf, Used_Len, Pos, Desc.Suggested_Name, L, Valid);
      Desc.Suggested_Len := L;
      Read_Field (Buf, Used_Len, Pos, Desc.Kind_Label, L, Valid);
      Desc.Kind_Len := L;
      Read_Field (Buf, Used_Len, Pos, Desc.Empty_Label, L, Valid);
      Desc.Empty_Len := L;
      Read_Field (Buf, Used_Len, Pos, Desc.Filter_Label, L, Valid);
      Desc.Filter_Label_Len := L;
      Read_Field (Buf, Used_Len, Pos, Desc.Filter_Ext, L, Valid);
      Desc.Filter_Ext_Len := L;
      if not Valid or else Pos > Used_Len then
         Desc := Empty_Descriptor;
         Valid := False;
      end if;
   end Decode_Request;

   procedure Begin_Multi_Paths
     (Buf     : out Byte_Buffer;
      Dir     : String;
      Used    : out Natural;
      Count   : out Natural;
      OK      : out Boolean)
   is
   begin
      Buf   := [others => 0];
      Used  := 0;
      Count := 0;
      OK    := False;
      if Buf'Length < 8 + Dir'Length then
         return;
      end if;
      Buf (1) := Magic_Lst_0;
      Buf (2) := Magic_Lst_1;
      Buf (3) := Magic_Lst_2;
      Buf (4) := Magic_Lst_3;
      Put_U16_LE (Buf, 5, 0);
      Put_U16_LE (Buf, 7, Dir'Length);
      if Dir'Length > 0 then
         for I in 0 .. Dir'Length - 1 loop
            Buf (9 + I) := Unsigned_8 (Character'Pos (Dir (Dir'First + I)));
         end loop;
      end if;
      Used := 8 + Dir'Length;
      OK   := True;
   end Begin_Multi_Paths;

   procedure Append_Multi_Path
     (Buf   : in out Byte_Buffer;
      Used  : in out Natural;
      Count : in out Natural;
      Name  : String;
      OK    : out Boolean)
   is
   begin
      OK := False;
      if Count >= Max_Multi_Paths or else Name'Length = 0 then
         return;
      end if;
      if Buf'Length - Used < 2 + Name'Length then
         return;
      end if;
      Put_U16_LE (Buf, Used + 1, Name'Length);
      Used := Used + 2;
      for I in 0 .. Name'Length - 1 loop
         Buf (Used + 1 + I) := Unsigned_8 (Character'Pos (Name (Name'First + I)));
      end loop;
      Used  := Used + Name'Length;
      Count := Count + 1;
      Put_U16_LE (Buf, 5, Count);
      OK := True;
   end Append_Multi_Path;

   procedure Check_Multi_Paths
     (Buf       : Byte_Buffer;
      Used_Len  : Natural;
      Dir       : out String;
      Dir_Len   : out Natural;
      Count     : out Natural;
      First_Off : out Positive;
      Valid     : out Boolean)
   is
      Raw_Count : Natural;
      Raw_Dir   : Natural;
   begin
      Dir       := [others => ' '];
      Dir_Len   := 0;
      Count     := 0;
      First_Off := 1;
      Valid     := False;
      if Used_Len < 8 then
         return;
      end if;
      if Buf (1) /= Magic_Lst_0 or else Buf (2) /= Magic_Lst_1
        or else Buf (3) /= Magic_Lst_2 or else Buf (4) /= Magic_Lst_3
      then
         return;
      end if;
      Raw_Count := Get_U16_LE (Buf, 5);
      Raw_Dir   := Get_U16_LE (Buf, 7);
      if Raw_Count > Max_Multi_Paths or else Raw_Dir > Max_Folder_Bytes then
         return;
      end if;
      if Used_Len - 8 < Raw_Dir then
         return;
      end if;
      for I in 1 .. Raw_Dir loop
         Dir (I) := Character'Val (Buf (8 + I));
      end loop;
      Dir_Len   := Raw_Dir;
      Count     := Raw_Count;
      First_Off := 9 + Raw_Dir;
      Valid     := True;
   end Check_Multi_Paths;

   procedure Next_Multi_Path
     (Buf      : Byte_Buffer;
      Used_Len : Natural;
      Offset   : Positive;
      Name     : out String;
      Name_Len : out Natural;
      Next_Off : out Positive;
      Valid    : out Boolean)
   is
      Raw_Len : Natural;
   begin
      Name     := [others => ' '];
      Name_Len := 0;
      Next_Off := Offset;
      Valid    := False;
      if Offset > Used_Len or else Used_Len - Offset + 1 < 2 then
         return;
      end if;
      Raw_Len := Get_U16_LE (Buf, Offset);
      if Raw_Len = 0 or else Raw_Len > FPP.Max_Name_Bytes then
         return;
      end if;
      if Used_Len - (Offset + 1) < Raw_Len then
         return;
      end if;
      for I in 1 .. Raw_Len loop
         Name (I) := Character'Val (Buf (Offset + 1 + I));
      end loop;
      Name_Len := Raw_Len;
      Next_Off := Offset + 2 + Raw_Len;
      Valid    := True;
   end Next_Multi_Path;

end CuBit.File_Picker_Codec;
