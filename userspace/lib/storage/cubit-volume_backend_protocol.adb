------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Volume_Backend_Protocol with
   SPARK_Mode => On
is
   procedure Put_LE16
     (Buf   : in out Byte_Buffer;
      At_B  : Natural;
      Value : Unsigned_16)
   with Pre => At_B >= Buf'First and then Buf'Last >= 1 and then At_B <= Buf'Last - 1
   is
   begin
      Buf (At_B)     := Unsigned_8 (Value and 16#FF#);
      Buf (At_B + 1) := Unsigned_8 (Shift_Right (Value, 8) and 16#FF#);
   end Put_LE16;

   procedure Put_LE32
     (Buf   : in out Byte_Buffer;
      At_B  : Natural;
      Value : Unsigned_32)
   with Pre => At_B >= Buf'First and then Buf'Last >= 3 and then At_B <= Buf'Last - 3
   is
   begin
      for K in 0 .. 3 loop
         Buf (At_B + K) := Unsigned_8 (Shift_Right (Value, K * 8) and 16#FF#);
      end loop;
   end Put_LE32;

   procedure Put_LE64
     (Buf   : in out Byte_Buffer;
      At_B  : Natural;
      Value : Unsigned_64)
   with Pre => At_B >= Buf'First and then Buf'Last >= 7 and then At_B <= Buf'Last - 7
   is
   begin
      for K in 0 .. 7 loop
         Buf (At_B + K) := Unsigned_8 (Shift_Right (Value, K * 8) and 16#FF#);
      end loop;
   end Put_LE64;

   function Get_LE16 (Buf : Byte_Buffer; At_B : Natural) return Unsigned_16
   with Pre => At_B >= Buf'First and then Buf'Last >= 1 and then At_B <= Buf'Last - 1
   is
   begin
      return Unsigned_16 (Buf (At_B))
        or Shift_Left (Unsigned_16 (Buf (At_B + 1)), 8);
   end Get_LE16;

   function Get_LE32 (Buf : Byte_Buffer; At_B : Natural) return Unsigned_32
   with Pre => At_B >= Buf'First and then Buf'Last >= 3 and then At_B <= Buf'Last - 3
   is
      V : Unsigned_32 := 0;
   begin
      for K in reverse 0 .. 3 loop
         V := Shift_Left (V, 8) or Unsigned_32 (Buf (At_B + K));
      end loop;
      return V;
   end Get_LE32;

   function Get_LE64 (Buf : Byte_Buffer; At_B : Natural) return Unsigned_64
   with Pre => At_B >= Buf'First and then Buf'Last >= 7 and then At_B <= Buf'Last - 7
   is
      V : Unsigned_64 := 0;
   begin
      for K in reverse 0 .. 7 loop
         V := Shift_Left (V, 8) or Unsigned_64 (Buf (At_B + K));
      end loop;
      return V;
   end Get_LE64;

   procedure From_Wire
     (Code  : Unsigned_8;
      Kind  : out Backend_Kind;
      Valid : out Boolean)
   is
   begin
      case Code is
         when Backend_Code_Ext2 =>
            Kind := Backend_Ext2;
            Valid := True;
         when Backend_Code_Ext3 =>
            Kind := Backend_Ext3;
            Valid := True;
         when Backend_Code_FAT32 =>
            Kind := Backend_FAT32;
            Valid := True;
         when Backend_Code_Bcachefs =>
            Kind := Backend_Bcachefs;
            Valid := True;
         when others =>
            Kind := Backend_Ext2;
            Valid := False;
      end case;
   end From_Wire;

   function Pack_Mount_Info
     (Kind       : Backend_Kind;
      Flags      : Unsigned_32;
      Block_Size : Unsigned_32) return Unsigned_64
   is
      Lo_Kind  : constant Unsigned_64 := Unsigned_64 (To_Wire (Kind));
      Lo_Flags : constant Unsigned_64 := Shift_Left (Unsigned_64 (Flags and 16#FF#), 8);
      Hi_Block : constant Unsigned_64 := Shift_Left (Unsigned_64 (Block_Size), 32);
   begin
      return Lo_Kind or Lo_Flags or Hi_Block;
   end Pack_Mount_Info;

   procedure Unpack_Mount_Info
     (Word       : Unsigned_64;
      Kind       : out Backend_Kind;
      Flags      : out Unsigned_32;
      Block_Size : out Unsigned_32;
      Valid      : out Boolean)
   is
      Kind_Byte : constant Unsigned_8 := Unsigned_8 (Word and 16#FF#);
      Kind_OK   : Boolean;
   begin
      From_Wire (Kind_Byte, Kind, Kind_OK);
      Flags := Unsigned_32 (Shift_Right (Word, 8) and 16#FF#);
      Block_Size := Unsigned_32 (Shift_Right (Word, 32) and 16#FFFF_FFFF#);
      Valid := Kind_OK and then Block_Size >= 512 and then Block_Size <= 65_536
        and then (Block_Size and (Block_Size - 1)) = 0;
   end Unpack_Mount_Info;

   procedure Encode_Volume_Stat
     (Item : Volume_Stat_Record;
      Buf  : out Volume_Stat_Bytes_Array)
   is
   begin
      Buf := [others => 0];
      Put_LE32 (Buf, 0,  Unsigned_32 (To_Wire (Item.Kind)));
      Put_LE32 (Buf, 4,  Item.Flags);
      Put_LE32 (Buf, 8,  Item.Block_Size);
      Put_LE32 (Buf, 12, Item.Dirty_Flag);
      Put_LE64 (Buf, 16, Item.Total_Blocks);
      Put_LE64 (Buf, 24, Item.Free_Blocks);
      Put_LE64 (Buf, 32, Item.Releasing_Blocks);
      Put_LE64 (Buf, 40, Item.Total_Inodes);
      Put_LE64 (Buf, 48, Item.Free_Inodes);
      Put_LE64 (Buf, 56, Item.Reserved);
   end Encode_Volume_Stat;

   procedure Decode_Volume_Stat
     (Buf   : Volume_Stat_Bytes_Array;
      Item  : out Volume_Stat_Record;
      Valid : out Boolean)
   is
      Raw_Kind : constant Unsigned_32 := Get_LE32 (Buf, 0);
      Kind     : Backend_Kind;
      Kind_OK  : Boolean;
   begin
      Item := (others => <>);
      Valid := False;
      if Raw_Kind > Unsigned_32 (Unsigned_8'Last) then
         return;
      end if;
      From_Wire (Unsigned_8 (Raw_Kind), Kind, Kind_OK);
      if not Kind_OK then
         return;
      end if;
      Item :=
        (Kind             => Kind,
         Flags            => Get_LE32 (Buf, 4),
         Block_Size       => Get_LE32 (Buf, 8),
         Dirty_Flag       => Get_LE32 (Buf, 12),
         Total_Blocks     => Get_LE64 (Buf, 16),
         Free_Blocks      => Get_LE64 (Buf, 24),
         Releasing_Blocks => Get_LE64 (Buf, 32),
         Total_Inodes     => Get_LE64 (Buf, 40),
         Free_Inodes      => Get_LE64 (Buf, 48),
         Reserved         => Get_LE64 (Buf, 56));
      Valid := Item.Block_Size >= 512 and then Item.Block_Size <= 65_536
        and then (Item.Block_Size and (Item.Block_Size - 1)) = 0;
   end Decode_Volume_Stat;

   procedure Encode_Object_Attr
     (Item : Object_Attr_Record;
      Buf  : out Object_Attr_Bytes_Array)
   is
   begin
      Buf := [others => 0];
      Put_LE64 (Buf, 0,  Unsigned_64 (Item.Object_ID));
      Put_LE64 (Buf, 8,  Item.Size_Bytes);
      Put_LE64 (Buf, 16, Item.Modified_Sec);
      Put_LE64 (Buf, 24, Item.Changed_Sec);
      Put_LE64 (Buf, 32, Item.Accessed_Sec);
      Put_LE32 (Buf, 40, Item.Generation);
      Put_LE32 (Buf, 44, Item.Mode);
      Put_LE32 (Buf, 48, Item.Nlink);
      Put_LE32 (Buf, 52, Item.Uid);
      Put_LE32 (Buf, 56, Item.Gid);
      Put_LE32 (Buf, 60, Item.Object_Flags);
      Put_LE32 (Buf, 64, To_Wire (Item.Kind));
      Put_LE32 (Buf, 68, Item.Reserved);
   end Encode_Object_Attr;

   procedure Decode_Object_Attr
     (Buf             : Object_Attr_Bytes_Array;
      Item            : out Object_Attr_Record;
      Valid           : out Boolean;
      Allow_No_Object : Boolean := False)
   is
      Raw_Kind : constant Unsigned_32 := Get_LE32 (Buf, 64);
      Kind     : Object_Kind;
   begin
      Item := (others => <>);
      Valid := False;
      case Raw_Kind is
         when Object_Code_Regular   => Kind := Kind_Regular;
         when Object_Code_Directory => Kind := Kind_Directory;
         when Object_Code_Symlink   => Kind := Kind_Symlink;
         when others => return;
      end case;
      Item :=
        (Object_ID    => Volume_Object_ID (Get_LE64 (Buf, 0)),
         Size_Bytes   => Get_LE64 (Buf, 8),
         Modified_Sec => Get_LE64 (Buf, 16),
         Changed_Sec  => Get_LE64 (Buf, 24),
         Accessed_Sec => Get_LE64 (Buf, 32),
         Generation   => Get_LE32 (Buf, 40),
         Mode         => Get_LE32 (Buf, 44),
         Nlink        => Get_LE32 (Buf, 48),
         Uid          => Get_LE32 (Buf, 52),
         Gid          => Get_LE32 (Buf, 56),
         Object_Flags => Get_LE32 (Buf, 60),
         Kind         => Kind,
         Reserved     => Get_LE32 (Buf, 68));
      Valid :=
        (if Allow_No_Object then Item.Object_ID /= No_Object or else Item.Nlink /= 0
         else Item.Object_ID /= No_Object);
   end Decode_Object_Attr;

   procedure Encode_Dir_Entry
     (Item : Backend_Dir_Entry;
      Buf  : out Dir_Entry_Bytes_Array)
   is
   begin
      Buf := [others => 0];
      Put_LE64 (Buf, 0,  Unsigned_64 (Item.Object_ID));
      Put_LE64 (Buf, 8,  Item.Next_Cursor);
      Put_LE64 (Buf, 16, Item.Size_Bytes);
      Put_LE64 (Buf, 24, Item.Modified_Sec);
      Put_LE64 (Buf, 32, Item.Changed_Sec);
      Put_LE64 (Buf, 40, Item.Accessed_Sec);
      Put_LE32 (Buf, 48, Item.Mode);
      Put_LE32 (Buf, 52, Item.Nlink);
      Put_LE32 (Buf, 56, Item.Uid);
      Put_LE32 (Buf, 60, Item.Gid);
      Buf (64) := Item.Kind;
      Buf (65) := Item.Has_Stat;
      Put_LE16 (Buf, 66, Unsigned_16 (Item.Name_Len));
      for I in 1 .. Item.Name_Len loop
         Buf (68 + I - 1) := Item.Name (I);
      end loop;
   end Encode_Dir_Entry;

   procedure Decode_Dir_Entry
     (Buf   : Dir_Entry_Bytes_Array;
      Item  : out Backend_Dir_Entry;
      Valid : out Boolean)
   is
      Raw_Len : constant Unsigned_16 := Get_LE16 (Buf, 66);
   begin
      Item := (others => <>);
      Valid := False;
      if Raw_Len > Unsigned_16 (Max_Name_Bytes) then
         return;
      end if;
      Item :=
        (Object_ID    => Volume_Object_ID (Get_LE64 (Buf, 0)),
         Next_Cursor  => Get_LE64 (Buf, 8),
         Size_Bytes   => Get_LE64 (Buf, 16),
         Modified_Sec => Get_LE64 (Buf, 24),
         Changed_Sec  => Get_LE64 (Buf, 32),
         Accessed_Sec => Get_LE64 (Buf, 40),
         Mode         => Get_LE32 (Buf, 48),
         Nlink        => Get_LE32 (Buf, 52),
         Uid          => Get_LE32 (Buf, 56),
         Gid          => Get_LE32 (Buf, 60),
         Kind         => Buf (64),
         Has_Stat     => Buf (65),
         Name_Len     => Natural (Raw_Len),
         Name         => [others => 0]);
      for I in 1 .. Item.Name_Len loop
         Item.Name (I) := Buf (68 + I - 1);
      end loop;
      Valid := Item.Name_Len > 0;
   end Decode_Dir_Entry;

end CuBit.Volume_Backend_Protocol;
