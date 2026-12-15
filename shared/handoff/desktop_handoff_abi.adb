------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK implementation of Desktop_Handoff_ABI wire codecs and window
--  tree/Z-order/focus consistency verification (HOTSWAP-001.4).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Handoff_ABI with SPARK_Mode is

   procedure Encode_Display_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Display_Meta)
   is
   begin
      SHA.Write_LE64 (Buf, Off, Meta.Next_Surface_Id);
      SHA.Write_LE64 (Buf, Off + 8, Meta.Focus_Surface_Id);
      SHA.Write_LE64 (Buf, Off + 16, Meta.Shell_Surface_Id);
      SHA.Write_LE32 (Buf, Off + 24, Meta.Screen_Width);
      SHA.Write_LE32 (Buf, Off + 28, Meta.Screen_Height);
      SHA.Write_LE32 (Buf, Off + 32, Meta.Pointer_X);
      SHA.Write_LE32 (Buf, Off + 36, Meta.Pointer_Y);
      SHA.Write_LE32 (Buf, Off + 40, Meta.Window_Count);
      SHA.Write_LE32 (Buf, Off + 44, Meta.ZOrder_Count);
      SHA.Write_LE32 (Buf, Off + 48, Meta.Security_Flags);
      SHA.Write_LE16 (Buf, Off + 52, Meta.Scale_Percent);
      Buf (Off + 54) := Meta.Theme_Mode;
      for I in 55 .. 63 loop
         Buf (Off + I) := 0;
      end loop;
   end Encode_Display_Meta;

   procedure Decode_Display_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Display_Meta;
      OK   : out Boolean)
   is
      Next_Id  : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off);
      Focus_Id : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
      Shell_Id : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 16);
      Scr_W    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 24);
      Scr_H    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 28);
      Ptr_X    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 32);
      Ptr_Y    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 36);
      Win_Cnt  : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 40);
      Z_Cnt    : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 44);
      Sec_Flg  : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 48);
      Scale    : constant Unsigned_16 := SHA.Read_LE16 (Buf, Off + 52);
      Theme    : constant Unsigned_8  := Buf (Off + 54);
   begin
      Meta := (others => <>);
      if Next_Id = 0
        or else Scr_W not in 1 .. Max_Screen_Dim
        or else Scr_H not in 1 .. Max_Screen_Dim
        or else Scale not in 50 .. 400
        or else Theme > 1
        or else Win_Cnt > Max_Windows
        or else Z_Cnt > Win_Cnt
      then
         OK := False;
         return;
      end if;

      for I in 55 .. 63 loop
         if Buf (Off + I) /= 0 then
            OK := False;
            return;
         end if;
      end loop;

      Meta :=
        (Next_Surface_Id  => Next_Id,
         Focus_Surface_Id => Focus_Id,
         Shell_Surface_Id => Shell_Id,
         Screen_Width     => Scr_W,
         Screen_Height    => Scr_H,
         Scale_Percent    => Scale,
         Theme_Mode       => Theme,
         Pointer_X        => Ptr_X,
         Pointer_Y        => Ptr_Y,
         Window_Count     => Win_Cnt,
         ZOrder_Count     => Z_Cnt,
         Security_Flags   => Sec_Flg);
      OK := True;
   end Decode_Display_Meta;

   procedure Encode_Window_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Window_Record)
   is
   begin
      SHA.Write_LE64 (Buf, Off, Item.Surface_Id);
      SHA.Write_LE64 (Buf, Off + 8, Item.Owner_PID);
      SHA.Write_LE64 (Buf, Off + 16, Item.Owner_Domain);
      SHA.Write_LE64 (Buf, Off + 24, Item.Window_Flags);
      SHA.Write_LE64 (Buf, Off + 32, Item.Serial);
      SHA.Write_LE64 (Buf, Off + 40, Item.Task_Order);
      SHA.Write_LE32 (Buf, Off + 48, Item.X);
      SHA.Write_LE32 (Buf, Off + 52, Item.Y);
      SHA.Write_LE32 (Buf, Off + 56, Item.W);
      SHA.Write_LE32 (Buf, Off + 60, Item.H);
      SHA.Write_LE32 (Buf, Off + 64, Item.Restore_X);
      SHA.Write_LE32 (Buf, Off + 68, Item.Restore_Y);
      SHA.Write_LE32 (Buf, Off + 72, Item.Restore_W);
      SHA.Write_LE32 (Buf, Off + 76, Item.Restore_H);
      SHA.Write_LE32 (Buf, Off + 80, Item.Min_W);
      SHA.Write_LE32 (Buf, Off + 84, Item.Min_H);
      SHA.Write_LE32 (Buf, Off + 88, Item.Max_W);
      SHA.Write_LE32 (Buf, Off + 92, Item.Max_H);
      SHA.Write_LE32 (Buf, Off + 96, Item.State_Flags);
      SHA.Write_LE32 (Buf, Off + 100, Item.Buffer_W);
      SHA.Write_LE32 (Buf, Off + 104, Item.Buffer_H);
      SHA.Write_LE32 (Buf, Off + 108, Item.Buffer_Pitch);
      SHA.Write_LE32 (Buf, Off + 112, Item.Buffer_Format);
      Buf (Off + 116) := Item.App_Kind;
      Buf (Off + 117) := Unsigned_8 (Item.Title_Length);
      Buf (Off + 118) := Unsigned_8 (Item.Identity_Length);
      for I in 119 .. 127 loop
         Buf (Off + I) := 0;
      end loop;
      for I in 1 .. Max_Title_Bytes loop
         if I <= Item.Title_Length then
            Buf (Off + 128 + (I - 1)) := Character'Pos (Item.Title (I));
         else
            Buf (Off + 128 + (I - 1)) := 0;
         end if;
      end loop;
      for I in 1 .. Max_Identity_Bytes loop
         if I <= Item.Identity_Length then
            Buf (Off + 256 + (I - 1)) := Character'Pos (Item.App_Identity (I));
         else
            Buf (Off + 256 + (I - 1)) := 0;
         end if;
      end loop;
   end Encode_Window_Record;

   procedure Decode_Window_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Window_Record;
      OK   : out Boolean)
   is
      Sid       : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off);
      Owner     : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
      Domain    : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 16);
      W_Flags   : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 24);
      Serial    : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 32);
      Task_Ord  : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 40);
      X         : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 48);
      Y         : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 52);
      W         : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 56);
      H         : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 60);
      RX        : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 64);
      RY        : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 68);
      RW        : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 72);
      RH        : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 76);
      Min_W     : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 80);
      Min_H     : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 84);
      Max_W     : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 88);
      Max_H     : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 92);
      St_Flags  : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 96);
      Buf_W     : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 100);
      Buf_H     : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 104);
      Buf_Pitch : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 108);
      Buf_Fmt   : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off + 112);
      Kind      : constant Unsigned_8  := Buf (Off + 116);
      Title_Len : constant Unsigned_8  := Buf (Off + 117);
      Id_Len    : constant Unsigned_8  := Buf (Off + 118);
      Title_Buf : String (1 .. Max_Title_Bytes)    := [others => ' '];
      Id_Buf    : String (1 .. Max_Identity_Bytes) := [others => ' '];
   begin
      Item := (others => <>);
      if Sid = 0
        or else W > Max_Screen_Dim
        or else H > Max_Screen_Dim
        or else Buf_W > Max_Screen_Dim
        or else Buf_H > Max_Screen_Dim
        or else Title_Len > Max_Title_Bytes
        or else Id_Len > Max_Identity_Bytes
      then
         OK := False;
         return;
      end if;

      for I in 1 .. Natural (Title_Len) loop
         declare
            B : constant Unsigned_8 := Buf (Off + 128 + (I - 1));
         begin
            if B < 32 or else B > 126 then
               OK := False;
               return;
            end if;
            Title_Buf (I) := Character'Val (B);
         end;
      end loop;

      for I in 1 .. Natural (Id_Len) loop
         declare
            B : constant Unsigned_8 := Buf (Off + 256 + (I - 1));
         begin
            if B < 32 or else B > 126 then
               OK := False;
               return;
            end if;
            Id_Buf (I) := Character'Val (B);
         end;
      end loop;

      Item :=
        (Surface_Id      => Sid,
         Owner_PID       => Owner,
         Owner_Domain    => Domain,
         X               => X,
         Y               => Y,
         W               => W,
         H               => H,
         Restore_X       => RX,
         Restore_Y       => RY,
         Restore_W       => RW,
         Restore_H       => RH,
         Min_W           => Min_W,
         Min_H           => Min_H,
         Max_W           => Max_W,
         Max_H           => Max_H,
         State_Flags     => St_Flags,
         Window_Flags    => W_Flags,
         Serial          => Serial,
         Task_Order      => Task_Ord,
         Buffer_W        => Buf_W,
         Buffer_H        => Buf_H,
         Buffer_Pitch    => Buf_Pitch,
         Buffer_Format   => Buf_Fmt,
         App_Kind        => Kind,
         Title_Length    => Natural (Title_Len),
         Title           => Title_Buf,
         Identity_Length => Natural (Id_Len),
         App_Identity    => Id_Buf);
      OK := True;
   end Decode_Window_Record;

   function Window_Tree_Consistent
     (Meta    : Display_Meta;
      Windows : Window_Array;
      ZOrder  : ZOrder_Array) return Boolean
   is
      Found_Focus : Boolean := (Meta.Focus_Surface_Id = 0);
      Found_Z     : Boolean;
   begin
      for I in Windows'Range loop
         if Windows (I).Surface_Id = 0
           or else Windows (I).Surface_Id >= Meta.Next_Surface_Id
         then
            return False;
         end if;
         if Meta.Focus_Surface_Id /= 0
           and then Windows (I).Surface_Id = Meta.Focus_Surface_Id
           and then (Windows (I).State_Flags and Win_Flag_Minimized) = 0
         then
            Found_Focus := True;
         end if;
         for J in Windows'Range loop
            if I /= J and then Windows (I).Surface_Id = Windows (J).Surface_Id then
               return False;
            end if;
            pragma Loop_Invariant
              (for all K in Windows'First .. J =>
                 (if I /= K then Windows (I).Surface_Id /= Windows (K).Surface_Id));
         end loop;
         pragma Loop_Invariant
           (Found_Focus =
              (Meta.Focus_Surface_Id = 0
               or else (for some P in Windows'First .. I =>
                          Windows (P).Surface_Id = Meta.Focus_Surface_Id
                          and then (Windows (P).State_Flags and Win_Flag_Minimized) = 0)));
         pragma Loop_Invariant
           (for all A in Windows'First .. I =>
              Windows (A).Surface_Id >= 1
              and then Windows (A).Surface_Id < Meta.Next_Surface_Id
              and then (for all B in Windows'Range =>
                          (if A /= B then Windows (A).Surface_Id /= Windows (B).Surface_Id)));
      end loop;

      if not Found_Focus then
         return False;
      end if;

      for A in ZOrder'Range loop
         Found_Z := False;
         for W in Windows'Range loop
            if Windows (W).Surface_Id = ZOrder (A) then
               Found_Z := True;
               exit;
            end if;
            pragma Loop_Invariant
              (not Found_Z
               and then (for all W2 in Windows'First .. W =>
                           Windows (W2).Surface_Id /= ZOrder (A)));
         end loop;
         if not Found_Z then
            return False;
         end if;
         for B in ZOrder'Range loop
            if A /= B and then ZOrder (A) = ZOrder (B) then
               return False;
            end if;
            pragma Loop_Invariant
              (for all B2 in ZOrder'First .. B =>
                 (if A /= B2 then ZOrder (A) /= ZOrder (B2)));
         end loop;
         pragma Loop_Invariant
           (for all P in ZOrder'First .. A =>
              Window_Exists (Windows, ZOrder (P))
              and then (for all Q in ZOrder'Range =>
                          (if P /= Q then ZOrder (P) /= ZOrder (Q))));
      end loop;

      return True;
   end Window_Tree_Consistent;

end Desktop_Handoff_ABI;
