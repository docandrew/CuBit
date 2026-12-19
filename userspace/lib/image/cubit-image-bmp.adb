------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded Windows BMP decoder (8-bit indexed, 24-bit BGR, 32-bit BGRA,
--  bottom-up and top-down).
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Image.BMP is
   function Read_LE16 (Data : Byte_Array; Pos : Positive) return Unsigned_16 is
     (Unsigned_16 (Data (Pos)) or Shift_Left (Unsigned_16 (Data (Pos + 1)), 8));

   function Read_LE32 (Data : Byte_Array; Pos : Positive) return Unsigned_32 is
     (Unsigned_32 (Data (Pos))
      or Shift_Left (Unsigned_32 (Data (Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Data (Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Data (Pos + 3)), 24));

   function Read_LE32_Signed (Data : Byte_Array; Pos : Positive) return Integer_32 is
      U : constant Unsigned_32 := Read_LE32 (Data, Pos);
   begin
      if U >= 16#8000_0000# then
         return -Integer_32 ((not U) + 1);
      else
         return Integer_32 (U);
      end if;
   end Read_LE32_Signed;

   procedure Inspect (Data : Byte_Array; Info : out Image_Info) is
      F : constant Positive := Data'First;
   begin
      Info := (Format => Fmt_BMP, others => <>);
      if Data'Length < 54 then
         Info.Status := Truncated;
         return;
      end if;
      if Data (F) /= 16#42# or else Data (F + 1) /= 16#4D# then
         Info.Status := Unknown_Format;
         return;
      end if;
      declare
         DIB_Size : constant Unsigned_32 := Read_LE32 (Data, F + 14);
         Raw_W    : constant Integer_32  := Read_LE32_Signed (Data, F + 18);
         Raw_H    : constant Integer_32  := Read_LE32_Signed (Data, F + 22);
         Planes   : constant Unsigned_16 := Read_LE16 (Data, F + 26);
         BPP      : constant Unsigned_16 := Read_LE16 (Data, F + 28);
         Comp     : constant Unsigned_32 := Read_LE32 (Data, F + 30);
         Abs_H    : Unsigned_64;
      begin
         if DIB_Size < 40 or else Planes /= 1 or else Raw_W <= 0 or else Raw_H = 0 then
            Info.Status := Corrupt_Data;
            return;
         end if;
         if Comp /= 0 and then not (Comp = 3 and then BPP = 32) then
            Info.Status := Unsupported_Feature;
            return;
         end if;
         if BPP not in 8 | 24 | 32 then
            Info.Status := Unsupported_Feature;
            return;
         end if;
         Abs_H := (if Raw_H < 0 then Unsigned_64 (-Integer_64 (Raw_H))
                   else Unsigned_64 (Raw_H));
         if Unsigned_64 (Raw_W) > Unsigned_64 (Max_Side)
           or else Abs_H > Unsigned_64 (Max_Side)
           or else Unsigned_64 (Raw_W) * Abs_H > Unsigned_64 (Max_Pixels)
         then
            Info.Status := Too_Large;
            return;
         end if;
         Info.Width := Natural (Raw_W);
         Info.Height := Natural (Abs_H);
         Info.Bits_Per_Pixel := Natural (BPP);
         Info.Has_Alpha := (BPP = 32);
         Info.Status := OK;
      end;
   end Inspect;

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info)
   is
      F        : constant Positive := Data'First;
      Pix_Off  : Unsigned_32;
      DIB_Size : Unsigned_32;
      Raw_H    : Integer_32;
      BPP      : Unsigned_16;
      Top_Down : Boolean;
      Stride   : Natural;
      Palette  : array (0 .. 255) of Unsigned_32 := [others => 16#FF00_0000#];
   begin
      Inspect (Data, Info);
      if Info.Status /= OK then
         return;
      end if;
      if Pixels'Length < Info.Width * Info.Height then
         Info.Status := Buffer_Too_Small;
         return;
      end if;

      Pix_Off  := Read_LE32 (Data, F + 10);
      DIB_Size := Read_LE32 (Data, F + 14);
      Raw_H    := Read_LE32_Signed (Data, F + 22);
      BPP      := Read_LE16 (Data, F + 28);
      Top_Down := (Raw_H < 0);
      Stride   := ((Info.Width * Natural (BPP) + 31) / 32) * 4;

      if Unsigned_64 (Pix_Off) + Unsigned_64 (Stride) * Unsigned_64 (Info.Height)
         > Unsigned_64 (Data'Length)
      then
         Info.Status := Truncated;
         return;
      end if;

      if BPP = 8 then
         declare
            Pal_Off : constant Unsigned_64 := 14 + Unsigned_64 (DIB_Size);
         begin
            for I in 0 .. 255 loop
               exit when Pal_Off + Unsigned_64 (I) * 4 + 3 >= Unsigned_64 (Data'Length);
               declare
                  O : constant Positive := F + Natural (Pal_Off) + I * 4;
               begin
                  Palette (I) :=
                    16#FF00_0000#
                    or Shift_Left (Unsigned_32 (Data (O + 2)), 16)
                    or Shift_Left (Unsigned_32 (Data (O + 1)), 8)
                    or Unsigned_32 (Data (O));
               end;
            end loop;
         end;
      end if;

      for Row in 0 .. Info.Height - 1 loop
         declare
            DY  : constant Natural := (if Top_Down then Row else Info.Height - 1 - Row);
            DF  : constant Natural := Pixels'First + DY * Info.Width;
            Src : constant Positive := F + Natural (Pix_Off) + Row * Stride;
         begin
            case BPP is
               when 8 =>
                  for X in 0 .. Info.Width - 1 loop
                     Pixels (DF + X) := Palette (Natural (Data (Src + X)));
                  end loop;
               when 24 =>
                  for X in 0 .. Info.Width - 1 loop
                     declare
                        O : constant Positive := Src + X * 3;
                     begin
                        Pixels (DF + X) :=
                          16#FF00_0000#
                          or Shift_Left (Unsigned_32 (Data (O + 2)), 16)
                          or Shift_Left (Unsigned_32 (Data (O + 1)), 8)
                          or Unsigned_32 (Data (O));
                     end;
                  end loop;
               when 32 =>
                  for X in 0 .. Info.Width - 1 loop
                     declare
                        O : constant Positive := Src + X * 4;
                        A : constant Unsigned_8 := Data (O + 3);
                     begin
                        Pixels (DF + X) :=
                          Shift_Left (Unsigned_32 (if A = 0 then 255 else A), 24)
                          or Shift_Left (Unsigned_32 (Data (O + 2)), 16)
                          or Shift_Left (Unsigned_32 (Data (O + 1)), 8)
                          or Unsigned_32 (Data (O));
                     end;
                  end loop;
               when others =>
                  null;
            end case;
         end;
      end loop;
      Info.Status := OK;
   end Decode;
end CuBit.Image.BMP;
