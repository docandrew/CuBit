------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded Baseline JPEG (SOF0) decoder and TIFF/EXIF APP1 metadata parser.
--  Pure integer 8x8 separable IDCT, supports Grayscale and YCbCr 4:4:4 /
--  4:2:2 / 4:2:0 with restart markers, plus safe EXIF IFD0 & ExifIFD parsing.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Image.JPEG is
   function Read_BE16 (Data : Byte_Array; Pos : Positive) return Unsigned_16 is
     (Shift_Left (Unsigned_16 (Data (Pos)), 8) or Unsigned_16 (Data (Pos + 1)));

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   ----------------------------------------------------------------------------
   --  Bounded EXIF APP1 (TIFF IFD0 + ExifIFD) Parser
   ----------------------------------------------------------------------------
   procedure Parse_EXIF
     (Data  : Byte_Array;
      First : Positive;
      Last  : Positive;
      Meta  : in out EXIF_Metadata)
   is
      Len : constant Natural := (if Last >= First then Last - First + 1 else 0);
      Little_Endian : Boolean := False;
      Tiff_Base     : Positive;

      function In_Tiff (Off : Unsigned_32; Size : Natural) return Boolean is
        (Unsigned_64 (Tiff_Base) + Unsigned_64 (Off) + Unsigned_64 (Size)
         <= Unsigned_64 (Last) + 1);

      function T16 (Off : Unsigned_32) return Unsigned_16 is
         P : constant Positive := Tiff_Base + Natural (Off);
      begin
         if Little_Endian then
            return Unsigned_16 (Data (P)) or Shift_Left (Unsigned_16 (Data (P + 1)), 8);
         else
            return Shift_Left (Unsigned_16 (Data (P)), 8) or Unsigned_16 (Data (P + 1));
         end if;
      end T16;

      function T32 (Off : Unsigned_32) return Unsigned_32 is
         P : constant Positive := Tiff_Base + Natural (Off);
      begin
         if Little_Endian then
            return Unsigned_32 (Data (P))
              or Shift_Left (Unsigned_32 (Data (P + 1)), 8)
              or Shift_Left (Unsigned_32 (Data (P + 2)), 16)
              or Shift_Left (Unsigned_32 (Data (P + 3)), 24);
         else
            return Shift_Left (Unsigned_32 (Data (P)), 24)
              or Shift_Left (Unsigned_32 (Data (P + 1)), 16)
              or Shift_Left (Unsigned_32 (Data (P + 2)), 8)
              or Unsigned_32 (Data (P + 3));
         end if;
      end T32;

      function Read_ASCII (Val_Off : Unsigned_32; Count : Unsigned_32; Inline_Off : Unsigned_32) return String is
         Src_Off : constant Unsigned_32 := (if Count <= 4 then Inline_Off else Val_Off);
         Take    : constant Natural := Natural (Unsigned_32'Min (64, Count));
         Buf     : String (1 .. 64) := [others => ' '];
         L       : Natural := 0;
      begin
         if Take = 0 or else not In_Tiff (Src_Off, Take) then
            return "";
         end if;
         for I in 0 .. Take - 1 loop
            declare
               B : constant Unsigned_8 := Data (Tiff_Base + Natural (Src_Off) + I);
            begin
               exit when B = 0;
               if B >= 32 and then B <= 126 then
                  L := L + 1;
                  Buf (L) := Character'Val (B);
               end if;
            end;
         end loop;
         while L > 0 and then Buf (L) = ' ' loop
            L := L - 1;
         end loop;
         return Buf (1 .. L);
      end Read_ASCII;

      procedure Read_IFD (IFD_Off : Unsigned_32; Is_Exif_Sub : Boolean) is
         Count : Unsigned_16;
         Exif_Sub_Off : Unsigned_32 := 0;
      begin
         if not In_Tiff (IFD_Off, 2) then
            return;
         end if;
         Count := T16 (IFD_Off);
         if Count > 128 then
            Count := 128;
         end if;
         for E in 0 .. Natural (Count) - 1 loop
            declare
               Step_Off : constant Unsigned_64 :=
                 Unsigned_64 (IFD_Off) + 2 + Unsigned_64 (E) * 12;
            begin
               exit when Step_Off > Unsigned_64 (Unsigned_32'Last);
               declare
                  EOff : constant Unsigned_32 := Unsigned_32 (Step_Off);
               begin
                  exit when not In_Tiff (EOff, 12);
                  declare
                     Tag  : constant Unsigned_16 := T16 (EOff);
                     Typ  : constant Unsigned_16 := T16 (EOff + 2);
                     Cnt  : constant Unsigned_32 := T32 (EOff + 4);
                     VOff : constant Unsigned_32 := T32 (EOff + 8);
                  begin
                     if not Is_Exif_Sub then
                        case Tag is
                           when 16#010F# => -- Make
                              if Typ = 2 then
                                 Set_Text (Meta.Camera_Make, Read_ASCII (VOff, Cnt, EOff + 8));
                              end if;
                           when 16#0110# => -- Model
                              if Typ = 2 then
                                 Set_Text (Meta.Camera_Model, Read_ASCII (VOff, Cnt, EOff + 8));
                              end if;
                           when 16#0112# => -- Orientation
                              if Typ = 3 then
                                 declare
                                    Ori : constant Unsigned_16 := T16 (EOff + 8);
                                 begin
                                    if Ori in 1 .. 8 then
                                       Meta.Orientation := Positive (Ori);
                                    end if;
                                 end;
                              end if;
                           when 16#0132# => -- DateTime
                              if Typ = 2 and then Meta.Date_Taken.Len = 0 then
                                 Set_Text (Meta.Date_Taken, Read_ASCII (VOff, Cnt, EOff + 8));
                              end if;
                           when 16#8769# => -- ExifIFD pointer
                              Exif_Sub_Off := VOff;
                           when others =>
                              null;
                        end case;
                     else
                        case Tag is
                           when 16#829A# => -- ExposureTime (RATIONAL / SRATIONAL)
                              if Typ in 5 | 10 and then In_Tiff (VOff, 8) then
                                 declare
                                    Num : constant Unsigned_32 := T32 (VOff);
                                    Den : constant Unsigned_32 := T32 (VOff + 4);
                                 begin
                                    if Num > 0 and then Den > 0 then
                                       if Num < Den then
                                          declare
                                             Ratio : constant Unsigned_32 :=
                                               Unsigned_32'Min (Unsigned_32 (Natural'Last), Den / Num);
                                          begin
                                             Set_Text (Meta.Exposure, "1/" & Trim_Nat (Natural (Ratio)) & " s");
                                          end;
                                       else
                                          declare
                                             Ratio : constant Unsigned_32 :=
                                               Unsigned_32'Min (Unsigned_32 (Natural'Last), Num / Den);
                                          begin
                                             Set_Text (Meta.Exposure, Trim_Nat (Natural (Ratio)) & " s");
                                          end;
                                       end if;
                                    end if;
                                 end;
                              end if;
                           when 16#829D# => -- FNumber (RATIONAL / SRATIONAL)
                              if Typ in 5 | 10 and then In_Tiff (VOff, 8) then
                                 declare
                                    Num : constant Unsigned_32 := T32 (VOff);
                                    Den : constant Unsigned_32 := T32 (VOff + 4);
                                 begin
                                    if Den > 0 then
                                       declare
                                          Raw_T  : constant Unsigned_64 :=
                                            (Unsigned_64 (Num) * 10) / Unsigned_64 (Den);
                                          Tenths : constant Natural :=
                                            Natural (Unsigned_64'Min (Unsigned_64 (Natural'Last), Raw_T));
                                       begin
                                          Set_Text (Meta.Aperture,
                                                    "f/" & Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10));
                                       end;
                                    end if;
                                 end;
                              end if;
                           when 16#8827# => -- ISO (SHORT or LONG)
                              if Typ = 3 then
                                 Meta.ISO_Speed := Natural (T16 (EOff + 8));
                              elsif Typ = 4 then
                                 Meta.ISO_Speed := Natural (Unsigned_32'Min (1_000_000, VOff));
                              end if;
                           when 16#9003# => -- DateTimeOriginal
                              if Typ = 2 then
                                 Set_Text (Meta.Date_Taken, Read_ASCII (VOff, Cnt, EOff + 8));
                              end if;
                           when 16#920A# => -- FocalLength (RATIONAL / SRATIONAL)
                              if Typ in 5 | 10 and then In_Tiff (VOff, 8) then
                                 declare
                                    Num : constant Unsigned_32 := T32 (VOff);
                                    Den : constant Unsigned_32 := T32 (VOff + 4);
                                 begin
                                    if Den > 0 then
                                       Meta.Focal_MM :=
                                         Natural (Unsigned_32'Min (Unsigned_32 (Natural'Last), Num / Den));
                                    end if;
                                 end;
                              end if;
                           when 16#A434# => -- LensModel
                              if Typ = 2 then
                                 Set_Text (Meta.Lens_Model, Read_ASCII (VOff, Cnt, EOff + 8));
                              end if;
                           when others =>
                              null;
                        end case;
                     end if;
                  end;
               end;
            end;
         end loop;

         if not Is_Exif_Sub and then Exif_Sub_Off /= 0 then
            Read_IFD (Exif_Sub_Off, Is_Exif_Sub => True);
         end if;
      end Read_IFD;
   begin
      if Len < 14 then
         return;
      end if;
      --  "Exif\0\0"
      if Data (First) /= Character'Pos ('E')
        or else Data (First + 1) /= Character'Pos ('x')
        or else Data (First + 2) /= Character'Pos ('i')
        or else Data (First + 3) /= Character'Pos ('f')
        or else Data (First + 4) /= 0
        or else Data (First + 5) /= 0
      then
         return;
      end if;
      Tiff_Base := First + 6;
      if not In_Tiff (0, 8) then
         return;
      end if;
      if Data (Tiff_Base) = Character'Pos ('I') and then Data (Tiff_Base + 1) = Character'Pos ('I') then
         Little_Endian := True;
      elsif Data (Tiff_Base) = Character'Pos ('M') and then Data (Tiff_Base + 1) = Character'Pos ('M') then
         Little_Endian := False;
      else
         return;
      end if;
      if T16 (2) /= 42 then
         return;
      end if;
      Meta.Has_EXIF := True;
      Read_IFD (T32 (4), Is_Exif_Sub => False);
   end Parse_EXIF;

   ----------------------------------------------------------------------------
   --  Inspect (SOF0 dimensions + EXIF APP1 without entropy decode)
   ----------------------------------------------------------------------------
   procedure Inspect (Data : Byte_Array; Info : out Image_Info) is
      Pos : Positive := Data'First;
      Saw_SOF : Boolean := False;
   begin
      Info := (Format => Fmt_JPEG, others => <>);
      if Data'Length < 4 then
         Info.Status := Truncated;
         return;
      end if;
      if Data (Pos) /= 16#FF# or else Data (Pos + 1) /= 16#D8# then
         Info.Status := Unknown_Format;
         return;
      end if;
      Pos := Pos + 2;

      while Pos + 1 <= Data'Last loop
         --  Skip fill 0xFF bytes
         while Pos <= Data'Last and then Data (Pos) /= 16#FF# loop
            Pos := Pos + 1;
         end loop;
         while Pos <= Data'Last and then Data (Pos) = 16#FF# loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Data'Last;

         declare
            Marker : constant Unsigned_8 := Data (Pos);
         begin
            Pos := Pos + 1;
            exit when Marker = 16#D9# or else Marker = 16#DA#; -- EOI or SOS
            if Marker in 16#D0# .. 16#D7# or else Marker = 16#01# then
               null; -- standalone marker
            else
               exit when Pos + 1 > Data'Last;
               declare
                  Seg_Len : constant Natural := Natural (Read_BE16 (Data, Pos));
               begin
                  if Seg_Len < 2 or else Pos + Seg_Len - 1 > Data'Last then
                     Info.Status := Truncated;
                     return;
                  end if;
                  if Marker = 16#E1# and then Seg_Len > 8 then
                     Parse_EXIF (Data, Pos + 2, Pos + Seg_Len - 1, Info.EXIF);
                  elsif Marker = 16#C0# then -- SOF0 Baseline DCT
                     if Seg_Len < 8 then
                        Info.Status := Corrupt_Data; return;
                     end if;
                     declare
                        Prec : constant Unsigned_8 := Data (Pos + 2);
                        H    : constant Natural := Natural (Read_BE16 (Data, Pos + 3));
                        W    : constant Natural := Natural (Read_BE16 (Data, Pos + 5));
                        NComp : constant Unsigned_8 := Data (Pos + 7);
                     begin
                        if Prec /= 8 or else W = 0 or else H = 0 or else NComp not in 1 | 3 then
                           Info.Status := Unsupported_Feature;
                           return;
                        end if;
                        if W > Max_Side or else H > Max_Side
                          or else Unsigned_64 (W) * Unsigned_64 (H) > Unsigned_64 (Max_Pixels)
                        then
                           Info.Status := Too_Large;
                           return;
                        end if;
                        Info.Width := W;
                        Info.Height := H;
                        Info.Bits_Per_Pixel := Natural (NComp) * 8;
                        Info.Has_Alpha := False;
                        Saw_SOF := True;
                     end;
                  elsif Marker = 16#C2# then
                     Info.Status := Unsupported_Feature;
                     return;
                  end if;
                  Pos := Pos + Seg_Len;
               end;
            end if;
         end;
      end loop;

      if Saw_SOF then
         Info.Status := OK;
      else
         Info.Status := Corrupt_Data;
      end if;
   end Inspect;

   ----------------------------------------------------------------------------
   --  Baseline JPEG (SOF0) Entropy + Integer 8x8 Separable IDCT Decoder
   ----------------------------------------------------------------------------
   ZigZag : constant array (0 .. 63) of Natural :=
     [0,  1,  8, 16,  9,  2,  3, 10,
      17, 24, 32, 25, 18, 11,  4,  5,
      12, 19, 26, 33, 40, 48, 41, 34,
      27, 20, 13,  6,  7, 14, 21, 28,
      35, 42, 49, 56, 57, 50, 43, 36,
      29, 22, 15, 23, 30, 37, 44, 51,
      58, 59, 52, 45, 38, 31, 39, 46,
      53, 60, 61, 54, 47, 55, 62, 63];

   --  Cosine table C(k, n) = round(alpha(k) * cos((2*n+1)*k*pi/16) * 2048)
   --  where alpha(0) = 1/sqrt(2), alpha(k>0) = 1, divided by 2 for 1D IDCT norm.
   --  Exact scaled basis: Basis(k, n) = round((alpha(k)/2) * cos((2n+1)*k*pi/16) * 4096).
   IDCT_Basis : constant array (0 .. 7, 0 .. 7) of Integer :=
     [0 => [ 1448,  1448,  1448,  1448,  1448,  1448,  1448,  1448],
      1 => [ 2009,  1703,  1138,   400,  -400, -1138, -1703, -2009],
      2 => [ 1892,   784,  -784, -1892, -1892,  -784,   784,  1892],
      3 => [ 1703,  -400, -2009, -1138,  1138,  2009,   400, -1703],
      4 => [ 1448, -1448, -1448,  1448,  1448, -1448, -1448,  1448],
      5 => [ 1138, -2009,   400,  1703, -1703,  -400,  2009, -1138],
      6 => [  784, -1892,  1892,  -784,  -784,  1892, -1892,   784],
      7 => [  400, -1138,  1703, -2009,  2009, -1703,  1138,  -400]];

   type Block_64 is array (0 .. 63) of Integer;

   function Clamp_Byte (V : Integer) return Unsigned_8 is
     (if V <= 0 then 0 elsif V >= 255 then 255 else Unsigned_8 (V));

   procedure IDCT_8x8 (Coef : Block_64; Out_Px : out Block_64) is
      Tmp : Block_64 := [others => 0];
   begin
      --  1D IDCT along rows
      for R in 0 .. 7 loop
         declare
            Base : constant Natural := R * 8;
         begin
            for X in 0 .. 7 loop
               declare
                  Sum : Integer := 0;
               begin
                  for K in 0 .. 7 loop
                     if Coef (Base + K) /= 0 then
                        Sum := Sum + Coef (Base + K) * IDCT_Basis (K, X);
                     end if;
                  end loop;
                  Tmp (Base + X) := (Sum + 2048) / 4096;
               end;
            end loop;
         end;
      end loop;

      --  1D IDCT along columns + level shift (+128) & clamp [0..255]
      for X in 0 .. 7 loop
         for Y in 0 .. 7 loop
            declare
               Sum : Integer := 0;
            begin
               for K in 0 .. 7 loop
                  Sum := Sum + Tmp (K * 8 + X) * IDCT_Basis (K, Y);
               end loop;
               declare
                  V : constant Integer := ((Sum + 2048) / 4096) + 128;
               begin
                  Out_Px (Y * 8 + X) := Integer (Clamp_Byte (V));
               end;
            end;
         end loop;
      end loop;
   end IDCT_8x8;

   type Quant_Table is array (0 .. 63) of Integer;
   type Quant_Tables is array (0 .. 3) of Quant_Table;

   type Huff_Len_Counts is array (1 .. 16) of Natural;
   type Huff_Max_Codes  is array (1 .. 16) of Integer;
   type Huff_Symbols    is array (0 .. 255) of Unsigned_8;

   type Huff_Table is record
      Defined  : Boolean := False;
      Counts   : Huff_Len_Counts := [others => 0];
      Max_Code : Huff_Max_Codes  := [others => -1];
      Val_Ptr  : Huff_Len_Counts := [others => 0];
      Symbols  : Huff_Symbols    := [others => 0];
   end record;
   type Huff_Tables is array (0 .. 3) of Huff_Table;

   type Comp_Spec is record
      Id    : Unsigned_8 := 0;
      H_Fac : Positive range 1 .. 2 := 1;
      V_Fac : Positive range 1 .. 2 := 1;
      Q_Idx : Natural range 0 .. 3 := 0;
      DC_T  : Natural range 0 .. 3 := 0;
      AC_T  : Natural range 0 .. 3 := 0;
      DC_Pred : Integer := 0;
   end record;

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info)
   is
      QTs     : Quant_Tables := [others => [others => 1]];
      DC_Huff : Huff_Tables;
      AC_Huff : Huff_Tables;
      Comps   : array (1 .. 3) of Comp_Spec;
      NComp   : Natural := 0;
      Max_H   : Positive := 1;
      Max_V   : Positive := 1;
      Restart_Int : Natural := 0;

      Pos     : Positive := Data'First;
      SOS_At  : Natural := 0;

      --  Entropy bit reader state
      Bit_Pos : Positive := Data'First;
      Bit_Buf : Unsigned_32 := 0;
      Bit_Cnt : Natural := 0;
      Decode_Err : Boolean := False;

      procedure Ensure_Bits (N : Natural) is
      begin
         while Bit_Cnt < N loop
            if Bit_Pos > Data'Last then
               Bit_Buf := Shift_Left (Bit_Buf, 8);
               Bit_Cnt := Bit_Cnt + 8;
            else
               declare
                  B : constant Unsigned_8 := Data (Bit_Pos);
               begin
                  Bit_Pos := Bit_Pos + 1;
                  if B = 16#FF# then
                     if Bit_Pos <= Data'Last and then Data (Bit_Pos) = 16#00# then
                        Bit_Pos := Bit_Pos + 1; -- unstuff 0xFF 0x00 -> 0xFF
                     elsif Bit_Pos <= Data'Last and then Data (Bit_Pos) in 16#D0# .. 16#D7# then
                        Bit_Pos := Bit_Pos + 1; -- skip restart marker
                        Bit_Buf := Shift_Left (Bit_Buf, 8);
                        Bit_Cnt := Bit_Cnt + 8;
                        goto Continue_Loop;
                     else
                        Bit_Pos := Bit_Pos - 1;
                        Bit_Buf := Shift_Left (Bit_Buf, 8);
                        Bit_Cnt := Bit_Cnt + 8;
                        goto Continue_Loop;
                     end if;
                  end if;
                  Bit_Buf := Shift_Left (Bit_Buf, 8) or Unsigned_32 (B);
                  Bit_Cnt := Bit_Cnt + 8;
               end;
            end if;
            <<Continue_Loop>>
         end loop;
      end Ensure_Bits;

      function Get_Bits (N : Natural) return Integer is
         V : Unsigned_32;
      begin
         if N = 0 then
            return 0;
         end if;
         Ensure_Bits (N);
         Bit_Cnt := Bit_Cnt - N;
         V := Shift_Right (Bit_Buf, Bit_Cnt) and (Shift_Left (1, N) - 1);
         return Integer (V);
      end Get_Bits;

      function Extend_Sign (Val, Bits : Integer) return Integer is
         Vt : constant Integer := Integer (Shift_Left (Unsigned_32'(1), Natural (Bits - 1)));
      begin
         if Val < Vt then
            return Val + ((-1) * Integer (Shift_Left (Unsigned_32'(1), Natural (Bits)))) + 1;
         else
            return Val;
         end if;
      end Extend_Sign;

      function Decode_Symbol (H : Huff_Table) return Unsigned_8 is
         Code : Integer := 0;
      begin
         if not H.Defined then
            Decode_Err := True;
            return 0;
         end if;
         for Len in 1 .. 16 loop
            Code := Code * 2 + Get_Bits (1);
            if H.Counts (Len) > 0 and then Code <= H.Max_Code (Len) then
               declare
                  Idx : constant Integer :=
                    Integer (H.Val_Ptr (Len)) + Code - (H.Max_Code (Len) - Integer (H.Counts (Len)) + 1);
               begin
                  if Idx >= 0 and then Idx <= 255 then
                     return H.Symbols (Idx);
                  else
                     Decode_Err := True;
                     return 0;
                  end if;
               end;
            end if;
         end loop;
         Decode_Err := True;
         return 0;
      end Decode_Symbol;

      procedure Decode_Block
        (C_Idx : Positive;
         Out_B : out Block_64)
      is
         Coef : Block_64 := [others => 0];
         QT   : Quant_Table renames QTs (Comps (C_Idx).Q_Idx);
         Sym  : Unsigned_8;
         Diff : Integer := 0;
         K    : Natural := 1;
      begin
         --  DC coefficient
         Sym := Decode_Symbol (DC_Huff (Comps (C_Idx).DC_T));
         if Decode_Err then
            Out_B := [others => 128];
            return;
         end if;
         declare
            Bits : constant Natural := Natural (Sym and 16#0F#);
         begin
            if Bits > 11 then
               Decode_Err := True;
               Out_B := [others => 128];
               return;
            elsif Bits > 0 then
               Diff := Extend_Sign (Get_Bits (Bits), Integer (Bits));
            end if;
            declare
               Next_DC : constant Integer :=
                 Integer'Max (-32_768, Integer'Min (32_767, Comps (C_Idx).DC_Pred + Diff));
            begin
               Comps (C_Idx).DC_Pred := Next_DC;
               Coef (0) := Next_DC * QT (0);
            end;
         end;

         --  AC coefficients
         while K < 64 loop
            Sym := Decode_Symbol (AC_Huff (Comps (C_Idx).AC_T));
            exit when Decode_Err;
            if Sym = 0 then
               exit; -- EOB
            end if;
            declare
               Run  : constant Natural := Natural (Shift_Right (Sym, 4));
               Size : constant Natural := Natural (Sym and 16#0F#);
            begin
               if Sym = 16#F0# then
                  K := K + 16; -- ZRL
               else
                  K := K + Run;
                  exit when K >= 64;
                  if Size > 0 and then Size <= 11 then
                     declare
                        Val : constant Integer := Extend_Sign (Get_Bits (Size), Integer (Size));
                     begin
                        Coef (ZigZag (K)) := Val * QT (K);
                     end;
                  end if;
                  K := K + 1;
               end if;
            end;
         end loop;

         IDCT_8x8 (Coef, Out_B);
      end Decode_Block;

      procedure Resync_Restart is
      begin
         Bit_Buf := 0;
         Bit_Cnt := 0;
         for C in 1 .. NComp loop
            Comps (C).DC_Pred := 0;
         end loop;
         while Bit_Pos + 1 <= Data'Last loop
            if Data (Bit_Pos) = 16#FF# and then Data (Bit_Pos + 1) in 16#D0# .. 16#D7# then
               Bit_Pos := Bit_Pos + 2;
               exit;
            elsif Data (Bit_Pos) = 16#FF# and then Data (Bit_Pos + 1) = 16#D9# then
               exit;
            end if;
            Bit_Pos := Bit_Pos + 1;
         end loop;
      end Resync_Restart;
   begin
      Inspect (Data, Info);
      if Info.Status /= OK then
         return;
      end if;
      if Pixels'Length < Info.Width * Info.Height then
         Info.Status := Buffer_Too_Small;
         return;
      end if;

      --  Parse markers up to SOS
      Pos := Data'First + 2;
      while Pos + 1 <= Data'Last and then SOS_At = 0 loop
         while Pos <= Data'Last and then Data (Pos) /= 16#FF# loop
            Pos := Pos + 1;
         end loop;
         while Pos <= Data'Last and then Data (Pos) = 16#FF# loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Data'Last;

         declare
            Marker : constant Unsigned_8 := Data (Pos);
         begin
            Pos := Pos + 1;
            exit when Marker = 16#D9#;
            if Marker in 16#D0# .. 16#D7# or else Marker = 16#01# then
               null;
            else
               exit when Pos + 1 > Data'Last;
               declare
                  Seg_Len : constant Natural := Natural (Read_BE16 (Data, Pos));
                  Seg_End : constant Natural := Pos + Seg_Len - 1;
                  P       : Positive := Pos + 2;
               begin
                  if Seg_Len < 2 or else Seg_End > Data'Last then
                     Info.Status := Truncated;
                     return;
                  end if;

                  case Marker is
                     when 16#DB# => -- DQT
                        while P <= Seg_End loop
                           declare
                              PQ   : constant Unsigned_8 := Data (P);
                              Prec : constant Unsigned_8 := Shift_Right (PQ, 4);
                              TId  : constant Natural := Natural (PQ and 16#0F#);
                           begin
                              P := P + 1;
                              if Prec /= 0 or else TId > 3 or else P + 63 > Seg_End then
                                 Info.Status := Unsupported_Feature;
                                 return;
                              end if;
                              for I in 0 .. 63 loop
                                 QTs (TId) (I) := Integer (Data (P + I));
                              end loop;
                              P := P + 64;
                           end;
                        end loop;

                     when 16#C0# => -- SOF0
                        if P + 5 > Seg_End then
                           Info.Status := Truncated;
                           return;
                        end if;
                        NComp := Natural (Data (P + 5));
                        if NComp not in 1 | 3 or else P + 5 + NComp * 3 > Seg_End then
                           Info.Status := Unsupported_Feature;
                           return;
                        end if;
                        P := P + 6;
                        Max_H := 1;
                        Max_V := 1;
                        for C in 1 .. NComp loop
                           declare
                              HV : constant Unsigned_8 := Data (P + 1);
                              HF : constant Natural := Natural (Shift_Right (HV, 4));
                              VF : constant Natural := Natural (HV and 16#0F#);
                              QT : constant Natural := Natural (Data (P + 2));
                           begin
                              if HF not in 1 .. 2 or else VF not in 1 .. 2 or else QT > 3 then
                                 Info.Status := Unsupported_Feature;
                                 return;
                              end if;
                              Comps (C).Id := Data (P);
                              Comps (C).H_Fac := HF;
                              Comps (C).V_Fac := VF;
                              Comps (C).Q_Idx := QT;
                              if HF > Max_H then Max_H := HF; end if;
                              if VF > Max_V then Max_V := VF; end if;
                              P := P + 3;
                           end;
                        end loop;

                     when 16#C4# => -- DHT
                        while P <= Seg_End loop
                           exit when P + 16 > Seg_End;
                           declare
                              TC_TH : constant Unsigned_8 := Data (P);
                              Class : constant Unsigned_8 := Shift_Right (TC_TH, 4);
                              TId   : constant Natural := Natural (TC_TH and 16#0F#);
                              Total : Natural := 0;
                              H     : Huff_Table;
                              Code  : Integer := 0;
                           begin
                              if Class > 1 or else TId > 3 then
                                 Info.Status := Corrupt_Data;
                                 return;
                              end if;
                              P := P + 1;
                              for L in 1 .. 16 loop
                                 H.Counts (L) := Natural (Data (P + L - 1));
                                 Total := Total + H.Counts (L);
                              end loop;
                              P := P + 16;
                              if Total > 256 or else P + Total - 1 > Seg_End then
                                 Info.Status := Corrupt_Data;
                                 return;
                              end if;
                              for I in 0 .. Total - 1 loop
                                 H.Symbols (I) := Data (P + I);
                              end loop;
                              P := P + Total;
                              declare
                                 Ptr : Natural := 0;
                              begin
                                 for L in 1 .. 16 loop
                                    H.Val_Ptr (L) := Ptr;
                                    if H.Counts (L) > 0 then
                                       H.Max_Code (L) := Code + Integer (H.Counts (L)) - 1;
                                       Code := Code + Integer (H.Counts (L));
                                       Ptr := Ptr + H.Counts (L);
                                    else
                                       H.Max_Code (L) := -1;
                                    end if;
                                    Code := Code * 2;
                                 end loop;
                              end;
                              H.Defined := True;
                              if Class = 0 then
                                 DC_Huff (TId) := H;
                              else
                                 AC_Huff (TId) := H;
                              end if;
                           end;
                        end loop;

                     when 16#DD# => -- DRI
                        if Seg_Len >= 4 then
                           Restart_Int := Natural (Read_BE16 (Data, P));
                        end if;

                     when 16#DA# => -- SOS
                        if P > Seg_End then
                           Info.Status := Truncated;
                           return;
                        end if;
                        declare
                           Ns : constant Natural := Natural (Data (P));
                        begin
                           if Ns /= NComp or else P + 1 + Ns * 2 > Seg_End then
                              Info.Status := Unsupported_Feature;
                              return;
                           end if;
                           P := P + 1;
                           for S in 1 .. Ns loop
                              declare
                                 CId : constant Unsigned_8 := Data (P);
                                 TD  : constant Natural := Natural (Shift_Right (Data (P + 1), 4));
                                 TA  : constant Natural := Natural (Data (P + 1) and 16#0F#);
                              begin
                                 for C in 1 .. NComp loop
                                    if Comps (C).Id = CId then
                                       if TD <= 3 and then TA <= 3 then
                                          Comps (C).DC_T := TD;
                                          Comps (C).AC_T := TA;
                                       end if;
                                    end if;
                                 end loop;
                                 P := P + 2;
                              end;
                           end loop;
                           SOS_At := Seg_End + 1;
                        end;

                     when others =>
                        null;
                  end case;

                  Pos := Seg_End + 1;
               end;
            end if;
         end;
      end loop;

      if SOS_At = 0 or else SOS_At > Data'Last or else NComp = 0 then
         Info.Status := Corrupt_Data;
         return;
      end if;

      Bit_Pos := SOS_At;
      declare
         MCU_W    : constant Positive := Max_H * 8;
         MCU_H    : constant Positive := Max_V * 8;
         MCUs_X   : constant Positive := (Info.Width + MCU_W - 1) / MCU_W;
         MCUs_Y   : constant Positive := (Info.Height + MCU_H - 1) / MCU_H;
         MCU_Done : Natural := 0;

         Y_Blocks : array (0 .. 3) of Block_64;
         Cb_Block : Block_64 := [others => 128];
         Cr_Block : Block_64 := [others => 128];
      begin
         for MY in 0 .. MCUs_Y - 1 loop
            for MX in 0 .. MCUs_X - 1 loop
               if Restart_Int > 0 and then MCU_Done > 0 and then (MCU_Done mod Restart_Int) = 0 then
                  Resync_Restart;
               end if;

               --  Decode Y blocks (1, 2, or 4 blocks per MCU)
               declare
                  Idx : Natural := 0;
               begin
                  for BV in 0 .. Comps (1).V_Fac - 1 loop
                     for BH in 0 .. Comps (1).H_Fac - 1 loop
                        Decode_Block (1, Y_Blocks (Idx));
                        Idx := Idx + 1;
                     end loop;
                  end loop;
               end;

               if NComp = 3 then
                  Decode_Block (2, Cb_Block);
                  Decode_Block (3, Cr_Block);
               end if;

               if Decode_Err then
                  Info.Status := Corrupt_Data;
                  return;
               end if;

               --  Convert MCU YCbCr -> ARGB pixels
               for PY in 0 .. MCU_H - 1 loop
                  declare
                     Img_Y : constant Natural := MY * MCU_H + PY;
                  begin
                     exit when Img_Y >= Info.Height;
                     declare
                        Row_F : constant Natural := Pixels'First + Img_Y * Info.Width;
                        BV    : constant Natural := (if Comps (1).V_Fac = 2 then PY / 8 else 0);
                        Ch_Y  : constant Natural := (if Max_V = 2 then PY / 2 else PY);
                     begin
                        for PX in 0 .. MCU_W - 1 loop
                           declare
                              Img_X : constant Natural := MX * MCU_W + PX;
                           begin
                              exit when Img_X >= Info.Width;
                              declare
                                 BH   : constant Natural := (if Comps (1).H_Fac = 2 then PX / 8 else 0);
                                 BIdx : constant Natural := BV * Comps (1).H_Fac + BH;
                                 BX   : constant Natural := PX mod 8;
                                 BY   : constant Natural := PY mod 8;
                                 Y_V  : constant Integer := Y_Blocks (BIdx) (BY * 8 + BX);
                              begin
                                 if NComp = 1 then
                                    declare
                                       G : constant Unsigned_32 := Unsigned_32 (Y_V);
                                    begin
                                       Pixels (Row_F + Img_X) :=
                                         16#FF00_0000# or Shift_Left (G, 16) or Shift_Left (G, 8) or G;
                                    end;
                                 else
                                    declare
                                       Ch_X : constant Natural := (if Max_H = 2 then PX / 2 else PX);
                                       Cb   : constant Integer := Cb_Block (Ch_Y * 8 + Ch_X) - 128;
                                       Cr   : constant Integer := Cr_Block (Ch_Y * 8 + Ch_X) - 128;
                                       R    : constant Unsigned_32 :=
                                         Unsigned_32 (Clamp_Byte (Y_V + (359 * Cr) / 256));
                                       G    : constant Unsigned_32 :=
                                         Unsigned_32 (Clamp_Byte (Y_V - (88 * Cb + 183 * Cr) / 256));
                                       B    : constant Unsigned_32 :=
                                         Unsigned_32 (Clamp_Byte (Y_V + (454 * Cb) / 256));
                                    begin
                                       Pixels (Row_F + Img_X) :=
                                         16#FF00_0000# or Shift_Left (R, 16) or Shift_Left (G, 8) or B;
                                    end;
                                 end if;
                              end;
                           end;
                        end loop;
                     end;
                  end;
               end loop;

               MCU_Done := MCU_Done + 1;
            end loop;
         end loop;
      end;

      Info.Status := OK;
   end Decode;
end CuBit.Image.JPEG;
