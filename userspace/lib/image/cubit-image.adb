------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared Image Codec Library dispatcher, QOI bridge, integer bilinear
--  resizer, and lossless 90-degree rotation implementations.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.QOI;
with CuBit.Image.PNG;
with CuBit.Image.BMP;
with CuBit.Image.PPM;
with CuBit.Image.JPEG;

package body CuBit.Image is
   use type CuBit.QOI.Failure, CuBit.QOI.Phase;

   procedure Set_Text (T : out Text_32; S : String) is
      L : constant Natural := Natural'Min (S'Length, T.Data'Length);
   begin
      T.Data := [others => ' '];
      if L > 0 then
         T.Data (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      T.Len := L;
   end Set_Text;

   procedure Set_Text (T : out Text_64; S : String) is
      L : constant Natural := Natural'Min (S'Length, T.Data'Length);
   begin
      T.Data := [others => ' '];
      if L > 0 then
         T.Data (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      T.Len := L;
   end Set_Text;

   function Format_Name (F : Image_Format) return String is
     (case F is
         when Fmt_QOI  => "QOI (Lossless)",
         when Fmt_PNG  => "PNG (Lossless)",
         when Fmt_JPEG => "JPEG (Baseline)",
         when Fmt_BMP  => "BMP (Bitmap)",
         when Fmt_PPM  => "PPM (Netpbm)",
         when Fmt_Unknown => "Unknown");

   function Detect_Format (Data : Byte_Array) return Image_Format is
      F : constant Positive := Data'First;
      L : constant Natural := Data'Length;
   begin
      if L >= 4
        and then Data (F) = 16#71# and then Data (F + 1) = 16#6F#
        and then Data (F + 2) = 16#69# and then Data (F + 3) = 16#66#
      then
         return Fmt_QOI;
      elsif L >= 8
        and then Data (F) = 16#89# and then Data (F + 1) = 16#50#
        and then Data (F + 2) = 16#4E# and then Data (F + 3) = 16#47#
        and then Data (F + 4) = 16#0D# and then Data (F + 5) = 16#0A#
        and then Data (F + 6) = 16#1A# and then Data (F + 7) = 16#0A#
      then
         return Fmt_PNG;
      elsif L >= 3
        and then Data (F) = 16#FF# and then Data (F + 1) = 16#D8#
        and then Data (F + 2) = 16#FF#
      then
         return Fmt_JPEG;
      elsif L >= 2
        and then Data (F) = 16#42# and then Data (F + 1) = 16#4D#
      then
         return Fmt_BMP;
      elsif L >= 3
        and then Data (F) = Character'Pos ('P')
        and then Data (F + 1) = Character'Pos ('6')
        and then (Data (F + 2) = 10 or else Data (F + 2) = 13
                  or else Data (F + 2) = 32 or else Data (F + 2) = 9)
      then
         return Fmt_PPM;
      else
         return Fmt_Unknown;
      end if;
   end Detect_Format;

   procedure Inspect_QOI (Data : Byte_Array; Info : out Image_Info) is
      Hdr : CuBit.QOI.Byte_Array (1 .. CuBit.QOI.Header_Bytes);
      HI  : CuBit.QOI.Header_Info;
   begin
      Info := (Format => Fmt_QOI, others => <>);
      if Data'Length < CuBit.QOI.Header_Bytes then
         Info.Status := Truncated;
         return;
      end if;
      for I in 1 .. CuBit.QOI.Header_Bytes loop
         Hdr (I) := Data (Data'First + I - 1);
      end loop;
      HI := CuBit.QOI.Inspect (Hdr);
      if HI.Error /= CuBit.QOI.No_Failure then
         Info.Status := Corrupt_Data;
         return;
      end if;
      Info.Status := OK;
      Info.Width := HI.Width;
      Info.Height := HI.Height;
      Info.Has_Alpha := (Data (Data'First + 12) = CuBit.QOI.Channels_RGBA);
      Info.Bits_Per_Pixel := (if Info.Has_Alpha then 32 else 24);
   end Inspect_QOI;

   procedure Decode_QOI
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info)
   is
      D   : CuBit.QOI.Decoder;
      Cap : CuBit.QOI.Pixel_Limit;
   begin
      Inspect_QOI (Data, Info);
      if Info.Status /= OK then
         return;
      end if;
      if Info.Width > Max_Side or else Info.Height > Max_Side
        or else Unsigned_64 (Info.Width) * Unsigned_64 (Info.Height) > Unsigned_64 (Max_Pixels)
      then
         Info.Status := Too_Large;
         return;
      end if;
      if Pixels'Length < Info.Width * Info.Height then
         Info.Status := Buffer_Too_Small;
         return;
      end if;
      Cap := CuBit.QOI.Pixel_Limit (Info.Width * Info.Height);
      CuBit.QOI.Start (D, Cap);
      declare
         Chunk : CuBit.QOI.Byte_Array (1 .. 4096);
         QOut  : CuBit.QOI.Pixel_Buffer (0 .. Cap - 1)
           with Import, Address => Pixels (Pixels'First)'Address;
         Pos   : Positive := Data'First;
      begin
         while Pos <= Data'Last loop
            declare
               Take : constant Positive := Positive'Min (Chunk'Length, Data'Last - Pos + 1);
            begin
               for I in 1 .. Take loop
                  Chunk (I) := Data (Pos + I - 1);
               end loop;
               CuBit.QOI.Feed (D, Chunk (1 .. Take), QOut);
               exit when CuBit.QOI.Current (D) = CuBit.QOI.Failed;
               Pos := Pos + Take;
            end;
         end loop;
         CuBit.QOI.Finish (D);
         if CuBit.QOI.Current (D) = CuBit.QOI.Complete then
            Info.Status := OK;
         elsif CuBit.QOI.Error (D) = CuBit.QOI.Truncated then
            Info.Status := Truncated;
         else
            Info.Status := Corrupt_Data;
         end if;
      end;
   end Decode_QOI;

   procedure Inspect (Data : Byte_Array; Info : out Image_Info) is
   begin
      case Detect_Format (Data) is
         when Fmt_QOI     => Inspect_QOI (Data, Info);
         when Fmt_PNG     => PNG.Inspect (Data, Info);
         when Fmt_JPEG    => JPEG.Inspect (Data, Info);
         when Fmt_BMP     => BMP.Inspect (Data, Info);
         when Fmt_PPM     => PPM.Inspect (Data, Info);
         when Fmt_Unknown => Info := (Status => Unknown_Format, others => <>);
      end case;
   end Inspect;

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info)
   is
   begin
      case Detect_Format (Data) is
         when Fmt_QOI     => Decode_QOI (Data, Pixels, Info);
         when Fmt_PNG     => PNG.Decode (Data, Pixels, Info);
         when Fmt_JPEG    => JPEG.Decode (Data, Pixels, Info);
         when Fmt_BMP     => BMP.Decode (Data, Pixels, Info);
         when Fmt_PPM     => PPM.Decode (Data, Pixels, Info);
         when Fmt_Unknown => Info := (Status => Unknown_Format, others => <>);
      end case;
   end Decode;

   procedure Resize_Bilinear
     (Src   : Pixel_Buffer;
      Src_W : Positive;
      Src_H : Positive;
      Dst   : out Pixel_Buffer;
      Dst_W : Positive;
      Dst_H : Positive)
   is
      SF : constant Natural := Src'First;
      DF : constant Natural := Dst'First;
   begin
      if Src'Length < Src_W * Src_H or else Dst'Length < Dst_W * Dst_H then
         return;
      end if;

      for DY in 0 .. Dst_H - 1 loop
         declare
            SY_FP : constant Unsigned_32 :=
              (if Dst_H = 1 then 0
               else (Unsigned_32 (DY) * Unsigned_32 (Src_H - 1) * 256) / Unsigned_32 (Dst_H - 1));
            Y0    : constant Natural := Natural (Shift_Right (SY_FP, 8));
            Y1    : constant Natural := Natural'Min (Src_H - 1, Y0 + 1);
            FY    : constant Unsigned_32 := SY_FP and 16#FF#;
            IFY   : constant Unsigned_32 := 256 - FY;
            Row0  : constant Natural := SF + Y0 * Src_W;
            Row1  : constant Natural := SF + Y1 * Src_W;
            DRow  : constant Natural := DF + DY * Dst_W;
         begin
            for DX in 0 .. Dst_W - 1 loop
               declare
                  SX_FP : constant Unsigned_32 :=
                    (if Dst_W = 1 then 0
                     else (Unsigned_32 (DX) * Unsigned_32 (Src_W - 1) * 256) / Unsigned_32 (Dst_W - 1));
                  X0  : constant Natural := Natural (Shift_Right (SX_FP, 8));
                  X1  : constant Natural := Natural'Min (Src_W - 1, X0 + 1);
                  FX  : constant Unsigned_32 := SX_FP and 16#FF#;
                  IFX : constant Unsigned_32 := 256 - FX;

                  W00 : constant Unsigned_32 := IFX * IFY;
                  W10 : constant Unsigned_32 := FX * IFY;
                  W01 : constant Unsigned_32 := IFX * FY;
                  W11 : constant Unsigned_32 := FX * FY;

                  P00 : constant Unsigned_32 := Src (Row0 + X0);
                  P10 : constant Unsigned_32 := Src (Row0 + X1);
                  P01 : constant Unsigned_32 := Src (Row1 + X0);
                  P11 : constant Unsigned_32 := Src (Row1 + X1);

                  A : constant Unsigned_32 :=
                    Shift_Right
                      ((Shift_Right (P00, 24) and 16#FF#) * W00 +
                       (Shift_Right (P10, 24) and 16#FF#) * W10 +
                       (Shift_Right (P01, 24) and 16#FF#) * W01 +
                       (Shift_Right (P11, 24) and 16#FF#) * W11, 16);
                  R : constant Unsigned_32 :=
                    Shift_Right
                      ((Shift_Right (P00, 16) and 16#FF#) * W00 +
                       (Shift_Right (P10, 16) and 16#FF#) * W10 +
                       (Shift_Right (P01, 16) and 16#FF#) * W01 +
                       (Shift_Right (P11, 16) and 16#FF#) * W11, 16);
                  G : constant Unsigned_32 :=
                    Shift_Right
                      ((Shift_Right (P00, 8) and 16#FF#) * W00 +
                       (Shift_Right (P10, 8) and 16#FF#) * W10 +
                       (Shift_Right (P01, 8) and 16#FF#) * W01 +
                       (Shift_Right (P11, 8) and 16#FF#) * W11, 16);
                  B : constant Unsigned_32 :=
                    Shift_Right
                      ((P00 and 16#FF#) * W00 +
                       (P10 and 16#FF#) * W10 +
                       (P01 and 16#FF#) * W01 +
                       (P11 and 16#FF#) * W11, 16);
               begin
                  Dst (DRow + DX) :=
                    Shift_Left (A, 24) or Shift_Left (R, 16) or Shift_Left (G, 8) or B;
               end;
            end loop;
         end;
      end loop;
   end Resize_Bilinear;

   procedure Rotate_90_CW
     (Src  : Pixel_Buffer;
      W, H : Positive;
      Dst  : out Pixel_Buffer)
   is
      SF : constant Natural := Src'First;
      DF : constant Natural := Dst'First;
   begin
      if Src'Length < W * H or else Dst'Length < W * H then
         return;
      end if;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            Dst (DF + X * H + (H - 1 - Y)) := Src (SF + Y * W + X);
         end loop;
      end loop;
   end Rotate_90_CW;

   procedure Rotate_90_CCW
     (Src  : Pixel_Buffer;
      W, H : Positive;
      Dst  : out Pixel_Buffer)
   is
      SF : constant Natural := Src'First;
      DF : constant Natural := Dst'First;
   begin
      if Src'Length < W * H or else Dst'Length < W * H then
         return;
      end if;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            Dst (DF + (W - 1 - X) * H + Y) := Src (SF + Y * W + X);
         end loop;
      end loop;
   end Rotate_90_CCW;

   function PNG_Max_Encoded_Bytes (W, H : Positive) return Positive is
   begin
      return PNG.Max_Encoded_Bytes (W, H);
   end PNG_Max_Encoded_Bytes;

   procedure Encode_PNG
     (Pixels  : Pixel_Buffer;
      W, H    : Positive;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Status  : out Decode_Status)
   is
   begin
      PNG.Encode (Pixels, W, H, Out_Buf, Out_Len, Status);
   end Encode_PNG;
end CuBit.Image;
