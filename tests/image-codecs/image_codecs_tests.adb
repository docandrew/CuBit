------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted golden-image, EXIF APP1, hostile/truncated input, PNG round-trip,
--  bilinear resize, lossless 90-degree rotate, and decode benchmark suite
--  for userspace/lib/image (APP-010.6).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Image;

procedure Image_Codecs_Tests is
   package Img renames CuBit.Image;
   package SIO renames Ada.Streams.Stream_IO;
   package RT  renames Ada.Real_Time;

   use type Img.Decode_Status, Img.Image_Format, RT.Time;
   use type Ada.Streams.Stream_Element_Offset;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; Cond : Boolean) is
   begin
      if Cond then
         Passed := Passed + 1;
         Ada.Text_IO.Put_Line ("  [PASS] " & Name);
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("  [FAIL] " & Name);
      end if;
   end Check;

   type Byte_Buf_Access is access Img.Byte_Array;
   type Pix_Buf_Access  is access Img.Pixel_Buffer;

   File_Buf : constant Byte_Buf_Access := new Img.Byte_Array (1 .. 4 * 1024 * 1024);
   Out_PNG  : constant Byte_Buf_Access := new Img.Byte_Array (1 .. 4 * 1024 * 1024);
   Pixels   : constant Pix_Buf_Access  := new Img.Pixel_Buffer (0 .. 1024 * 1024 - 1);
   Pixels2  : constant Pix_Buf_Access  := new Img.Pixel_Buffer (0 .. 1024 * 1024 - 1);
   Thumb    : constant Pix_Buf_Access  := new Img.Pixel_Buffer (0 .. 128 * 128 - 1);

   procedure Load_File (Path : String; Len : out Natural) is
      F    : SIO.File_Type;
      Last : Ada.Streams.Stream_Element_Offset;
      Chunk : Ada.Streams.Stream_Element_Array (1 .. 65536);
      Pos  : Natural := 0;
   begin
      SIO.Open (F, SIO.In_File, Path);
      loop
         SIO.Read (F, Chunk, Last);
         exit when Last = 0;
         for I in 1 .. Last loop
            exit when Pos >= File_Buf'Last;
            Pos := Pos + 1;
            File_Buf (Pos) := Unsigned_8 (Chunk (I));
         end loop;
         exit when Last < Chunk'Last;
      end loop;
      SIO.Close (F);
      Len := Pos;
   end Load_File;

   procedure Save_File (Path : String; Buf : Img.Byte_Array; Len : Natural) is
      F : SIO.File_Type;
      Chunk : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Len));
   begin
      for I in 1 .. Len loop
         Chunk (Ada.Streams.Stream_Element_Offset (I)) :=
           Ada.Streams.Stream_Element (Buf (Buf'First + I - 1));
      end loop;
      SIO.Create (F, SIO.Out_File, Path);
      SIO.Write (F, Chunk);
      SIO.Close (F);
   end Save_File;

   function Pixel_Near (A, B : Unsigned_32; Tol : Natural) return Boolean is
      RA : constant Integer := Integer (Shift_Right (A, 16) and 16#FF#);
      GA : constant Integer := Integer (Shift_Right (A, 8) and 16#FF#);
      BA : constant Integer := Integer (A and 16#FF#);
      RB : constant Integer := Integer (Shift_Right (B, 16) and 16#FF#);
      GB : constant Integer := Integer (Shift_Right (B, 8) and 16#FF#);
      BB : constant Integer := Integer (B and 16#FF#);
   begin
      return abs (RA - RB) <= Tol and then abs (GA - GB) <= Tol and then abs (BA - BB) <= Tol;
   end Pixel_Near;

   Len  : Natural := 0;
   Info : Img.Image_Info;
   St   : Img.Decode_Status;
begin
   Ada.Text_IO.Put_Line ("=== Shared Image Codec Library (userspace/lib/image, APP-010.6) Tests ===");

   --  1. PNG RGBA golden decode (produced by Pillow)
   Load_File ("build/golden_rgba.png", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Check ("PNG RGBA decodes cleanly (160x100, Has_Alpha)",
          Info.Status = Img.OK and then Info.Format = Img.Fmt_PNG
          and then Info.Width = 160 and then Info.Height = 100 and then Info.Has_Alpha);
   --  Top-left quadrant is solid crimson (220, 40, 60, 255), bottom-right is semi-transparent teal (30, 160, 180, 128)
   Check ("PNG RGBA pixel accuracy (opaque & alpha channels exact)",
          Pixels (10 * 160 + 10) = 16#FFDC_283C#
          and then Pixels (80 * 160 + 130) = 16#801E_A0B4#);

   --  2. PNG Indexed Palette + tRNS decode
   Load_File ("build/golden_indexed.png", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Check ("PNG Indexed Palette decodes cleanly (96x64)",
          Info.Status = Img.OK and then Info.Width = 96 and then Info.Height = 64);

   --  3. PNG Grayscale decode
   Load_File ("build/golden_gray.png", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Check ("PNG Grayscale decodes cleanly (64x64)",
          Info.Status = Img.OK and then Info.Width = 64 and then Info.Height = 64
          and then Pixels (0) = 16#FF20_2020#);

   --  4. PNG Encoder round-trip (encode -> decode ourselves -> verify in Pillow)
   Load_File ("build/golden_rgba.png", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Img.Encode_PNG (Pixels.all, 160, 100, Out_PNG.all, Len, St);
   Check ("Encode_PNG produces valid PNG byte stream", St = Img.OK and then Len > 64);
   Save_File ("build/roundtrip_out.png", Out_PNG.all, Len);
   Img.Decode (Out_PNG (1 .. Len), Pixels2.all, Info);
   declare
      Match : Boolean := (Info.Status = Img.OK and then Info.Width = 160 and then Info.Height = 100);
   begin
      if Match then
         for I in 0 .. 160 * 100 - 1 loop
            if Pixels (I) /= Pixels2 (I) then
               Match := False;
               exit;
            end if;
         end loop;
      end if;
      Check ("Encode_PNG -> Decode_PNG bit-exact RGBA round-trip", Match);
   end;

   --  5. Baseline JPEG (4:2:0) + full EXIF APP1 metadata decode
   Load_File ("build/golden_exif.jpg", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Check ("Baseline JPEG 4:2:0 decodes cleanly (320x200)",
          Info.Status = Img.OK and then Info.Format = Img.Fmt_JPEG
          and then Info.Width = 320 and then Info.Height = 200);
   Check ("JPEG pixel fidelity matches golden colors within DCT tolerance",
          Pixel_Near (Pixels (20 * 320 + 20), 16#FFDC_283C#, 14)
          and then Pixel_Near (Pixels (160 * 320 + 260), 16#FF22_78C8#, 14));
   Check ("EXIF APP1 parser extracts Camera Make/Model/Lens/Date",
          Info.EXIF.Has_EXIF
          and then Img.Image (Info.EXIF.Camera_Make) = "FUJIFILM"
          and then Img.Image (Info.EXIF.Camera_Model) = "X-T5"
          and then Img.Image (Info.EXIF.Lens_Model) = "XF 16-55mm f/2.8"
          and then Img.Image (Info.EXIF.Date_Taken) = "2026:10:14 07:18:00");
   Check ("EXIF APP1 parser extracts Exposure/Aperture/ISO/Focal/Orientation",
          Img.Image (Info.EXIF.Exposure) = "1/250 s"
          and then Img.Image (Info.EXIF.Aperture) = "f/5.6"
          and then Info.EXIF.ISO_Speed = 160
          and then Info.EXIF.Focal_MM = 24
          and then Info.EXIF.Orientation = 1);

   --  6. BMP 24-bit decode
   Load_File ("build/golden_24.bmp", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Check ("BMP 24-bit decodes cleanly (120x80)",
          Info.Status = Img.OK and then Info.Format = Img.Fmt_BMP
          and then Info.Width = 120 and then Info.Height = 80
          and then Pixels (10 * 120 + 10) = 16#FFDC_283C#);

   --  7. PPM (P6) decode
   Load_File ("build/golden.ppm", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Check ("PPM P6 decodes cleanly (80x60)",
          Info.Status = Img.OK and then Info.Format = Img.Fmt_PPM
          and then Info.Width = 80 and then Info.Height = 60
          and then Pixels (0) = 16#FF28_508C#);

   --  8. Bilinear thumbnail resize & lossless 90-degree rotations
   Load_File ("build/golden_rgba.png", Len);
   Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
   Img.Resize_Bilinear (Pixels.all, 160, 100, Thumb.all, 80, 50);
   Check ("Resize_Bilinear preserves quadrant colors cleanly (80x50)",
          Pixel_Near (Thumb (5 * 80 + 5), 16#FFDC_283C#, 2));
   Img.Rotate_90_CW (Pixels.all, 160, 100, Pixels2.all);
   Img.Rotate_90_CCW (Pixels2.all, 100, 160, Pixels2.all (50_000 .. 50_000 + 160 * 100 - 1));
   Check ("Rotate_90_CW + Rotate_90_CCW lossless round-trip",
          Pixels2 (50_000) = Pixels (0)
          and then Pixels2 (50_000 + 10 * 160 + 10) = Pixels (10 * 160 + 10));

   --  9. Hostile & truncated inputs rejected cleanly with zero crash
   declare
      Bad_PNG : constant Img.Byte_Array (1 .. 16) :=
        [16#89#, 16#50#, 16#4E#, 16#47#, 16#0D#, 16#0A#, 16#1A#, 16#0A#,
         0, 0, 0, 13, Character'Pos ('I'), Character'Pos ('H'), Character'Pos ('D'), Character'Pos ('R')];
      Bad_JPG : constant Img.Byte_Array (1 .. 10) :=
        [16#FF#, 16#D8#, 16#FF#, 16#C0#, 0, 20, 8, 0, 10, 0];
      Bad_BMP : constant Img.Byte_Array (1 .. 12) :=
        [16#42#, 16#4D#, 0, 0, 0, 0, 0, 0, 0, 0, 54, 0];
      Junk    : constant Img.Byte_Array (1 .. 8) := [1, 2, 3, 4, 5, 6, 7, 8];
      I1, I2, I3, I4 : Img.Image_Info;
   begin
      Img.Decode (Bad_PNG, Pixels.all, I1);
      Img.Decode (Bad_JPG, Pixels.all, I2);
      Img.Decode (Bad_BMP, Pixels.all, I3);
      Img.Decode (Junk, Pixels.all, I4);
      Check ("Hostile/truncated PNG, JPEG, BMP, and random bytes safely rejected",
             I1.Status /= Img.OK and then I2.Status /= Img.OK
             and then I3.Status /= Img.OK and then I4.Status = Img.Unknown_Format);
   end;

   --  10. Decode benchmark (320x200 JPEG)
   Load_File ("build/golden_exif.jpg", Len);
   declare
      T0 : constant RT.Time := RT.Clock;
      T1 : RT.Time;
      Avg_Us : Natural;
   begin
      for K in 1 .. 10 loop
         Img.Decode (File_Buf (1 .. Len), Pixels.all, Info);
      end loop;
      T1 := RT.Clock;
      Avg_Us := Natural (RT.To_Duration (T1 - T0) * 1_000_000.0) / 10;
      Ada.Text_IO.Put_Line ("  [BENCH] 320x200 Baseline JPEG decode: " & Natural'Image (Avg_Us) & " us");
      Check ("320x200 JPEG decode under 20 ms", Avg_Us < 20_000);
   end;

   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "image_codecs_tests failed";
   end if;
end Image_Codecs_Tests;
