------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared bounded, memory-safe Image Codec Library (userspace/lib/image,
--  APP-010.6): unified format detection, header/EXIF inspection, decoding
--  (QOI, PNG, Baseline JPEG, BMP, PPM) into 0xAARRGGBB pixel buffers,
--  lossless PNG/QOI encoding, fast integer bilinear downscaling, and
--  lossless 90-degree rotations / EXIF orientation transforms.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Image is
   Max_Side   : constant Positive := 8192;
   Max_Pixels : constant Positive := 16 * 1024 * 1024; -- 16 MP safety ceiling

   subtype Pixel is Unsigned_32; -- 0xAARRGGBB straight alpha
   type Pixel_Buffer is array (Natural range <>) of Pixel;
   type Byte_Array is array (Positive range <>) of Unsigned_8;

   type Image_Format is
     (Fmt_Unknown,
      Fmt_QOI,
      Fmt_PNG,
      Fmt_JPEG,
      Fmt_BMP,
      Fmt_PPM);

   type Decode_Status is
     (OK,
      Unknown_Format,
      Corrupt_Data,
      Unsupported_Feature,
      Too_Large,
      Truncated,
      Buffer_Too_Small);

   type Text_32 is record
      Data : String (1 .. 32) := [others => ' '];
      Len  : Natural range 0 .. 32 := 0;
   end record;

   type Text_64 is record
      Data : String (1 .. 64) := [others => ' '];
      Len  : Natural range 0 .. 64 := 0;
   end record;

   function Image (T : Text_32) return String is (T.Data (1 .. T.Len));
   function Image (T : Text_64) return String is (T.Data (1 .. T.Len));
   procedure Set_Text (T : out Text_32; S : String);
   procedure Set_Text (T : out Text_64; S : String);

   type EXIF_Metadata is record
      Has_EXIF     : Boolean := False;
      Orientation  : Positive range 1 .. 8 := 1;
      Camera_Make  : Text_32;
      Camera_Model : Text_64;
      Lens_Model   : Text_64;
      Date_Taken   : Text_32;
      Exposure     : Text_32; -- e.g. "1/250 s"
      Aperture     : Text_32; -- e.g. "f/5.6"
      ISO_Speed    : Natural := 0;
      Focal_MM     : Natural := 0;
   end record;

   type Image_Info is record
      Status         : Decode_Status := Unknown_Format;
      Format         : Image_Format := Fmt_Unknown;
      Width          : Natural := 0;
      Height         : Natural := 0;
      Bits_Per_Pixel : Natural := 0;
      Has_Alpha      : Boolean := False;
      EXIF           : EXIF_Metadata;
   end record;

   function Format_Name (F : Image_Format) return String;
   function Detect_Format (Data : Byte_Array) return Image_Format;

   --  Fast header & EXIF inspection without allocating or decoding pixels.
   procedure Inspect
     (Data : Byte_Array;
      Info : out Image_Info);

   --  Decode any supported format (QOI, PNG, JPEG, BMP, PPM) into Pixels
   --  (0 .. Width * Height - 1). Caller owns Pixels buffer.
   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info);

   --  Fast fixed-point integer bilinear resizer for crisp thumbnails & zoom.
   procedure Resize_Bilinear
     (Src   : Pixel_Buffer;
      Src_W : Positive;
      Src_H : Positive;
      Dst   : out Pixel_Buffer;
      Dst_W : Positive;
      Dst_H : Positive);

   --  Lossless 90-degree rotations (Dst must hold W * H pixels; out dims swap).
   procedure Rotate_90_CW
     (Src   : Pixel_Buffer;
      W, H  : Positive;
      Dst   : out Pixel_Buffer);

   procedure Rotate_90_CCW
     (Src   : Pixel_Buffer;
      W, H  : Positive;
      Dst   : out Pixel_Buffer);

   --  Worst-case byte capacity required by Encode_PNG for a W x H image.
   function PNG_Max_Encoded_Bytes (W, H : Positive) return Positive;

   --  Encode ARGB buffer to lossless PNG (via CuBit.Image.PNG).
   procedure Encode_PNG
     (Pixels  : Pixel_Buffer;
      W, H    : Positive;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Status  : out Decode_Status);
end CuBit.Image;
