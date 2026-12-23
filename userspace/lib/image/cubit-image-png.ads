------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded PNG decoder (reusing SPARK-proved Inflate_Streams) and lossless
--  RGBA PNG encoder with IEEE CRC-32 and Adler-32.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Image.PNG is
   procedure Inspect
     (Data : Byte_Array;
      Info : out Image_Info);

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info);

   --  Worst-case byte capacity required by Encode for a W x H RGBA image.
   function Max_Encoded_Bytes (W, H : Positive) return Positive;

   procedure Encode
     (Pixels  : Pixel_Buffer;
      W, H    : Positive;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Status  : out Decode_Status);
end CuBit.Image.PNG;
