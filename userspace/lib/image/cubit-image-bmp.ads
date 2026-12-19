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

package CuBit.Image.BMP is
   procedure Inspect
     (Data : Byte_Array;
      Info : out Image_Info);

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info);
end CuBit.Image.BMP;
