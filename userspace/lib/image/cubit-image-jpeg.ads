------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded Baseline JPEG (SOF0) decoder and TIFF/EXIF APP1 metadata parser
--  (Orientation, Make, Model, Lens, Exposure, Aperture, ISO, Focal Length,
--  Date Taken).
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Image.JPEG is
   procedure Inspect
     (Data : Byte_Array;
      Info : out Image_Info);

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info);
end CuBit.Image.JPEG;
