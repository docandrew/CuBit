------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded binary Netpbm PPM (P6) decoder.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Image.PPM is
   procedure Inspect
     (Data : Byte_Array;
      Info : out Image_Info);

   procedure Decode
     (Data   : Byte_Array;
      Pixels : in out Pixel_Buffer;
      Info   : out Image_Info);
end CuBit.Image.PPM;
