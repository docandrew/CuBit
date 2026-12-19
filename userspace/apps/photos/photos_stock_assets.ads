------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bundled baseline JPEG photographic assets for photos.app (APP-010.7).
--  Decoded on demand through CuBit.Image.Decode (SOF0 4:2:0 baseline JPEG).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Image;

package Photos_Stock_Assets is
   package Img renames CuBit.Image;

   type Byte_Array_Access is access constant Img.Byte_Array;

   subtype Stock_Scene_Index is Positive range 1 .. 8;

   function Full_JPEG (Scene : Stock_Scene_Index) return Byte_Array_Access;
   function Thumb_JPEG (Scene : Stock_Scene_Index) return Byte_Array_Access;
end Photos_Stock_Assets;
