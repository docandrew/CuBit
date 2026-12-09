------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK coordinate and premultiplied ARGB8888 sprite scaling for
--  hardware cursor planes on HiDPI scaled outputs (RADEON-001.5).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Desktop_Pointer_Scaling with SPARK_Mode, Pure is
   Max_Scale_Factor : constant := 8;
   Max_Cursor_Dim   : constant := 256;

   subtype Scale_Part is Positive range 1 .. Max_Scale_Factor;
   subtype Cursor_Dim is Positive range 1 .. Max_Cursor_Dim;
   subtype Pixel_Index is Natural range 0 .. Max_Cursor_Dim * Max_Cursor_Dim - 1;
   type Pixel_Buffer is array (Pixel_Index range <>) of Unsigned_32;

   function Same_Scale (Num_A, Den_A, Num_B, Den_B : Scale_Part) return Boolean is
     (Num_A * Den_B = Num_B * Den_A);

   function Is_Upscale (Num, Den : Scale_Part) return Boolean is (Num >= Den);

   --  Map a logical desktop coordinate into physical plane space using
   --  truncation toward zero (consistent across positive and negative values).
   function Scale_Coord
     (Value : Integer; Num, Den : Scale_Part) return Integer
     with Pre => Value in -1_000_000 .. 1_000_000;

   --  Scale a cursor dimension (clamped to >= 1); returns 0 if it exceeds Limit.
   function Scaled_Dim
     (Extent : Cursor_Dim; Num, Den : Scale_Part; Limit : Cursor_Dim) return Natural
     with Post => Scaled_Dim'Result = 0 or else Scaled_Dim'Result <= Limit;

   --  Scale a cursor hotspot coordinate, guaranteed strictly less than Dst_Extent.
   function Scaled_Hotspot
     (Hot : Natural; Src_Extent, Dst_Extent : Cursor_Dim) return Natural
     with Pre  => Hot < Src_Extent,
          Post => Scaled_Hotspot'Result < Dst_Extent;

   --  Scale a premultiplied ARGB8888 cursor sprite into Dst (nearest-neighbor
   --  for crisp integer HiDPI multiples, bilinear for fractional scales like 150%).
   procedure Scale_Sprite
     (Src        : Pixel_Buffer;
      Src_W      : Cursor_Dim;
      Src_H      : Cursor_Dim;
      Dst        : out Pixel_Buffer;
      Dst_W      : Cursor_Dim;
      Dst_H      : Cursor_Dim)
     with Pre => Src'First = 0 and then Src'Length >= Src_W * Src_H and then
                 Dst'First = 0 and then Dst'Length >= Dst_W * Dst_H;
end Desktop_Pointer_Scaling;
