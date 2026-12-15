------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Precomputed integer-only anti-aliased LUTs for Machined Alloy UI
--
--  @description
--  Elaboration-time coverage tables (zero runtime floating point, zero heap
--  allocation, SPARK-clean):
--    - 4x4 supersampled rounded-corner coverage tiles (radii 1 .. 4)
--    - 4x4 supersampled anti-aliased micro-glyph masks (checkmarks, chevrons,
--      and window chrome controls)
--    - Precomputed soft drop-shadow penumbra edge ramps and corner tiles
------------------------------------------------------------------------------
package CuBit.UI.Machined_LUTs with SPARK_Mode is

   ---------------------------------------------------------------------------
   --  Rounded-corner 4x4 supersampled coverage LUTs (top-left quadrant)
   ---------------------------------------------------------------------------
   Max_Corner_Radius : constant := 4;
   subtype Corner_Radius is Positive range 1 .. Max_Corner_Radius;
   subtype Corner_Coord is Natural range 0 .. Max_Corner_Radius - 1;

   type Corner_Sample is record
      Outer : Unsigned_8 := 0;
      Inner : Unsigned_8 := 0;
   end record;

   function Corner (Radius : Corner_Radius; Y, X : Corner_Coord) return Corner_Sample;

   ---------------------------------------------------------------------------
   --  Anti-aliased micro-glyph masks (11x11 alpha coverage, 0 .. 255)
   ---------------------------------------------------------------------------
   Glyph_Mask_Size : constant := 11;
   subtype Glyph_Mask_Coord is Natural range 0 .. Glyph_Mask_Size - 1;

   type Micro_Glyph is
     (Glyph_Checkmark,
      Glyph_Chevron_Up,
      Glyph_Chevron_Down,
      Glyph_Chevron_Left,
      Glyph_Chevron_Right,
      Glyph_Chevron_Up_Even,
      Glyph_Chevron_Down_Even,
      Glyph_Chevron_Left_Even,
      Glyph_Chevron_Right_Even,
      Glyph_Close,
      Glyph_Minimize,
      Glyph_Maximize,
      Glyph_Restore);

   function Glyph_Alpha
     (Glyph : Micro_Glyph; Y, X : Glyph_Mask_Coord) return Unsigned_8;

   ---------------------------------------------------------------------------
   --  Precomputed soft drop-shadow penumbra tables (active & inactive)
   ---------------------------------------------------------------------------
   Active_Shadow_Spread     : constant := 10;
   Active_Shadow_Offset_Y   : constant := 3;
   Inactive_Shadow_Spread   : constant := 5;
   Inactive_Shadow_Offset_Y : constant := 2;

   subtype Shadow_Edge_Index is Natural range 0 .. Active_Shadow_Spread - 1;

   --  Normalized 0 .. 255 penumbra falloff tables (scale by desired peak
   --  opacity: Scale_Alpha (Norm, Peak)).
   function Shadow_Edge_Alpha (Active : Boolean; Index : Shadow_Edge_Index) return Unsigned_8;
   function Shadow_Corner_Alpha (Active : Boolean; Y, X : Shadow_Edge_Index) return Unsigned_8;

   function Scale_Alpha (Norm, Peak : Unsigned_8) return Unsigned_8 is
     (Unsigned_8 ((Unsigned_32 (Norm) * Unsigned_32 (Peak) + 127) / 255));
end CuBit.UI.Machined_LUTs;
