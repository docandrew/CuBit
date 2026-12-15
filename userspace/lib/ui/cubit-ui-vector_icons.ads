------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CVIF: CuBit's lightweight, script-free native vector icon engine
--
--  @description
--  Pure-integer, zero-allocation, SPARK-clean vector icon representation and
--  4x4 supersampled rasterizer inspired by Haiku's HVIF. No XML parser, no
--  scripts, no CSS, no external references, no runtime floating point.
--
--  Icons live in a 48x48 logical design box encoded in 1/8-unit fixed-point
--  coordinates (0 .. 384). A single compact Icon_Program rasterizes crisply
--  at any target pixel edge (16, 20, 24, 28, 32, 48, 64, ...), including
--  fractional HiDPI scales, with a deep-slate silhouette underlay drawn
--  strictly behind fills and specular ridges.
------------------------------------------------------------------------------
package CuBit.UI.Vector_Icons with SPARK_Mode is
   --  Design box: 48.0 units in 1/8-unit fixed-point (0 .. 384).
   Unit_Scale   : constant := 8;
   Design_Units : constant := 48;
   Design_Fixed : constant := Design_Units * Unit_Scale;  --  384

   subtype Coord is Integer range -128 .. 512;
   subtype Stroke_Width is Natural range 0 .. 128;

   Max_Vertices : constant := 16;
   subtype Vertex_Count is Natural range 0 .. Max_Vertices;
   subtype Vertex_Index is Positive range 1 .. Max_Vertices;

   type Point is record
      X : Coord := 0;
      Y : Coord := 0;
   end record;

   type Vertex_Array is array (Vertex_Index) of Point;

   type Gradient_Axis is (Solid, Vertical, Horizontal, Diagonal);

   type Shape_Kind is (Shape_Polygon, Shape_RRect, Shape_Circle, Shape_Polyline);

   --  One bounded vector drawing primitive.
   --  - Shape_Polygon  : Count vertices (Count >= 3), filled with C0..C1
   --  - Shape_RRect    : X, Y, W, H, Radius, filled with C0..C1
   --  - Shape_Circle   : X (cx), Y (cy), Radius, filled with C0..C1
   --  - Shape_Polyline : Count vertices (Count >= 2), stroked Width in C0
   --  When Silhouette > 0, the same geometry is first stroked in Ink_Color
   --  during the underlay pass so outlines sit cleanly behind all fills.
   type Command is record
      Kind       : Shape_Kind    := Shape_Polygon;
      Count      : Vertex_Count  := 0;
      Verts      : Vertex_Array  := [others => (0, 0)];
      X, Y, W, H : Coord         := 0;
      Radius     : Natural       := 0;
      Width      : Stroke_Width  := 0;
      C0         : Color         := 0;
      C1         : Color         := 0;
      Axis       : Gradient_Axis := Solid;
      Alpha      : Unsigned_8    := 255;
      Silhouette : Stroke_Width  := 0;
   end record;

   type Command_Array is array (Positive range <>) of Command;

   Default_Ink : constant Color := 16#18222C#;

   --  Rasterize Commands into an Edge x Edge straight-alpha ARGB_Bitmap using
   --  pure-integer 4x4 supersampling. Pixels must be indexed (0 .. Edge-1, 0 .. Edge-1).
   procedure Rasterize
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Ink      : Color := Default_Ink)
     with Pre => Edge <= 128
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   --  Rasterize and composite directly onto a CuBit.UI Canvas inside R
   --  (centered square of side Min(R.w, R.h), clamped to 128).
   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Commands : Command_Array;
      Enabled  : Boolean := True;
      Ink      : Color := Default_Ink);
end CuBit.UI.Vector_Icons;
