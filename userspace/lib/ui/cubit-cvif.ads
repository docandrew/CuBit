------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CVIF v1: CuBit's zero-heap, SPARK-proved vector icon & symbol engine
--
--  @description
--  Pure-integer, zero-allocation, zero-dependency vector icon representation
--  and 4x4 supersampled rasterizer (docs/cvif.md). Supports polygons, rounded
--  rectangles, circles, polylines, quadratic/cubic Bezier paths with
--  multi-subpath even-odd fills (cutouts/holes), 2-stop linear gradients,
--  silhouette underlays, and monochrome theme-tintable symbols.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.CVIF with Pure, SPARK_Mode is
   subtype Color is Unsigned_32;

   --  Logical 48x48 design box in 1/8-unit fixed-point (0 .. 384).
   Unit_Scale   : constant := 8;
   Design_Units : constant := 48;
   Design_Fixed : constant := Design_Units * Unit_Scale;  --  384

   subtype Coord is Integer range -128 .. 512;
   subtype Radius_Value is Natural range 0 .. 256;
   subtype Stroke_Width is Natural range 0 .. 128;

   Max_Vertices      : constant := 16;
   Max_Commands      : constant := 64;
   Max_Path_Segments : constant := 32;
   Max_Icon_Segments : constant := 128;
   Max_Render_Edge   : constant := 128;

   subtype Vertex_Count is Natural range 0 .. Max_Vertices;
   subtype Vertex_Index is Positive range 1 .. Max_Vertices;

   subtype Command_Count is Natural range 0 .. Max_Commands;
   subtype Command_Index is Positive range 1 .. Max_Commands;

   subtype Segment_Count is Natural range 0 .. Max_Path_Segments;
   subtype Pool_Segment_Count is Natural range 0 .. Max_Icon_Segments;
   subtype Pool_Segment_Index is Positive range 1 .. Max_Icon_Segments;

   type Point is record
      X : Coord := 0;
      Y : Coord := 0;
   end record;

   type Vertex_Array is array (Vertex_Index) of Point;

   type Gradient_Axis is (Solid, Vertical, Horizontal, Diagonal);

   type Shape_Kind is
     (Shape_Polygon,
      Shape_RRect,
      Shape_Circle,
      Shape_Polyline,
      Shape_Bezier_Fill,
      Shape_Bezier_Stroke);

   type Segment_Kind is
     (Seg_Line_To,
      Seg_Quad_To,
      Seg_Cubic_To,
      Seg_Move_To,
      Seg_Close);

   type Path_Segment is record
      Kind : Segment_Kind := Seg_Line_To;
      CX1  : Coord        := 0;
      CY1  : Coord        := 0;
      CX2  : Coord        := 0;
      CY2  : Coord        := 0;
      X    : Coord        := 0;
      Y    : Coord        := 0;
   end record;

   type Path_Segment_Pool is array (Pool_Segment_Index) of Path_Segment;

   type Command is record
      Kind       : Shape_Kind         := Shape_Polygon;
      Count      : Vertex_Count       := 0;
      Verts      : Vertex_Array       := [others => (0, 0)];
      X, Y, W, H : Coord              := 0;
      Radius     : Radius_Value       := 0;
      Width      : Stroke_Width       := 0;
      C0         : Color              := 0;
      C1         : Color              := 0;
      Axis       : Gradient_Axis      := Solid;
      Alpha      : Unsigned_8         := 255;
      Silhouette : Stroke_Width       := 0;
      Seg_First  : Pool_Segment_Index := 1;
      Seg_Count  : Segment_Count      := 0;
   end record;

   type Command_Array is array (Positive range <>) of Command;
   subtype Program_Commands is Command_Array (Command_Index);

   Default_Ink : constant Color := 16#18222C#;

   type Icon_Program is record
      Cmd_Count : Command_Count      := 0;
      Cmds      : Program_Commands   := [others => <>];
      Seg_Total : Pool_Segment_Count := 0;
      Segs      : Path_Segment_Pool  := [others => <>];
      Ink       : Color              := Default_Ink;
      Tintable  : Boolean            := False;
   end record;

   Empty_Program : constant Icon_Program := (others => <>);

   subtype Pixel_Index is Natural range 0 .. Max_Render_Edge * Max_Render_Edge - 1;
   type Pixel_Grid is array (Natural range <>, Natural range <>) of Unsigned_32;
   type Flat_Pixels is array (Pixel_Index range <>) of Unsigned_32;

   function Valid_Command_Bounds (C : Command; Seg_Total : Pool_Segment_Count) return Boolean is
     (case C.Kind is
         when Shape_Polygon =>
            C.Count >= 3,
         when Shape_Polyline =>
            C.Count >= 2,
         when Shape_RRect =>
            C.W >= 0 and then C.H >= 0
              and then Integer (C.X) + Integer (C.W) <= Coord'Last
              and then Integer (C.Y) + Integer (C.H) <= Coord'Last,
         when Shape_Circle =>
            True,
         when Shape_Bezier_Fill | Shape_Bezier_Stroke =>
            C.Seg_Count >= 1
              and then C.Seg_First <= Seg_Total
              and then C.Seg_Count <= Seg_Total - C.Seg_First + 1);

   function Valid_Program (P : Icon_Program) return Boolean is
     (for all I in 1 .. P.Cmd_Count => Valid_Command_Bounds (P.Cmds (I), P.Seg_Total));

   procedure From_Commands
     (Commands : Command_Array;
      Program  : out Icon_Program;
      Ink      : Color   := Default_Ink;
      Tintable : Boolean := False)
     with Pre => Commands'Length <= Max_Commands;

   --  Rasterize into a 2D (0 .. Edge-1, 0 .. Edge-1) straight-alpha ARGB grid.
   procedure Rasterize_Grid
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out Pixel_Grid;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   procedure Rasterize_Commands_Grid
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out Pixel_Grid;
      Ink      : Color := Default_Ink)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   --  Rasterize directly into a row-major flat ARGB buffer (zero extra copy).
   procedure Rasterize_Flat
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out Flat_Pixels;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First = 0
       and then Pixels'Length >= Edge * Edge;
end CuBit.CVIF;
