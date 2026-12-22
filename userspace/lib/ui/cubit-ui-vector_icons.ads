------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI bridge for the SPARK-proved CVIF v1 vector icon engine (CuBit.CVIF)
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF;

package CuBit.UI.Vector_Icons is
   Unit_Scale        : constant := CuBit.CVIF.Unit_Scale;
   Design_Units      : constant := CuBit.CVIF.Design_Units;
   Design_Fixed      : constant := CuBit.CVIF.Design_Fixed;
   Max_Vertices      : constant := CuBit.CVIF.Max_Vertices;
   Max_Commands      : constant := CuBit.CVIF.Max_Commands;
   Max_Path_Segments : constant := CuBit.CVIF.Max_Path_Segments;
   Max_Icon_Segments : constant := CuBit.CVIF.Max_Icon_Segments;
   Max_Render_Edge   : constant := CuBit.CVIF.Max_Render_Edge;

   subtype Coord is CuBit.CVIF.Coord;
   subtype Radius_Value is CuBit.CVIF.Radius_Value;
   subtype Stroke_Width is CuBit.CVIF.Stroke_Width;
   subtype Vertex_Count is CuBit.CVIF.Vertex_Count;
   subtype Vertex_Index is CuBit.CVIF.Vertex_Index;
   subtype Command_Count is CuBit.CVIF.Command_Count;
   subtype Command_Index is CuBit.CVIF.Command_Index;
   subtype Segment_Count is CuBit.CVIF.Segment_Count;
   subtype Pool_Segment_Count is CuBit.CVIF.Pool_Segment_Count;
   subtype Pool_Segment_Index is CuBit.CVIF.Pool_Segment_Index;

   subtype Point is CuBit.CVIF.Point;
   subtype Vertex_Array is CuBit.CVIF.Vertex_Array;
   subtype Gradient_Axis is CuBit.CVIF.Gradient_Axis;
   subtype Shape_Kind is CuBit.CVIF.Shape_Kind;
   subtype Segment_Kind is CuBit.CVIF.Segment_Kind;
   subtype Path_Segment is CuBit.CVIF.Path_Segment;
   subtype Path_Segment_Pool is CuBit.CVIF.Path_Segment_Pool;
   subtype Command is CuBit.CVIF.Command;
   subtype Command_Array is CuBit.CVIF.Command_Array;
   subtype Icon_Program is CuBit.CVIF.Icon_Program;

   function Solid return Gradient_Axis renames CuBit.CVIF.Solid;
   function Vertical return Gradient_Axis renames CuBit.CVIF.Vertical;
   function Horizontal return Gradient_Axis renames CuBit.CVIF.Horizontal;
   function Diagonal return Gradient_Axis renames CuBit.CVIF.Diagonal;

   function Shape_Polygon return Shape_Kind renames CuBit.CVIF.Shape_Polygon;
   function Shape_RRect return Shape_Kind renames CuBit.CVIF.Shape_RRect;
   function Shape_Circle return Shape_Kind renames CuBit.CVIF.Shape_Circle;
   function Shape_Polyline return Shape_Kind renames CuBit.CVIF.Shape_Polyline;
   function Shape_Bezier_Fill return Shape_Kind renames CuBit.CVIF.Shape_Bezier_Fill;
   function Shape_Bezier_Stroke return Shape_Kind renames CuBit.CVIF.Shape_Bezier_Stroke;

   function Seg_Line_To return Segment_Kind renames CuBit.CVIF.Seg_Line_To;
   function Seg_Quad_To return Segment_Kind renames CuBit.CVIF.Seg_Quad_To;
   function Seg_Cubic_To return Segment_Kind renames CuBit.CVIF.Seg_Cubic_To;
   function Seg_Move_To return Segment_Kind renames CuBit.CVIF.Seg_Move_To;
   function Seg_Close return Segment_Kind renames CuBit.CVIF.Seg_Close;

   Default_Ink   : constant Color := CuBit.CVIF.Default_Ink;
   Empty_Program : constant Icon_Program := CuBit.CVIF.Empty_Program;

   procedure Rasterize
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Ink      : Color := Default_Ink)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   procedure Rasterize
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
     with Pre => Edge <= Max_Render_Edge
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Commands : Command_Array;
      Enabled  : Boolean := True;
      Ink      : Color := Default_Ink);

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Program  : Icon_Program;
      Enabled  : Boolean := True;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0);

   --  Lightweight storage for procedural artwork. Supply a logical edge,
   --  invalidate on content changes and let Draw_Cached handle density.
   function Cache_Size (Logical_Edge : Positive) return Positive is
     (2 * Positive'Min (Logical_Edge, Max_Render_Edge / 2));
   type Raster_Cache (Capacity : Positive) is private;
   procedure Invalidate (Store : in out Raster_Cache);
   --  A procedural renderer may need an exact native edge to keep
   --  strokes centred on whole pixels. Zero selects normal CVIF sizing.
   subtype Hinted_Size is Natural range 0 .. 512;
   generic
      with procedure Render (Edge : Positive; Pixels : out ARGB_Bitmap);
   procedure Draw_Cached
     (C : Canvas; R : Rect; Store : in out Raster_Cache; Hinted_Edge : Hinted_Size := 0);
private
   type Raster_Cache (Capacity : Positive) is record
      Edge : Natural := 0;
      Pixels : ARGB_Bitmap (1 .. Capacity, 1 .. Capacity) := [others => [others => 0]];
   end record;
end CuBit.UI.Vector_Icons;
