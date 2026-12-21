------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CVIF native vector weather icon rasterizer & cache for calendar.app.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Calendar_Icons is
   use Calendar_Model;

   function U (N : Integer) return VI.Coord is (VI.Coord (N * 8));

   function Circle
     (CX, CY : Integer; R : Natural; C0, C1 : CuBit.UI.Color;
      Axis : VI.Gradient_Axis := VI.Vertical; Sil : VI.Stroke_Width := 10) return VI.Command
   is
     (Kind => VI.Shape_Circle, X => U (CX), Y => U (CY), Radius => R * 8,
      C0 => C0, C1 => C1, Axis => Axis, Alpha => 255, Silhouette => Sil, others => <>);

   function RRect
     (X, Y, W, H : Integer; R : Natural; C0, C1 : CuBit.UI.Color;
      Axis : VI.Gradient_Axis := VI.Vertical; Sil : VI.Stroke_Width := 10) return VI.Command
   is
     (Kind => VI.Shape_RRect, X => U (X), Y => U (Y), W => U (W), H => U (H),
      Radius => R * 8, C0 => C0, C1 => C1, Axis => Axis, Alpha => 255, Silhouette => Sil,
      others => <>);

   function Line2
     (X0, Y0, X1, Y1 : Integer; W : VI.Stroke_Width; C : CuBit.UI.Color;
      Sil : VI.Stroke_Width := 0) return VI.Command
   is
      V : VI.Vertex_Array := [others => (0, 0)];
   begin
      V (1) := (U (X0), U (Y0));
      V (2) := (U (X1), U (Y1));
      return (Kind => VI.Shape_Polyline, Count => 2, Verts => V,
              Width => W, C0 => C, C1 => C, Alpha => 255, Silhouette => Sil, others => <>);
   end Line2;

   function Bolt return VI.Command is
      V : VI.Vertex_Array := [others => (0, 0)];
   begin
      V (1) := (U (26), U (24));
      V (2) := (U (19), U (35));
      V (3) := (U (24), U (35));
      V (4) := (U (20), U (45));
      V (5) := (U (31), U (32));
      V (6) := (U (25), U (32));
      V (7) := (U (30), U (24));
      return (Kind => VI.Shape_Polygon, Count => 7, Verts => V,
              C0 => 16#FFE066#, C1 => 16#F59E0B#, Axis => VI.Vertical,
              Alpha => 255, Silhouette => 8, others => <>);
   end Bolt;

   Sun_Top   : constant CuBit.UI.Color := 16#FFD84D#;
   Sun_Bot   : constant CuBit.UI.Color := 16#F59E0B#;
   Sun_Ray   : constant CuBit.UI.Color := 16#F5A623#;
   Cloud_Top : constant CuBit.UI.Color := 16#FFFFFF#;
   Cloud_Bot : constant CuBit.UI.Color := 16#C8D6E5#;
   Dark_Top  : constant CuBit.UI.Color := 16#B0C0D2#;
   Dark_Bot  : constant CuBit.UI.Color := 16#788DA4#;
   Rain_Drop : constant CuBit.UI.Color := 16#2A78D6#;

   Sun_Cmds : constant VI.Command_Array :=
     [Line2 (24,  4, 24, 10, 16, Sun_Ray, 6),
      Line2 (24, 38, 24, 44, 16, Sun_Ray, 6),
      Line2 ( 4, 24, 10, 24, 16, Sun_Ray, 6),
      Line2 (38, 24, 44, 24, 16, Sun_Ray, 6),
      Line2 (10, 10, 14, 14, 16, Sun_Ray, 6),
      Line2 (34, 34, 38, 38, 16, Sun_Ray, 6),
      Line2 (38, 10, 34, 14, 16, Sun_Ray, 6),
      Line2 (14, 34, 10, 38, 16, Sun_Ray, 6),
      Circle (24, 24, 10, Sun_Top, Sun_Bot, VI.Diagonal, 10)];

   Partly_Cmds : constant VI.Command_Array :=
     [Line2 (17,  4, 17,  8, 14, Sun_Ray, 5),
      Line2 ( 4, 17,  8, 17, 14, Sun_Ray, 5),
      Line2 ( 7,  7, 11, 11, 14, Sun_Ray, 5),
      Circle (17, 18, 9, Sun_Top, Sun_Bot, VI.Diagonal, 10),
      Circle (21, 28, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (30, 24, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (37, 29, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (15, 27, 28, 11, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (30, 25, 8, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      RRect  (16, 28, 26,  9, 4, Cloud_Top, Cloud_Bot, VI.Vertical, 0)];

   Overcast_Cmds : constant VI.Command_Array :=
     [Circle (18, 27, 8, Dark_Top, Dark_Bot, VI.Vertical, 10),
      Circle (28, 22, 10, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (37, 28, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (10, 26, 33, 12, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (28, 23, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      RRect  (11, 27, 31, 10, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 0)];

   Fog_Cmds : constant VI.Command_Array :=
     [Circle (24, 18, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (12, 18, 24, 10, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Line2  ( 8, 34, 38, 34, 16, 16#96A8BC#, 5),
      Line2  (12, 41, 42, 41, 16, 16#96A8BC#, 5)];

   Rain_Cmds : constant VI.Command_Array :=
     [Circle (18, 19, 7, Dark_Top, Dark_Bot, VI.Vertical, 10),
      Circle (28, 15, 9, Dark_Top, Dark_Bot, VI.Vertical, 10),
      Circle (36, 20, 6, Dark_Top, Dark_Bot, VI.Vertical, 10),
      RRect  (11, 18, 31, 11, 5, Dark_Top, Dark_Bot, VI.Vertical, 10),
      Line2  (16, 33, 13, 42, 15, Rain_Drop, 5),
      Line2  (24, 33, 21, 43, 15, Rain_Drop, 5),
      Line2  (32, 33, 29, 42, 15, Rain_Drop, 5)];

   Snow_Cmds : constant VI.Command_Array :=
     [Circle (18, 19, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (28, 15, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (36, 20, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (11, 18, 31, 11, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (16, 36, 3, 16#FFFFFF#, 16#5598E7#, VI.Vertical, 7),
      Circle (25, 41, 3, 16#FFFFFF#, 16#5598E7#, VI.Vertical, 7),
      Circle (34, 36, 3, 16#FFFFFF#, 16#5598E7#, VI.Vertical, 7)];

   Storm_Cmds : constant VI.Command_Array :=
     [Circle (18, 18, 7, 16#8A9BB0#, 16#526478#, VI.Vertical, 10),
      Circle (28, 14, 9, 16#8A9BB0#, 16#526478#, VI.Vertical, 10),
      RRect  (11, 17, 31, 10, 5, 16#8A9BB0#, 16#526478#, VI.Vertical, 10),
      Bolt];

   procedure Rasterize_Kind
     (Kind   : Weather_Icon_Kind;
      Edge   : Positive;
      Pixels : out CuBit.UI.ARGB_Bitmap)
   is
   begin
      case Kind is
         when WIcon_Sun           => VI.Rasterize (Sun_Cmds, Edge, Pixels);
         when WIcon_Partly_Cloudy => VI.Rasterize (Partly_Cmds, Edge, Pixels);
         when WIcon_Overcast      => VI.Rasterize (Overcast_Cmds, Edge, Pixels);
         when WIcon_Fog           => VI.Rasterize (Fog_Cmds, Edge, Pixels);
         when WIcon_Rain          => VI.Rasterize (Rain_Cmds, Edge, Pixels);
         when WIcon_Snow          => VI.Rasterize (Snow_Cmds, Edge, Pixels);
         when WIcon_Storm         => VI.Rasterize (Storm_Cmds, Edge, Pixels);
      end case;
   end Rasterize_Kind;

   procedure Draw_Cell_Icon
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Kind  : Calendar_Model.Weather_Icon_Kind)
   is
      procedure Render (Edge : Positive; Pixels : out CuBit.UI.ARGB_Bitmap) is
      begin
         Rasterize_Kind (Kind, Edge, Pixels);
      end Render;
      procedure Draw is new VI.Draw_Cached (Render);
   begin
      Draw (C, (X, Y, Cell_Edge, Cell_Edge), Cache.Cells (Kind));
   end Draw_Cell_Icon;

   procedure Draw_Card_Icon
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Kind  : Calendar_Model.Weather_Icon_Kind)
   is
      procedure Render (Edge : Positive; Pixels : out CuBit.UI.ARGB_Bitmap) is
      begin
         Rasterize_Kind (Kind, Edge, Pixels);
      end Render;
      procedure Draw is new VI.Draw_Cached (Render);
   begin
      Draw (C, (X, Y, Card_Edge, Card_Edge), Cache.Cards (Kind));
   end Draw_Card_Icon;
end Calendar_Icons;
