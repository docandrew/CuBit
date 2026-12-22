------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  CVIF native vector weather icons and live-rotated aviation wind compass.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Weather_Icons is
   use Weather_Model;

   --  48x48 logical design box -> 1/8 unit fixed point (0 .. 384).
   function U (N : Integer) return VI.Coord is (VI.Coord (N * 8));

   --  Helper constructors for concise, readable CVIF command arrays.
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

   --  Exact fixed-point line (already in 1/8-unit coordinates) for smooth rotation.
   function Line2_FP
     (X0, Y0, X1, Y1 : VI.Coord; W : VI.Stroke_Width; C : CuBit.UI.Color;
      Sil : VI.Stroke_Width := 0) return VI.Command
   is
      V : VI.Vertex_Array := [others => (0, 0)];
   begin
      V (1) := (X0, Y0);
      V (2) := (X1, Y1);
      return (Kind => VI.Shape_Polyline, Count => 2, Verts => V,
              Width => W, C0 => C, C1 => C, Alpha => 255, Silhouette => Sil, others => <>);
   end Line2_FP;

   function Poly3_FP
     (X0, Y0, X1, Y1, X2, Y2 : VI.Coord; C0, C1 : CuBit.UI.Color;
      Sil : VI.Stroke_Width := 8) return VI.Command
   is
      V : VI.Vertex_Array := [others => (0, 0)];
   begin
      V (1) := (X0, Y0);
      V (2) := (X1, Y1);
      V (3) := (X2, Y2);
      return (Kind => VI.Shape_Polygon, Count => 3, Verts => V,
              C0 => C0, C1 => C1, Axis => VI.Vertical, Alpha => 255,
              Silhouette => Sil, others => <>);
   end Poly3_FP;

   function Lightning_Bolt return VI.Command is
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
   end Lightning_Bolt;

   --  Color palette tuned for CuBit Alloy light/neutral surfaces.
   Sun_Top    : constant CuBit.UI.Color := 16#FFD84D#;
   Sun_Bot    : constant CuBit.UI.Color := 16#F59E0B#;
   Sun_Ray    : constant CuBit.UI.Color := 16#F5A623#;

   Cloud_Top  : constant CuBit.UI.Color := 16#FFFFFF#;
   Cloud_Bot  : constant CuBit.UI.Color := 16#C8D6E5#;
   Cloud_Dark_Top : constant CuBit.UI.Color := 16#B8C6D6#;
   Cloud_Dark_Bot : constant CuBit.UI.Color := 16#7D91A6#;

   Storm_Top  : constant CuBit.UI.Color := 16#8A9BB0#;
   Storm_Bot  : constant CuBit.UI.Color := 16#526478#;

   Rain_Drop  : constant CuBit.UI.Color := 16#2A78D6#;
   Snow_Flake : constant CuBit.UI.Color := 16#5598E7#;
   Mist_Band  : constant CuBit.UI.Color := 16#96A8BC#;

   --  Weather icon CVIF command tables.
   Sun_Icon : constant VI.Command_Array :=
     [Line2 (24,  4, 24, 10, 14, Sun_Ray, 6),
      Line2 (24, 38, 24, 44, 14, Sun_Ray, 6),
      Line2 ( 4, 24, 10, 24, 14, Sun_Ray, 6),
      Line2 (38, 24, 44, 24, 14, Sun_Ray, 6),
      Line2 (10, 10, 14, 14, 14, Sun_Ray, 6),
      Line2 (34, 34, 38, 38, 14, Sun_Ray, 6),
      Line2 (38, 10, 34, 14, 14, Sun_Ray, 6),
      Line2 (14, 34, 10, 38, 14, Sun_Ray, 6),
      Circle (24, 24, 10, Sun_Top, Sun_Bot, VI.Diagonal, 10)];

   Partly_Cloudy_Icon : constant VI.Command_Array :=
     [Line2 (17,  4, 17,  8, 12, Sun_Ray, 5),
      Line2 ( 4, 17,  8, 17, 12, Sun_Ray, 5),
      Line2 ( 7,  7, 11, 11, 12, Sun_Ray, 5),
      Line2 (27,  7, 23, 11, 12, Sun_Ray, 5),
      Line2 ( 7, 27, 11, 23, 12, Sun_Ray, 5),
      Circle (17, 18, 9, Sun_Top, Sun_Bot, VI.Diagonal, 10),
      --  Layered 3D cloud overlapping lower-right of sun
      Circle (21, 28, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (30, 24, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (37, 29, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (15, 27, 28, 11, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      --  Clean interior highlight fill to blend cloud lobes smoothly
      Circle (30, 25, 8, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      Circle (21, 29, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      RRect  (16, 28, 26,  9, 4, Cloud_Top, Cloud_Bot, VI.Vertical, 0)];

   Overcast_Icon : constant VI.Command_Array :=
     [Circle (19, 19, 8, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      Circle (29, 17, 9, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      RRect  (12, 18, 25, 10, 5, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      Circle (16, 29, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (26, 25, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (35, 30, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (10, 28, 31, 11, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (26, 26, 8, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      RRect  (11, 29, 29,  9, 4, Cloud_Top, Cloud_Bot, VI.Vertical, 0)];

   Fog_Icon : constant VI.Command_Array :=
     [Circle (18, 19, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (28, 16, 8, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (11, 18, 26, 10, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (28, 17, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      RRect  (12, 19, 24,  8, 4, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      Line2  ( 8, 33, 38, 33, 14, Mist_Band, 5),
      Line2  (12, 38, 42, 38, 14, Mist_Band, 5),
      Line2  ( 8, 43, 34, 43, 14, Mist_Band, 5)];

   Rain_Icon : constant VI.Command_Array :=
     [Circle (17, 19, 7, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      Circle (27, 15, 9, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      Circle (36, 20, 6, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      RRect  (10, 18, 32, 11, 5, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 10),
      Circle (27, 16, 8, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 0),
      RRect  (11, 19, 30,  9, 4, Cloud_Dark_Top, Cloud_Dark_Bot, VI.Vertical, 0),
      Line2  (16, 33, 13, 41, 13, Rain_Drop, 5),
      Line2  (24, 33, 21, 43, 13, Rain_Drop, 5),
      Line2  (32, 33, 29, 41, 13, Rain_Drop, 5)];

   Snow_Icon : constant VI.Command_Array :=
     [Circle (17, 19, 7, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (27, 15, 9, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (36, 20, 6, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      RRect  (10, 18, 32, 11, 5, Cloud_Top, Cloud_Bot, VI.Vertical, 10),
      Circle (27, 16, 8, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      RRect  (11, 19, 30,  9, 4, Cloud_Top, Cloud_Bot, VI.Vertical, 0),
      Circle (15, 35, 2, 16#FFFFFF#, Snow_Flake, VI.Vertical, 7),
      Circle (24, 39, 2, 16#FFFFFF#, Snow_Flake, VI.Vertical, 7),
      Circle (33, 35, 2, 16#FFFFFF#, Snow_Flake, VI.Vertical, 7),
      Circle (19, 43, 2, 16#FFFFFF#, Snow_Flake, VI.Vertical, 7),
      Circle (30, 43, 2, 16#FFFFFF#, Snow_Flake, VI.Vertical, 7)];

   Storm_Icon : constant VI.Command_Array :=
     [Circle (17, 18, 7, Storm_Top, Storm_Bot, VI.Vertical, 10),
      Circle (27, 14, 9, Storm_Top, Storm_Bot, VI.Vertical, 10),
      Circle (36, 19, 6, Storm_Top, Storm_Bot, VI.Vertical, 10),
      RRect  (10, 17, 32, 10, 5, Storm_Top, Storm_Bot, VI.Vertical, 10),
      Circle (27, 15, 8, Storm_Top, Storm_Bot, VI.Vertical, 0),
      RRect  (11, 18, 30,  8, 4, Storm_Top, Storm_Bot, VI.Vertical, 0),
      Line2  (14, 32, 11, 40, 12, Rain_Drop, 4),
      Line2  (35, 32, 32, 40, 12, Rain_Drop, 4),
      Lightning_Bolt];

   Windy_Icon : constant VI.Command_Array :=
     [Line2 ( 6, 16, 32, 16, 14, 16#2A78D6#, 5),
      Line2 (32, 16, 36, 12, 14, 16#2A78D6#, 5),
      Line2 ( 8, 25, 40, 25, 14, 16#4B8FD8#, 5),
      Line2 (40, 25, 42, 21, 14, 16#4B8FD8#, 5),
      Line2 (10, 34, 30, 34, 14, 16#7BAAD8#, 5),
      Line2 (30, 34, 34, 38, 14, 16#7BAAD8#, 5)];

   function Command_Count (Cond : Weather_Model.Condition_Kind) return Positive is
   begin
      case Cond is
         when Cond_Clear | Cond_Mostly_Clear => return Sun_Icon'Length;
         when Cond_Partly_Cloudy             => return Partly_Cloudy_Icon'Length;
         when Cond_Overcast                  => return Overcast_Icon'Length;
         when Cond_Fog                       => return Fog_Icon'Length;
         when Cond_Drizzle | Cond_Rain | Cond_Heavy_Rain => return Rain_Icon'Length;
         when Cond_Snow                      => return Snow_Icon'Length;
         when Cond_Thunderstorm              => return Storm_Icon'Length;
         when Cond_Windy                     => return Windy_Icon'Length;
      end case;
   end Command_Count;

   procedure Rasterize_Condition
     (Cond   : Weather_Model.Condition_Kind;
      Edge   : Positive;
      Pixels : out CuBit.UI.ARGB_Bitmap)
   is
   begin
      case Cond is
         when Cond_Clear | Cond_Mostly_Clear =>
            VI.Rasterize (Sun_Icon, Edge, Pixels);
         when Cond_Partly_Cloudy =>
            VI.Rasterize (Partly_Cloudy_Icon, Edge, Pixels);
         when Cond_Overcast =>
            VI.Rasterize (Overcast_Icon, Edge, Pixels);
         when Cond_Fog =>
            VI.Rasterize (Fog_Icon, Edge, Pixels);
         when Cond_Drizzle | Cond_Rain | Cond_Heavy_Rain =>
            VI.Rasterize (Rain_Icon, Edge, Pixels);
         when Cond_Snow =>
            VI.Rasterize (Snow_Icon, Edge, Pixels);
         when Cond_Thunderstorm =>
            VI.Rasterize (Storm_Icon, Edge, Pixels);
         when Cond_Windy =>
            VI.Rasterize (Windy_Icon, Edge, Pixels);
      end case;
   end Rasterize_Condition;

   ---------------------------------------------------------------------------
   --  Pure-integer sin(0..90 deg) * 1000 lookup for live wind compass rotation
   ---------------------------------------------------------------------------
   Sin90 : constant array (0 .. 90) of Integer :=
     [   0,   17,   35,   52,   70,   87,  105,  122,  139,  156,
       174,  191,  208,  225,  242,  259,  276,  292,  309,  326,
       342,  358,  375,  391,  407,  423,  438,  454,  469,  485,
       500,  515,  530,  545,  559,  574,  588,  602,  616,  629,
       643,  656,  669,  682,  695,  707,  719,  731,  743,  755,
       766,  777,  788,  799,  809,  819,  829,  839,  848,  857,
       866,  875,  883,  891,  899,  906,  914,  921,  927,  934,
       940,  946,  951,  956,  961,  966,  970,  974,  978,  982,
       985,  988,  990,  993,  995,  996,  998,  999,  999, 1000, 1000];

   function Sin_1000 (Deg : Natural) return Integer is
      D : constant Natural := Deg mod 360;
   begin
      if D <= 90 then
         return Sin90 (D);
      elsif D <= 180 then
         return Sin90 (180 - D);
      elsif D <= 270 then
         return -Sin90 (D - 180);
      else
         return -Sin90 (360 - D);
      end if;
   end Sin_1000;

   function Cos_1000 (Deg : Natural) return Integer is
   begin
      return Sin_1000 (Deg + 90);
   end Cos_1000;

   procedure Rasterize_Wind_Compass
     (Wind_Deg : Natural;
      Cat      : Weather_Model.Flight_Category;
      Edge     : Positive;
      Pixels   : out CuBit.UI.ARGB_Bitmap)
   is
      --  Compass center in 1/8-unit fixed-point: (192, 192).
      CX : constant Integer := 192;
      CY : constant Integer := 192;

      --  Aviation wind direction is where wind comes FROM (0 = North = top).
      --  Arrow tail starts at Wind_Deg on the rim and points toward Wind_Deg + 180.
      S_From : constant Integer := Sin_1000 (Wind_Deg);
      C_From : constant Integer := Cos_1000 (Wind_Deg);

      --  Screen coords: X increases right (+sin), Y increases down (-cos).
      Tail_X : constant VI.Coord := VI.Coord (CX + (S_From * 124) / 1000);
      Tail_Y : constant VI.Coord := VI.Coord (CY - (C_From * 124) / 1000);
      Tip_X  : constant VI.Coord := VI.Coord (CX - (S_From * 116) / 1000);
      Tip_Y  : constant VI.Coord := VI.Coord (CY + (C_From * 116) / 1000);

      --  Arrowhead wings perpendicular to vector.
      Wing_Base_X : constant Integer := CX - (S_From * 64) / 1000;
      Wing_Base_Y : constant Integer := CY + (C_From * 64) / 1000;
      Perp_X      : constant Integer := (C_From * 38) / 1000;
      Perp_Y      : constant Integer := (S_From * 38) / 1000;

      W1_X : constant VI.Coord := VI.Coord (Wing_Base_X + Perp_X);
      W1_Y : constant VI.Coord := VI.Coord (Wing_Base_Y + Perp_Y);
      W2_X : constant VI.Coord := VI.Coord (Wing_Base_X - Perp_X);
      W2_Y : constant VI.Coord := VI.Coord (Wing_Base_Y - Perp_Y);

      Ring_Top : constant CuBit.UI.Color :=
        (case Cat is
            when Cat_VFR  => 16#34B36A#,
            when Cat_MVFR => 16#3A86D9#,
            when Cat_IFR  => 16#E05A4E#,
            when Cat_LIFR => 16#B845B8#);
      Ring_Bot : constant CuBit.UI.Color :=
        (case Cat is
            when Cat_VFR  => 16#1D7D47#,
            when Cat_MVFR => 16#1F5A9E#,
            when Cat_IFR  => 16#A93226#,
            when Cat_LIFR => 16#7D267D#);

      Cmds : constant VI.Command_Array :=
        [Circle (24, 24, 21, Ring_Top, Ring_Bot, VI.Vertical, 10),
         Circle (24, 24, 17, 16#FAFCFF#, 16#DFE7F0#, VI.Vertical, 6),
         --  Cardinal tick marks (N bold red/amber, E/S/W slate)
         Line2  (24,  7, 24, 11, 14, 16#D03B3B#, 0),
         Line2  (24, 37, 24, 41, 10, 16#6C7C8E#, 0),
         Line2  ( 7, 24, 11, 24, 10, 16#6C7C8E#, 0),
         Line2  (37, 24, 41, 24, 10, 16#6C7C8E#, 0),
         --  Wind shaft & solid arrowhead
         Line2_FP (Tail_X, Tail_Y, Tip_X, Tip_Y, 16, 16#2563A8#, 5),
         Poly3_FP (Tip_X, Tip_Y, W1_X, W1_Y, W2_X, W2_Y, 16#2A78D6#, 16#1A4B88#, 5),
         Circle (24, 24, 3, 16#FFFFFF#, 16#BAC8D8#, VI.Vertical, 6)];
   begin
      VI.Rasterize (Cmds, Edge, Pixels);
   end Rasterize_Wind_Compass;

   procedure Draw_Hero_Condition
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Cond  : Weather_Model.Condition_Kind)
   is
      procedure Render (Edge : Positive; Pixels : out CuBit.UI.ARGB_Bitmap) is
      begin
         Rasterize_Condition (Cond, Edge, Pixels);
      end Render;
      procedure Draw is new VI.Draw_Cached (Render);
   begin
      if Cache.Cached_Cond /= Cond then
         VI.Invalidate (Cache.Hero);
         Cache.Cached_Cond := Cond;
      end if;
      Draw (C, (X, Y, Icon_Edge, Icon_Edge), Cache.Hero);
   end Draw_Hero_Condition;

   procedure Draw_Mini_Condition
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Cond  : Weather_Model.Condition_Kind)
   is
      procedure Render (Edge : Positive; Pixels : out CuBit.UI.ARGB_Bitmap) is
      begin
         Rasterize_Condition (Cond, Edge, Pixels);
      end Render;
      procedure Draw is new VI.Draw_Cached (Render);
   begin
      Draw (C, (X, Y, Mini_Edge, Mini_Edge), Cache.Mini (Cond));
   end Draw_Mini_Condition;

   procedure Draw_Wind_Compass
     (C        : CuBit.UI.Canvas;
      Cache    : in out Icon_Cache;
      X, Y     : Natural;
      Wind_Deg : Natural;
      Cat      : Weather_Model.Flight_Category)
   is
      Deg : constant Natural := Wind_Deg mod 360;
      procedure Render (Edge : Positive; Pixels : out CuBit.UI.ARGB_Bitmap) is
      begin
         Rasterize_Wind_Compass (Deg, Cat, Edge, Pixels);
      end Render;
      procedure Draw is new VI.Draw_Cached (Render);
   begin
      if Cache.Cached_Deg /= Deg or else Cache.Cached_Cat /= Cat then
         VI.Invalidate (Cache.Compass);
         Cache.Cached_Deg := Deg;
         Cache.Cached_Cat := Cat;
      end if;
      Draw (C, (X, Y, Compass_Edge, Compass_Edge), Cache.Compass);
   end Draw_Wind_Compass;
end Weather_Icons;
