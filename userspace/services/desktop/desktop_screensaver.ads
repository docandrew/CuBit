------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Zero-heap, pure-integer procedural screensaver visuals for desktop.svc:
--    * Saver_Blank     - pure black (0 FPS, zero idle CPU)
--    * Saver_Starfield - 96-star 3D perspective field (~20 FPS)
--    * Saver_Clock     - drifting 3D beveled CuBit clock plaque (~10 FPS)
--    * Saver_Emblem    - bouncing 3D beveled CuBit isometric emblem (~15 FPS)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Screen_Power;
with CuBit.UI;

package Desktop_Screensaver with SPARK_Mode => On is
   package SP renames CuBit.Screen_Power;

   type Frame_Cadence_Ms is new Natural range 0 .. 1_000;

   --  Bounded logical screen geometry & animation subtypes for AoRTE proof.
   subtype Screen_Coord  is Natural  range 0 .. 32_768;
   subtype Plaque_Extent is Positive range 1 .. 4_096;
   subtype Bounce_Speed  is Positive range 1 .. 1_000;

   --  Animation interval in ms; 0 means static (no animation timer needed).
   function Frame_Interval (Kind : SP.Screensaver_Kind) return Frame_Cadence_Ms is
     (case Kind is
        when SP.Saver_Off | SP.Saver_Blank => 0,
        when SP.Saver_Clock                => 100,
        when SP.Saver_Emblem               => 66,
        when SP.Saver_Starfield            => 50);

   --  Background RGB color (0x00RRGGBB) for a screensaver mode.
   function Background_Color (Kind : SP.Screensaver_Kind) return Unsigned_32 is
     (case Kind is
        when SP.Saver_Off | SP.Saver_Blank => 16#0000_0000#,
        when SP.Saver_Clock                => 16#0005_070B#,
        when SP.Saver_Starfield            => 16#0003_050A#,
        when SP.Saver_Emblem               => 16#0006_0910#);

   --  Plaque dimensions (logical pixels) for Saver_Clock and Saver_Emblem.
   Clock_Plaque_W  : constant Plaque_Extent := 288;
   Clock_Plaque_H  : constant Plaque_Extent := 112;
   Emblem_Plaque_W : constant Plaque_Extent := 236;
   Emblem_Plaque_H : constant Plaque_Extent := 156;

   --  Compute bouncing top-left position of a plaque inside a viewport.
   procedure Bounce_Position
     (Elapsed_Ms : Unsigned_64;
      View_X     : Screen_Coord;
      View_Y     : Screen_Coord;
      View_W     : Screen_Coord;
      View_H     : Screen_Coord;
      Box_W      : Plaque_Extent;
      Box_H      : Plaque_Extent;
      Speed_X    : Bounce_Speed;
      Speed_Y    : Bounce_Speed;
      Out_X      : out Natural;
      Out_Y      : out Natural)
     with Post =>
       Out_X >= View_X and then Out_Y >= View_Y
       and then (if View_W >= Box_W then Out_X <= View_X + (View_W - Box_W) else Out_X = View_X)
       and then (if View_H >= Box_H then Out_Y <= View_Y + (View_H - Box_H) else Out_Y = View_Y);

   --  Render Saver_Starfield directly into a viewport via Fill_Rect callback.
   generic
      with procedure Fill_Rect (X, Y, W, H : Natural; Color : Unsigned_32);
   procedure Draw_Starfield
     (Elapsed_Ms : Unsigned_64;
      View_X     : Screen_Coord;
      View_Y     : Screen_Coord;
      View_W     : Screen_Coord;
      View_H     : Screen_Coord);

   --  Render the 3D beveled Floating Clock plaque onto a CuBit.UI.Canvas.
   procedure Draw_Clock_Plaque
     (C         : CuBit.UI.Canvas;
      Time_Text : String;
      Date_Text : String;
      Theme     : CuBit.UI.Theme)
     with SPARK_Mode => Off;

   --  Render the 3D beveled CuBit Emblem plaque onto a CuBit.UI.Canvas.
   procedure Draw_Emblem_Plaque
     (C          : CuBit.UI.Canvas;
      Elapsed_Ms : Unsigned_64;
      Theme      : CuBit.UI.Theme)
     with SPARK_Mode => Off;
end Desktop_Screensaver;
