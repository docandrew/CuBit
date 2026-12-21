------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared resolution-independent procedural & smart vector wallpaper renderer.
--  Pure integer / fixed-point math (zero libm/FPU, zero heap, zero file I/O)
--  shared by both desktop.svc and settings.app so wallpaper gallery cards and
--  live previews match the compositor pixel-for-pixel.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with System;
with CuBit.Appearance;

package CuBit.Procedural_Wallpapers with SPARK_Mode => On is
   type Wallpaper_Kind is
     (None,
      Alloy_Blueprint,
      Orbital_Astrolabe,
      Solar_Horizon,
      Machined_Topo,
      Harmonic_Wavefield,
      Anodized_Lattice,
      Brushed_Titanium,
      Drafting_Mist,
      Drafting_Topo,
      Daylight_Meridian);

   type Season_Kind is (Winter, Spring, Summer, Autumn);

   type Procedural_Clock is record
      Minute_Slot : Natural range 0 .. 95 := 40;     --  15-min bucket (10:00 default)
      Day_Of_Year : Positive range 1 .. 366 := 348;  --  1 .. 366
      Lunar_Step  : Natural range 0 .. 59 := 14;     --  0=New, 15=1st Q, 30=Full, 45=3rd Q
      Season      : Season_Kind := Winter;
   end record;

   Default_Clock : constant Procedural_Clock := (others => <>);

   Ocean_Color       : constant Interfaces.Unsigned_32 := 16#FF20_4058#;
   Slate_Dark_Color  : constant Interfaces.Unsigned_32 := 16#FF20_282E#;
   Slate_Light_Color : constant Interfaces.Unsigned_32 := 16#FF54_5D63#;

   function Effective_Clock
     (Kind  : Wallpaper_Kind;
      Clock : Procedural_Clock) return Procedural_Clock is
     (case Kind is
        when Solar_Horizon =>
           (Minute_Slot => Clock.Minute_Slot, Day_Of_Year => Default_Clock.Day_Of_Year,
            Lunar_Step  => Default_Clock.Lunar_Step, Season => Default_Clock.Season),
        when Orbital_Astrolabe =>
           (Minute_Slot => Clock.Minute_Slot, Day_Of_Year => Default_Clock.Day_Of_Year,
            Lunar_Step  => Clock.Lunar_Step, Season => Default_Clock.Season),
        when Machined_Topo =>
           (Minute_Slot => Clock.Minute_Slot, Day_Of_Year => Default_Clock.Day_Of_Year,
            Lunar_Step  => Default_Clock.Lunar_Step, Season => Clock.Season),
        when Daylight_Meridian =>
           (Minute_Slot => Clock.Minute_Slot, Day_Of_Year => Clock.Day_Of_Year,
            Lunar_Step  => Default_Clock.Lunar_Step, Season => Default_Clock.Season),
        when others => Default_Clock);

   function For_Slug (Slug : String) return Wallpaper_Kind;

   --  Render Kind over logical canvas [0 .. CW-1] x [0 .. CH-1], clipped to
   --  [Clip_X .. Clip_X + Clip_W - 1] x [Clip_Y .. Clip_Y + Clip_H - 1],
   --  writing ARGB pixels into Target starting at (Origin_X, Origin_Y) with
   --  byte stride Pitch.
   procedure Render_Rect
     (Target : System.Address;
      Pitch  : Positive;
      Origin_X, Origin_Y : Natural;
      CW, CH : Positive;
      Clip_X, Clip_Y, Clip_W, Clip_H : Natural;
      Kind   : Wallpaper_Kind;
      Clock  : Procedural_Clock := Default_Clock)
     with SPARK_Mode => Off;

   --  Render a smooth 2-color linear gradient (Vertical, Horizontal, or
   --  Diagonal) over logical canvas [0 .. CW-1] x [0 .. CH-1], clipped to
   --  Clip_X/Y/W/H, in pure integer arithmetic.
   procedure Render_Gradient_Rect
     (Target         : System.Address;
      Pitch          : Positive;
      Origin_X, Origin_Y : Natural;
      CW, CH         : Positive;
      Clip_X, Clip_Y, Clip_W, Clip_H : Natural;
      Primary_ARGB   : Interfaces.Unsigned_32;
      Secondary_ARGB : Interfaces.Unsigned_32;
      Direction      : CuBit.Appearance.Gradient_Direction)
     with SPARK_Mode => Off;
end CuBit.Procedural_Wallpapers;
