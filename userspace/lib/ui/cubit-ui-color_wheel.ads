------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Reusable 3D-beveled RGB/HSV Color Wheel widget for CuBit UI applications
--  (Zones, Settings/Themes, declarative IaC CAD, drawing tools).
--
--  Renders a recessed circular hue/saturation wheel with smooth antialiased
--  rim beveling, a vertical 3D brightness (Value) slider, a live preview well
--  with #RRGGBB hex readout, and optional quick-pick preset chips. Pure
--  integer/fixed-point arithmetic (zero floating-point dependencies).
------------------------------------------------------------------------------
package CuBit.UI.Color_Wheel is

   subtype Hue_Degree is Natural range 0 .. 359;
   subtype Byte_Level is Natural range 0 .. 255;

   type Preset_Array is array (Positive range 1 .. 6) of Color;

   Default_Presets : constant Preset_Array :=
     [1 => 16#2563EB#,   --  Cobalt Blue
      2 => 16#16A34A#,   --  Emerald Green
      3 => 16#0D9488#,   --  Owner Teal
      4 => 16#D97706#,   --  Amber Gold
      5 => 16#DC2626#,   --  Vault Crimson
      6 => 16#7C3AED#];  --  Royal Violet

   type Picker_Part is
     (Part_None,
      Part_Wheel,
      Part_Value_Bar,
      Part_Swatch);

   type Swatch_Rects is array (Positive range 1 .. 6) of Rect;

   type Picker_Layout is record
      Wheel_R   : Rect := (others => 0);
      Center_X  : Natural := 0;
      Center_Y  : Natural := 0;
      Radius    : Natural := 0;
      Val_Bar_R : Rect := (others => 0);
      Preview_R : Rect := (others => 0);
      Hex_R     : Rect := (others => 0);
      Swatches  : Swatch_Rects := [others => (others => 0)];
   end record;

   --  Exact integer HSV <-> 24-bit RGB conversions.
   function HSV_To_RGB
     (H : Hue_Degree;
      S : Byte_Level;
      V : Byte_Level) return Color;

   procedure RGB_To_HSV
     (C : Color;
      H : out Hue_Degree;
      S : out Byte_Level;
      V : out Byte_Level);

   --  Format a 24-bit RGB color as "#RRGGBB".
   function Format_Hex (C : Color) return String;

   --  Compute sub-component geometry inside Bounds (recommended height >= 112,
   --  width >= 260).
   function Compute_Layout (Bounds : Rect) return Picker_Layout;

   --  Hit-test a pointer coordinate against the wheel, brightness bar, or
   --  quick-pick swatch chips.
   procedure Hit_Test
     (Bounds     : Rect;
      PX, PY     : Natural;
      Part       : out Picker_Part;
      Swatch_Idx : out Natural);

   --  Apply a pointer press or drag event to (H, S, V) for the active part.
   procedure Apply_Pointer
     (Bounds  : Rect;
      Part    : Picker_Part;
      PX, PY  : Natural;
      H       : in out Hue_Degree;
      S       : in out Byte_Level;
      V       : in out Byte_Level;
      Changed : out Boolean);

   --  Render the 3D-beveled circular HSV wheel, brightness bar, live preview
   --  swatch, #RRGGBB readout, and quick-pick preset dots.
   procedure Draw
     (C       : Canvas;
      Bounds  : Rect;
      Colors  : Theme;
      H       : Hue_Degree;
      S       : Byte_Level;
      V       : Byte_Level;
      Presets : Preset_Array := Default_Presets);

end CuBit.UI.Color_Wheel;
