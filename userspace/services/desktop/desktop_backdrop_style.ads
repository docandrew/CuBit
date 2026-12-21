with CuBit.Appearance;
with CuBit.QOI;
with Compositor_Image_Sampling;
with Interfaces;
-- Shared appearance policy for software and GPU wallpaper rendering: what
-- one frame draws once the appearance has been resolved against the
-- wallpaper catalog (Desktop_Wallpaper_Assets.Resolve). Contains neither
-- pixels nor authority to import them; an image is a wallpaper's catalog
-- index and the size its QOI header declared, never a compiled-in picture.
package Desktop_Backdrop_Style with SPARK_Mode, Pure is
   package A renames CuBit.Appearance;
   package S renames Compositor_Image_Sampling;
   use type A.Color_Scheme, A.Solid_Color, Interfaces.Unsigned_64;

   --  Built-in resolution-independent procedural & smart vector wallpapers
   --  rendered natively on the CPU at exact output geometry (0% idle CPU via
   --  Desktop_Wallpaper_Layers caching). None means a QOI image or flat fill.
   type Procedural_Kind is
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

   --  Quantized astronomical / time-of-day snapshot so smart wallpapers only
   --  re-render when a visible step changes (every 15 min for solar arcs,
   --  ~12 hours for lunar phase, or on season boundaries). Static procedural
   --  styles canonicalize Clock to Default_Clock so they render once per size.
   type Procedural_Clock is record
      Minute_Slot : Natural range 0 .. 95 := 40;      --  15-min bucket (10:00 default)
      Day_Of_Year : Positive range 1 .. 366 := 348;   --  1 .. 366 (Dec 14 default)
      Lunar_Step  : Natural range 0 .. 59 := 14;      --  0=New, 15=1st Q, 30=Full, 45=3rd Q
      Season      : Season_Kind := Winter;
   end record;

   Default_Clock : constant Procedural_Clock := (others => <>);

   --  A wallpaper of the catalog (Desktop_Wallpaper_Catalog.Wallpaper_Index),
   --  or none: a solid colour.
   subtype Image_Index is Natural;
   No_Image : constant Image_Index := 0;

   type Backdrop is record
      Scheme : A.Color_Scheme := A.Alloy_Light;
      --  A decoded (Ready) wallpaper, or No_Image.
      Image : Image_Index := No_Image;
      --  The image's size, from its QOI header (Desktop_Wallpaper_Store).
      Width, Height : S.Extent := 1;
      Position : A.Placement := A.Fill;
      --  Without an image: preset or custom solid colour / 2-color gradient.
      Color          : A.Solid_Color := A.Slate;
      Custom_Color   : Boolean := False;
      Primary_ARGB   : Interfaces.Unsigned_32 := 16#FF20_4058#;
      Secondary_ARGB : Interfaces.Unsigned_32 := 16#FF0F_1C2E#;
      Has_Gradient   : Boolean := False;
      Direction      : A.Gradient_Direction := A.Vertical;
      --  When /= None, rendered procedurally at exact target resolution.
      Procedural : Procedural_Kind := None;
      Clock : Procedural_Clock := Default_Clock;
   end record;
   --  The widest row a wallpaper can have (its QOI header's limit): the GPU
   --  path's upload staging must hold one.
   Widest_Row_Pixels : constant := CuBit.QOI.Maximum_Side;
   --  The flat theme colour: what a backdrop is while it has no image.
   Flat : constant Backdrop := (others => <>);

   Ocean_Color : constant := 16#FF20_4058#;
   Slate_Dark_Color : constant := 16#FF20_282E#;
   Slate_Light_Color : constant := 16#FF54_5D63#;

   function Has_Image (Style : Backdrop) return Boolean is (Style.Image /= No_Image);
   function Has_Procedural (Style : Backdrop) return Boolean is
     (Style.Procedural /= None or else Style.Has_Gradient);
   --  Canonicalize Clock to only the fields Kind actually depends on, so
   --  Desktop_Wallpaper_Layers never rebuilds a static or coarse-grained style
   --  when unrelated clock fields tick.
   function Effective_Clock (Kind : Procedural_Kind; Clock : Procedural_Clock) return Procedural_Clock is
     (case Kind is
        when Solar_Horizon =>
           (Minute_Slot => Clock.Minute_Slot, Day_Of_Year => Default_Clock.Day_Of_Year,
            Lunar_Step => Default_Clock.Lunar_Step, Season => Default_Clock.Season),
        when Orbital_Astrolabe =>
           (Minute_Slot => Default_Clock.Minute_Slot, Day_Of_Year => Default_Clock.Day_Of_Year,
            Lunar_Step => Clock.Lunar_Step, Season => Default_Clock.Season),
        when Machined_Topo =>
           (Minute_Slot => Default_Clock.Minute_Slot, Day_Of_Year => Default_Clock.Day_Of_Year,
            Lunar_Step => Default_Clock.Lunar_Step, Season => Clock.Season),
        when Daylight_Meridian =>
           (Minute_Slot => Clock.Minute_Slot, Day_Of_Year => Clock.Day_Of_Year,
            Lunar_Step => Default_Clock.Lunar_Step, Season => Default_Clock.Season),
        when others => Default_Clock);

   function Is_Leap_Year (Year : Natural) return Boolean is
     ((Year mod 4 = 0 and then Year mod 100 /= 0) or else Year mod 400 = 0);

   function Day_Of_Year_For (Year : Natural; Month : Positive; Day : Positive) return Positive is
     ((case Month is
         when 1  => 0,
         when 2  => 31,
         when 3  => 59,
         when 4  => 90,
         when 5  => 120,
         when 6  => 151,
         when 7  => 181,
         when 8  => 212,
         when 9  => 243,
         when 10 => 273,
         when 11 => 304,
         when others => 334)
      + (if Month > 2 and then Is_Leap_Year (Year) then 1 else 0)
      + (if Day <= 31 then Day else 31));

   function Season_For (Month : Positive; Day : Positive) return Season_Kind is
     (if (Month = 3 and then Day >= 20) or else Month in 4 | 5 or else (Month = 6 and then Day < 21) then Spring
      elsif (Month = 6 and then Day >= 21) or else Month in 7 | 8 or else (Month = 9 and then Day < 22) then Summer
      elsif (Month = 9 and then Day >= 22) or else Month in 10 | 11 or else (Month = 12 and then Day < 21) then Autumn
      else Winter);

   --  Synodic lunar phase (0 = New, 15 = First Quarter, 30 = Full, 45 = Last Quarter)
   --  computed in pure 64-bit integer arithmetic from the 2000-01-06 18:14 UTC New Moon.
   function Lunar_Step_For (UTC_Seconds : Interfaces.Unsigned_64) return Natural is
     (if UTC_Seconds < 947_182_440 or else UTC_Seconds > 16_000_000_000
      then Default_Clock.Lunar_Step
      else Natural
        ((((((UTC_Seconds - 947_182_440) * 1_000) mod 2_551_442_877) * 60 + 1_275_721_438)
          / 2_551_442_877) mod 60))
     with Post => Lunar_Step_For'Result <= 59;

   function Make_Clock
     (UTC_Seconds : Interfaces.Unsigned_64;
      Year : Natural; Month, Day : Positive;
      Hour, Minute : Natural) return Procedural_Clock is
     ((Minute_Slot => Natural'Min (95, (Natural'Min (23, Hour) * 60 + Natural'Min (59, Minute)) / 15),
       Day_Of_Year => Natural'Min (366, Day_Of_Year_For (Year, Month, Day)),
       Lunar_Step  => Lunar_Step_For (UTC_Seconds),
       Season      => Season_For (Month, Day)));
   --  The fill under (and around a Fit or Center) image, or the whole
   --  backdrop without one.
   function Color (Style : Backdrop) return Interfaces.Unsigned_32 is
     (if not Has_Image (Style) and then Style.Custom_Color then Style.Primary_ARGB
      elsif not Has_Image (Style) and then Style.Color = A.Ocean then Ocean_Color
      elsif Style.Scheme = A.Alloy_Dark then Slate_Dark_Color else Slate_Light_Color);
   function Placement (Value : A.Placement) return S.Placement is
     (case Value is when A.Fill => S.Fill, when A.Fit => S.Fit,
      when A.Center => S.Center);
end Desktop_Backdrop_Style;
