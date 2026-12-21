with Ada.Real_Time; use Ada.Real_Time;
with Ada.Text_IO; use Ada.Text_IO;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Icons;
with CuBit.UI.Icon_Effects;
with CuBit.UI.Stock_Icons;
with Interfaces; use Interfaces;

procedure Cache_Tests is
   package B renames CuBit.UI.Icon_Badges;
   package Art renames CuBit.UI.Icon_Catalogs;
   package R renames CuBit.UI.Icon_Ribbons;
   package FX renames CuBit.UI.Icon_Effects;
   package I renames CuBit.UI.Icons;
   package Stock renames CuBit.UI.Stock_Icons;
   use type I.Raster_Stats;
   use type Art.Codec.Decode_Status;
   type Positive_Array is array (Positive range <>) of Positive;
   Side : constant := 168;
   type Surface is array (1 .. Side * Side) of Color;
   Pixels : aliased Surface;
   Expected : Surface;
   C : constant Canvas := (addr => Pixels'Address, width => Side, height => Side, pitch => Side * 4, others => <>);
   Background : constant := 16#32486B#;
   Store : B.Cache;
   Obj : I.Icon_Object (128);
   Ctx : Art.Context (2);
   Status : Art.Codec.Decode_Status;
   Mask : FX.Mask;
   Glow : FX.Style := (Mode => FX.Aura, others => <>);
   Mark : B.Badge := (Form => B.Count, Value => 3, others => <>);
   Legend : R.Ribbon := R.Make ("JPG");
   Frames : constant := 10_000;
   Start : Time;
   First, Warm : Time_Span;

   procedure Compare (Canvas_2 : Canvas; Bounds : Rect; Badge : B.Badge) is
   begin
      Pixels := [others => Background];
      B.Draw (Canvas_2, Bounds, Badge);
      Expected := Pixels;
      Pixels := [others => Background];
      B.Draw (Canvas_2, Bounds, Badge, Store);
      if Pixels /= Expected then
         Put_Line ("Mismatch " & Badge.Form'Image & " " & B.Label (Badge, Bounds.h)
                   & " at" & Bounds.h'Image & " px, " & Badge.Position'Image);
         raise Program_Error;
      end if;
   end Compare;

   procedure Paint (X : Natural := 18; Edge : Positive := 32; Tint : Color := 0) is
   begin
      Pixels := [others => Background];
      FX.Draw_Icon (C, (X, 12, Edge, Edge), Obj, Mask, Glow, Mark, Legend,
                    Use_Tint => Tint /= 0, Tint => Tint);
   end Paint;
   procedure Check (Base, Badge, Ribbon, Builds : Natural) is
   begin
      pragma Assert (I.Raster_Counts (Obj) = (Base, Badge, Ribbon));
      pragma Assert (FX.Build_Count (Mask) = Builds);
   end Check;
begin
   Put_Line ("Bytes per 128px object" & Natural'Image (Obj'Size / 8)
             & ", two-slot catalog" & Natural'Image (Ctx'Size / 8));
   Art.Load (Ctx, Stock.Mail, Obj, Status);
   pragma Assert (Status = Art.Codec.OK);
   Start := Clock;
   Paint;
   First := Clock - Start;
   Expected := Pixels;
   Check (1, 1, 1, 1);
   Start := Clock;
   for J in 1 .. Frames loop Paint; end loop;
   Warm := Clock - Start;
   pragma Assert (Pixels = Expected);
   Check (1, 1, 1, 1);
   Put_Line ("Whole 168x168 clear + 32px decorated icon, first (s)" & To_Duration (First)'Image
             & ", cached mean (s)" & To_Duration (Warm / Frames)'Image);
   Mark.Value := 4;
   Paint;
   pragma Assert (Pixels /= Expected);
   Check (1, 2, 1, 1);
   Mark.Value := 42;
   Paint;
   Expected := Pixels;
   Mark.Value := 63;
   Paint;
   pragma Assert (Pixels = Expected); -- both compact counts read 9+
   Check (1, 3, 1, 1);
   Glow.Ink := 16#FFCC22#;
   Paint;
   pragma Assert (Pixels /= Expected);
   Check (1, 3, 1, 1);
   Paint (X => 0);
   Glow.Mode := FX.Outline;
   Paint;
   Check (1, 3, 1, 1);
   Glow.Mode := FX.Shadow;
   Glow.Opacity := 160;
   Paint;
   Check (1, 3, 1, 1);
   Legend := R.Make ("PNG");
   Paint;
   Check (1, 3, 2, 1);
   Paint (Edge => 128);
   Paint (Edge => 128);
   Check (2, 4, 3, 2);
   Paint (Edge => 128, Tint => 16#ABCDEF#);
   Check (3, 4, 3, 2);
   I.Invalidate (Obj);
   Paint (Edge => 128, Tint => 16#ABCDEF#);
   Check (4, 4, 3, 2);
   Glow := FX.No_Effect;
   Mark := B.No_Badge;
   Legend := R.No_Ribbon;
   Paint (Edge => 128, Tint => 16#ABCDEF#);
   Check (4, 4, 3, 2);

   Art.Load (Ctx, Stock.Pump, Obj, Status);
   pragma Assert (Status = Art.Codec.OK);
   Glow.Mode := FX.Aura;
   Paint (Edge => 128);
   pragma Assert (FX.Build_Count (Mask) = 3);
   for Pass in 1 .. 20 loop
      for Edge of Positive_Array'(24, 32, 128) loop
         Art.Draw (Ctx, C, (0, 0, Edge, Edge), Stock.Mail,
                   (Form => B.Count, Value => Pass, others => <>),
                   Effect => (Mode => (if Edge = 32 then FX.Aura else FX.None), others => <>));
      end loop;
   end loop;
   pragma Assert (Art.Raster_Count (Ctx) = 3 and then Art.Mask_Count (Ctx) = 1);
   for Edge of Positive_Array'(6, 12, 16, 20, 24, 32, 47, 48, 64, 128) loop
      for P in B.Anchor loop
         declare
            Box : constant Rect := (7, 9, Edge, Edge);
         begin
            for N of Positive_Array'(1, 9, 12, 99, 300) loop
               Compare (C, Box, (Form => B.Count, Position => P, Value => N, others => <>));
            end loop;
            Compare (C, Box, (Form => B.Percentage, Position => P, Level => 100, others => <>));
            Compare (C, Box, (Form => B.Percentage, Position => P, Known => False, others => <>));
            Compare (C, Box, (Form => B.Symbol, Position => P, Mark => '!', others => <>));
            Compare (C, Box, (Form => B.Dot, Position => P, others => <>));
            Compare (With_Clip (C, (13, 8, 85, 53)), (9, 7, Edge, Edge),
                     (Form => B.Dot, Position => P, others => <>));
         end;
      end loop;
   end loop;
   --  Reusing a logical label after the target density changes must still
   --  select correctly phased glyphs and respect a partial repair clip.
   declare
      V : constant Canvas := (addr => Pixels'Address, width => 100, height => 100,
         pitch => Side * 4, densityNumerator => 3, densityDenominator => 2,
         originX => 1, originY => 3, clipEnabled => True, clip => (8, 9, 75, 63), others => <>);
   begin
      for Edge of Positive_Array'(24, 64) loop
         for Offset in 0 .. 3 loop
            Compare (V, (6 + Offset, 5, Edge, Edge), (Form => B.Count, Value => 32, others => <>));
            Compare (V, (5, 6 + Offset, Edge, Edge), (Form => B.Percentage, Level => 74, others => <>));
         end loop;
      end loop;
   end;
   Put_Line ("PASS independent base, badge, ribbon and aura caches, clipping and pixel equivalence");
end Cache_Tests;
