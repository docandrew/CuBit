with Ada.Real_Time; use Ada.Real_Time;
with Ada.Text_IO; use Ada.Text_IO;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Icons;
with CuBit.UI.Node_Graphs;
with CuBit.UI.Vector_Icons;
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
   --  Compare logical drawing with an independently positioned physical render.
   --  Odd origins make rounding (x + width) distinct from rounding width.
   declare
      Disc : constant Vector_Icons.Command_Array :=
        [(Kind => Vector_Icons.Shape_Circle, X => 192, Y => 192,
          Radius => 160, C0 => 16#F2B338#, others => <>)];
      Small : I.Icon_Object (16);
      Row : I.Icon_Object (24);
      Tile : I.Icon_Object (32);
      Card : I.Icon_Object (36);
      Hero : I.Icon_Object (48);
      Large : I.Icon_Object (64);
      View : Canvas := (addr => Pixels'Address, width => 80, height => 80,
        pitch => Side * 4, densityDenominator => 4, originX => 1, originY => 3,
        clipEnabled => True, clip => (10, 11, 50, 31), others => <>);
      function Boundary (Origin, V : Natural) return Natural is
        (((Origin + V) * View.densityNumerator + 3) / 4
        - (Origin * View.densityNumerator + 3) / 4);
      procedure Check_Size (Image : in out I.Icon_Object; Size : Positive) is
         Box : constant Rect := (7, 8, Size, Size);
         X : constant Natural := Boundary (1, Box.x);
         Y : constant Natural := Boundary (3, Box.y);
         N : constant Positive := Natural'Min (Boundary (1, Box.x + Size) - X,
                                                Boundary (3, Box.y + Size) - Y);
         L : constant Natural := Boundary (1, 10);
         U : constant Natural := Boundary (3, 11);
         Clip : constant Rect := (L, U, Boundary (1, 60) - L, Boundary (3, 42) - U);
         Builds : Natural := 0;
      begin
         Pixels := [others => Background];
         I.Draw_Icon (With_Clip (C, Clip), (X, Y, N, N), Obj);
         Expected := Pixels;
         pragma Assert (Expected /= Surface'[others => Background]);
         for Pass in 1 .. 2 loop
            Pixels := [others => Background];
            I.Draw_Icon (View, Box, Image);
            pragma Assert (Pixels = Expected);
            if Pass = 1 then Builds := Image.Base_Builds;
            else pragma Assert (Image.Base_Builds = Builds); end if;
         end loop;
         Pixels := [others => Background];
         Art.Draw (Ctx, View, Box, Stock.House);
         pragma Assert (Pixels = Expected);
         Pixels := [others => Background];
         Vector_Icons.Draw_Icon (View, Box, Image.Program);
         pragma Assert (Pixels = Expected);
      end Check_Size;
   begin
      Art.Load (Ctx, Stock.House, Obj, Status);
      Art.Load (Ctx, Stock.House, Small, Status);
      Art.Load (Ctx, Stock.House, Row, Status);
      Art.Load (Ctx, Stock.House, Tile, Status);
      Art.Load (Ctx, Stock.House, Card, Status);
      Art.Load (Ctx, Stock.House, Hero, Status);
      Art.Load (Ctx, Stock.House, Large, Status);
      Put_Line ("Bytes per 48-unit hero" & Natural'Image (Hero'Size / 8));
      for Scale in 4 .. 8 loop
         View.densityNumerator := Scale;
         Check_Size (Small, 16);
         Check_Size (Row, 24);
         Check_Size (Tile, 31);
         Check_Size (Card, 36);
         Check_Size (Hero, 48);
         Check_Size (Large, 64);
      end loop;
      I.Invalidate (Small);
      Check_Size (Small, 16);
      pragma Assert (Small.Base_Builds = 6);
      Pixels := [others => Background];
      I.Draw_Icon (View, (7, 8, 16, 16), Small, Enabled => False);
      pragma Assert (Small.Base_Builds = 6 and then Pixels /= Expected);
      Pixels := [others => Background];
      I.Load_Commands (Obj, Disc);
      I.Draw_Icon (C, (20, 24, 32, 32), Obj);
      Expected := Pixels;
      Pixels := [others => Background];
      Vector_Icons.Draw_Icon (View, (10, 12, 16, 16), Disc);
      pragma Assert (Pixels = Expected);
   end;

   --  A 24-unit Deskbar icon at 2x needs an ordinary 48px cache slot.
   --  Its percentage still goes beside it, including after a value change.
   declare
      View : constant Canvas := (addr => Pixels'Address, width => Side/2, height => Side/2,
         pitch => Side * 4, densityNumerator => 2, others => <>);
      Charge : B.Badge := (Form => B.Percentage, Level => 73, others => <>);
      Width : constant Natural := 24 + B.Extra_Width (Charge, 24);
      Before : constant Natural := Art.Raster_Count (Ctx);
   begin
      Art.Load (Ctx, Stock.Bat_075, Obj, Status);
      for Level in 73 .. 74 loop
         Charge.Level := Level;
         Pixels := [others => Background];
         I.Draw_Icon (C, (4, 8, 48, 48), Obj);
         B.Draw (View, (2, 4, 24, 24), Charge);
         Expected := Pixels;
         Pixels := [others => Background];
         Art.Draw (Ctx, View, (2, 4, Width, 24), Stock.Bat_075, Badge => Charge);
         pragma Assert (Pixels = Expected);
         Art.Draw (Ctx, View, (2, 36, 24, 24), Stock.Wifi_4);
      end loop;
      pragma Assert (Art.Raster_Count (Ctx) = Before + 2);
   end;

   --  The 48-unit Models hero and a second stock symbol must coexist
   --  at 2x. Decorative layers must see the same 96px silhouette.
   declare
      View : constant Canvas := (addr => Pixels'Address, width => Side/2, height => Side/2,
         pitch => Side * 4, densityNumerator => 2, others => <>);
      Hero : I.Icon_Object (48);
      Box : constant Rect := (14, 14, 48, 48);
      Physical : constant Rect := (28, 28, 96, 96);
      Label : constant R.Ribbon := R.Make ("GGUF");
      Before : constant Natural := Art.Raster_Count (Ctx);
      M : FX.Mask;
   begin
      Art.Load (Ctx, Stock.House, Hero, Status);
      Art.Load (Ctx, Stock.House, Obj, Status);
      Pixels := [others => Background];
      FX.Draw_Icon (C, Physical, Obj, Mask, Glow, Ribbon => Label);
      Expected := Pixels;
      for Pass in 1 .. 3 loop
         Pixels := [others => Background];
         FX.Draw_Icon (View, Box, Hero, M, Glow, Ribbon => Label);
         pragma Assert (Pixels = Expected);
         Pixels := [others => Background];
         Art.Draw (Ctx, View, Box, Stock.House, Ribbon => Label, Effect => Glow);
         pragma Assert (Pixels = Expected);
         Art.Draw (Ctx, View, Box, Stock.Mail);
      end loop;
      pragma Assert (Art.Raster_Count (Ctx) = Before + 2);
      pragma Assert (FX.Hit (Hero, 24, 24) and then not FX.Hit (Hero, 0, 0)
                     and then not FX.Hit (Hero, 48, 24));
      pragma Assert (I.Raster_Counts (Hero) = (1, 0, 1) and then FX.Build_Count (M) = 1);
      Start := Clock;
      for Pass in 1 .. Frames loop
         Pixels := [others => Background];
         I.Draw_Icon (View, Box, Hero);
      end loop;
      Warm := Clock - Start;
      pragma Assert (Hero.Base_Builds = 1);
      Put_Line ("168x168 clear + cached 96px hero, mean (s)" & To_Duration (Warm / Frames)'Image);
      for Pass in 1 .. 2 loop
         I.Draw_Icon (View, Box, Hero, Use_Tint => True, Tint => 16#3399AA#);
      end loop;
      pragma Assert (Hero.Base_Builds = 2);
      I.Invalidate (Hero);
      pragma Assert (not FX.Hit (Hero, 24, 24));
      I.Draw_Icon (View, Box, Hero, Use_Tint => True, Tint => 16#3399AA#);
      pragma Assert (Hero.Base_Builds = 3);
      I.Draw_Icon (C, Box, Hero);
      I.Draw_Icon (View, Box, Hero, Use_Tint => True, Tint => 16#3399AA#);
      pragma Assert (Hero.Base_Builds = 4);
   end;

   --  Procedural renderers reuse their raster until size or content changes.
   declare
      package V renames CuBit.UI.Vector_Icons;
      package G renames CuBit.UI.Node_Graphs;
      Store : V.Raster_Cache (V.Cache_Size (36));
      View : constant Canvas := (addr => Pixels'Address, width => Side/2, height => Side/2,
         pitch => Side * 4, densityNumerator => 2, others => <>);
      Builds : Natural := 0;
      Box : constant Rect := (8, 10, 36, 36);
      procedure Render (Edge : Positive; Image : out ARGB_Bitmap) is
      begin
         Builds := Builds + 1;
         V.Rasterize (Obj.Program, Edge, Image);
      end Render;
      procedure Draw is new V.Draw_Cached (Render);
   begin
      Pixels := [others => Background];
      I.Draw_Icon (C, (16, 20, 72, 72), Obj);
      Expected := Pixels;
      for Pass in 1 .. 2 loop
         Pixels := [others => Background];
         Draw (View, Box, Store);
         pragma Assert (Pixels = Expected and then Builds = 1);
      end loop;
      Draw (C, Box, Store);
      V.Invalidate (Store);
      Draw (C, Box, Store);
      pragma Assert (Builds = 3);
      for Kind in G.Node_Icon loop
         Pixels := [others => Background];
         G.Draw_Icon (View, 8, 10, Kind, 16#287ABB#);
         Expected := Pixels;
         pragma Assert (Expected /= Surface'[others => Background]);
         Pixels := [others => Background];
         G.Draw_Icon (View, 8, 10, Kind, 16#287ABB#);
         pragma Assert (Pixels = Expected);
      end loop;
   end;

   Put_Line ("PASS independent base, badge, ribbon and aura caches, clipping and pixel equivalence");
end Cache_Tests;
