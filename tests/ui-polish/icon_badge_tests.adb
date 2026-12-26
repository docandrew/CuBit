with CuBit.UI_Metrics;
with Ada.Text_IO;
with Client_Canvas_Geometry;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icon_Badges; use CuBit.UI.Icon_Badges;
with CuBit.UI.Icons;
with CVIF.Codec;
with CVIF.Stock_Icons;
with CuBit.UI.Symbols;

procedure Icon_Badge_Tests is
   use type Color;
   package I renames CuBit.UI.Icons;
   function Unread (N : Natural) return Badge is (Form => Count, Value => N, others => <>);
   function Charge (N : Percent) return Badge is (Form => Percentage, Level => N, others => <>);
   Signal : constant Badge := (Form => Percentage, Level => 75, Compact => Omit, others => <>);
   Unknown : constant Badge := (Form => Percentage, Known => False, others => <>);
   Base : constant Color := 16#F1F4F7#;
   type Image is array (0 .. 159, 0 .. 199) of Color;
   Pixels : aliased Image := [others => [others => Base]];
   Reference : Image;
   C : Canvas := (addr => Pixels'Address, width => 100, height => 80, pitch => 800, others => <>);
   Obj : I.Icon_Object (32);
   R : constant Rect := (8, 8, 24, 24);
   Margin : constant Natural := Extra_Width (Charge (0), 24);

   procedure Check_Clip (Item : Badge; Edge : Positive) is
      Icon : constant Rect := (8, 8, Edge, Edge);
      Extra : constant Natural := Extra_Width (Item, Edge);
      Clip : constant Rect := (11, 13, Edge + Extra - 7, Edge - 9);
      function Scale (X : Natural) return Natural is
        (Client_Canvas_Geometry.Relative (0, X, C.densityNumerator, C.densityDenominator));
      Painted : Boolean := False;
   begin
      Pixels := [others => [others => Base]];
      Draw (C, Icon, Item);
      Reference := Pixels;
      Pixels := [others => [others => Base]];
      Draw (With_Clip (C, Clip), Icon, Item);
      for Y in Pixels'Range (1) loop
         for X in Pixels'Range (2) loop
            if Reference (Y, X) /= Base then
               Painted := True;
               pragma Assert (X in Scale (Icon.x) .. Scale (Icon.x + Edge + Extra) - 1
                              and Y in Scale (Icon.y) .. Scale (Icon.y + Edge) - 1);
               if Extra > 0 then
                  pragma Assert (X >= Scale (Icon.x + Edge));
               end if;
            end if;
            pragma Assert (Pixels (Y, X) =
              (if X in Scale (Clip.x) .. Scale (Clip.x + Clip.w) - 1
                 and Y in Scale (Clip.y) .. Scale (Clip.y + Clip.h) - 1
               then Reference (Y, X) else Base));
         end loop;
      end loop;
      pragma Assert (Painted);
   end Check_Clip;
begin
   pragma Assert (Label (Unread (0), 24) = "" and Label (Unread (9), 24) = "9");
   pragma Assert (Label (Unread (10), 24) = "9+" and Label (Unread (10), 48) = "10");
   pragma Assert (Label (Unread (Natural'Last), 64) = "99+");
   pragma Assert (Label ((Form => Count, Limit => 5, Value => 6, others => <>), 64) = "5+");
   pragma Assert (Label (Signal, 24) = "" and Label (Signal, 64) = "75%");
   pragma Assert (Label (Unknown, 24) = "--%" and Label (Charge (0), 24) = "0%");
   pragma Assert (Extra_Width (Unknown, 24) = Margin and Extra_Width (Signal, 24) = 0);
   for N in Percent loop
      pragma Assert (Extra_Width (Charge (N), 24) = Margin and Extra_Width (Charge (N), 48) = 0);
      pragma Assert (UI_Text_Width (Label (Charge (N), 24)) <= Margin - CuBit.UI_Metrics.Space_S);
   end loop;
   for E in 0 .. 5 loop
      Draw (C, (0, 0, E, E), Unread (1));
   end loop;
   Draw (C, R, Unread (0));
   Draw (C, R, Signal);
   Draw (C, (Natural'Last, 0, 24, 24), Unread (1));
   pragma Assert (Pixels = Image'[others => [others => Base]]);

   declare
      use type CVIF.Codec.Decode_Status;
      Pack   : CVIF.Codec.Pack_View;
      Status : CVIF.Codec.Decode_Status;
   begin
      CVIF.Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      pragma Assert (Status = CVIF.Codec.OK);
      I.Load_From_Pack_Index (Obj, CuBit.UI.Symbols.Bytes, Pack, CVIF.Stock_Icons.Mail, Status);
      pragma Assert (Status = CVIF.Codec.OK);
   end;
   I.Draw_Icon (C, R, Obj);
   Reference := Pixels;
   declare
      Cache : constant ARGB_Bitmap := Obj.Cache;
   begin
      for N in reverse 0 .. 12 loop
         Pixels := [others => [others => Base]];
         I.Draw_Icon (C, R, Obj, Badge => Unread (N));
         pragma Assert ((Pixels = Reference) = (N = 0));
         pragma Assert (not Obj.Dirty and Obj.Cached_Edge = 24 and Obj.Cache = Cache);
      end loop;
      Pixels := [others => [others => Base]];
      I.Draw_Icon (C, R, Obj, Badge => Charge (73));
      pragma Assert (Pixels = Reference);
      Pixels := [others => [others => Base]];
      I.Draw_Icon (C, (8, 8, 24 + Margin, 24), Obj, Badge => Charge (73));
      Draw (Canvas'(C with delta addr => Reference'Address), R, Charge (73));
      pragma Assert (Pixels = Reference);
      --  The 64 px path exceeds the object's cache.
      Pixels := [others => [others => Base]];
      I.Draw_Icon (C, (8, 8, 64, 64), Obj, Badge => Unread (42));
      Reference := Pixels;
      Pixels := [others => [others => Base]];
      I.Draw_Icon (C, (8, 8, 64, 64), Obj);
      pragma Assert (Pixels /= Reference and Obj.Cache = Cache);
   end;
   for N in 4 .. 8 loop
      C.densityNumerator := N;
      C.densityDenominator := 4;
      for P in Anchor loop
         Check_Clip ((Form => Count, Position => P, Value => 123, others => <>), 24);
         Check_Clip ((Form => Dot, Position => P, others => <>), 16);
         Check_Clip ((Form => Symbol, Mark => '!', Position => P, others => <>), 32);
      end loop;
      Check_Clip (Unknown, 24);
      Check_Clip (Charge (100), 24);
      Check_Clip (Charge (100), 48);
      Check_Clip (Signal, 64);
   end loop;
   --  Cached Reading badges up to 8 chars (e.g. Deskbar "1024 ppm") must never
   --  overflow Short_Run and oversized caller strings must truncate cleanly.
   declare
      Read_Cache : Cache;
      B8         : constant Badge := Make_Reading ("1024 ppm");
      Over       : constant Badge := Make_Reading ("1234567890");
   begin
      C.densityNumerator := 1;
      C.densityDenominator := 1;
      pragma Assert (Label (B8, 20) = "1024 ppm");
      pragma Assert (Label (Over, 20) = "12345678");
      pragma Assert (Extra_Width (B8, 20) > 0);
      Draw (C, (8, 8, 20, 20), B8, Read_Cache);
      Draw (C, (8, 8, 20, 20), B8, Read_Cache);
      pragma Assert (Raster_Count (Read_Cache) = 1);
      Draw (C, (8, 8, 20, 20), Over, Read_Cache);
      pragma Assert (Raster_Count (Read_Cache) = 2);
   end;
   Ada.Text_IO.Put_Line ("Icon badges passed: labels, cache, compact placement and 95 clipped renders");
end Icon_Badge_Tests;
