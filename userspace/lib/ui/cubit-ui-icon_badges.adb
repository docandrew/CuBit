------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Icon_Badges is
   function Number (N : Natural) return String is
      S : constant String := N'Image;
   begin
      return S (S'First + 1 .. S'Last);
   end Number;

   function Label (Item : Badge; Edge : Natural) return String is
   begin
      case Item.Form is
         when Count =>
            declare
               Cap : constant Positive :=
                 (if Edge < Large_Edge then Positive'Min (9, Item.Limit) else Item.Limit);
            begin
               return (if Item.Value = 0 then ""
                       elsif Item.Value > Cap then Number (Cap) & "+"
                       else Number (Item.Value));
            end;
         when Percentage =>
            return (if Edge < Large_Edge and then Item.Compact = Omit then ""
                    elsif Item.Known then Number (Item.Level) & "%" else "--%");
         when Symbol => return [1 => Item.Mark];
         when None | Dot => return "";
      end case;
   end Label;

   Gap : constant := CuBit.UI_Metrics.Space_S;
   function Extra_Width (Item : Badge; Edge : Natural) return Natural is
     (if Item.Form = Percentage and then Item.Compact = Beside and then Edge in 1 .. Large_Edge - 1
      then Gap + UI_Text_Width ("100%") else 0);

   --  Distance to the nearest point on the capsule's centre line, in
   --  half pixels. A one-pixel coverage ramp smooths each rim. The size
   --  is bounded by the short label and the two toolkit font sizes.
   procedure Capsule (C : Canvas; R : Rect; Fill : Color) is
      Rim : constant Color := 16#142332#;
      H : constant Positive := R.h;
      Light : constant Color := Blend (16#FFFFFF#, Fill, 78);
      Dark  : constant Color := Blend (16#000000#, Fill, 54);
      function Coverage (Square, Diameter : Natural) return Unsigned_8 is
         Outer : constant Natural := (Diameter + 1) ** 2;
      begin
         if Square >= Outer then
            return 0;
         end if;
         return Unsigned_8 (Natural'Min (255, (Outer - Square) * 255 / (4 * Diameter)));
      end Coverage;
   begin
      for Y in 0 .. H - 1 loop
         declare
            DY : constant Integer := 2 * Y + 1 - H;
            Shade : constant Color := Blend (Dark, Light, Unsigned_8 (255 * Y / (H - 1)));
         begin
            for X in 0 .. R.w - 1 loop
               declare
                  DX : constant Natural := Integer'Max (0, H - 1 - 2 * Natural'Min (X, R.w - 1 - X));
                  D2 : constant Natural := DX * DX + DY * DY;
                  Alpha : constant Unsigned_8 := Coverage (D2, H);
               begin
                  if Alpha /= 0 then
                     Blend_Pixel (C, R.x + X, R.y + Y, Blend (Shade, Rim, Coverage (D2, H - 2)), Alpha);
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Capsule;

   procedure Draw (C : Canvas; Icon : Rect; Item : Badge) is
      Edge : constant Natural := Natural'Min (Icon.w, Icon.h);
      Large : constant Boolean := Edge >= Large_Edge;
      Size : constant Text_Size := (if Large then Body_Size else Superscript_Size);
      Text : constant String := Label (Item, Edge);
      Box : Rect;
   begin
      if Edge = 0 or else (Text = "" and Item.Form /= Dot)
        or else Icon.x > Natural'Last - Icon.w or else Icon.y > Natural'Last - Icon.h
      then
         return;
      end if;
      if Item.Form = Percentage and then not Large then
         declare
            Extra : constant Natural := Extra_Width (Item, Edge);
            W : constant Natural := UI_Text_Width (Text);
         begin
            if Icon.x + Icon.w <= Natural'Last - Extra and then W + Gap <= Extra then
               Box := (Icon.x + Icon.w + Gap, Icon.y, Extra - Gap, Icon.h);
               Draw_UI_Text_Transparent
                 (With_Clip (C, Box), Box.x + Box.w - W, Box.y + Sub_Clamp (Box.h, UI_Text_Height) / 2,
                  Text, Item.Side_Ink);
            end if;
         end;
         return;
      end if;
      declare
         TW : constant Natural := Styled_Text_Width (Text, Emphasis_Face, Size);
         TH : constant Natural := Styled_Line_Height (Emphasis_Face, Size);
         H : constant Natural := (if Item.Form = Dot then (if Large then 14 else 8)
                                  elsif Large then 24
                                  elsif Item.Position = Center then 16 else 14);
         Pad : constant Natural := (if Large then Natural'Min (10, Sub_Clamp (Icon.w, TW)) else 4);
         W : constant Natural := Natural'Max (H, TW + Natural'Max (4, Pad));
         P : constant Anchor := Item.Position;
      begin
         if Edge < 6 then
            return;
         end if;
         --  A tiny slot still indicates activity, without clipping a digit.
         if W > Icon.w or else H > Icon.h then
            Box.w := Natural'Min (Edge, 8);
            Box.h := Box.w;
         else
            Box.w := W;
            Box.h := H;
         end if;
         Box.x := Icon.x + (case P is
            when Top_Left | Bottom_Left => 0, when Center => (Icon.w - Box.w) / 2,
            when others => Icon.w - Box.w);
         Box.y := Icon.y + (case P is
            when Top_Left | Top_Right => 0, when Center => (Icon.h - Box.h) / 2,
            when others => Icon.h - Box.h);
         Capsule (C, Box, Item.Fill);
         if Text /= "" and then Box.w = W and then Box.h = H then
            Draw_Styled_Text_Transparent
              (With_Clip (C, Box), Box.x + (W - TW) / 2, Box.y + Sub_Clamp (H, TH) / 2,
               Text, Item.Ink, Emphasis_Face, Size);
         end if;
      end;
   end Draw;
end CuBit.UI.Icon_Badges;
