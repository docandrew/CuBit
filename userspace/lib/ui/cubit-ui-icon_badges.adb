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

   function Make_Reading (Text : String; Ink : Color := 16#192531#) return Badge is
      Buf : Reading_Text := [others => ' '];
      Len : Reading_Length := 0;
   begin
      for C of Text loop
         exit when Len = Reading_Length'Last;
         if Character'Pos (C) in 32 .. 126 then
            Len := Len + 1;
            Buf (Len) := C;
         end if;
      end loop;
      return (Form => Reading, Text => Buf, Length => Len, Reading_Ink => Ink, others => <>);
   end Make_Reading;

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
         when Reading => return Item.Text (1 .. Item.Length);
         when None | Dot => return "";
      end case;
   end Label;

   Gap : constant := CuBit.UI_Metrics.Space_S;
   Pill_Overlap_Max : constant := 12;

   function Compact_Pill_Extra (Edge : Natural) return Natural is
      Max_W   : constant Natural :=
        Styled_Text_Width ("100%", Emphasis_Face, Superscript_Size) + 6;
      Overlap : constant Natural := Natural'Min (Edge / 2, Pill_Overlap_Max);
   begin
      return (if Max_W > Overlap then Max_W - Overlap else 0);
   end Compact_Pill_Extra;

   function Extra_Width (Item : Badge; Edge : Natural) return Natural is
     (if Item.Form = Percentage and then Edge in 1 .. Large_Edge - 1 then
        (case Item.Compact is
            when Beside => Gap + UI_Text_Width ("100%"),
            when Pill   => Compact_Pill_Extra (Edge),
            when Omit   => 0)
      elsif Item.Form = Reading and then Item.Length > 0 and then Edge in 1 .. Large_Edge - 1 then
        Gap + UI_Text_Width (Item.Text (1 .. Item.Length))
      else 0);

   --  Distance to the nearest point on the capsule's centre line, in
   --  half pixels. A one-pixel coverage ramp smooths each rim. The size
   --  is bounded by the short label and the two toolkit font sizes.
   procedure Capsule (C : Canvas; R : Rect; Fill : Color; Store : access Cache) is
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
                  if Store /= null then
                     Store.Pill (Y, X) := Shift_Left (Color (Alpha), 24) or
                       Blend (Shade, Rim, Coverage (D2, H - 2));
                  elsif Alpha /= 0 then
                     Blend_Pixel (C, R.x + X, R.y + Y, Blend (Shade, Rim, Coverage (D2, H - 2)), Alpha);
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Capsule;

   procedure Paint (C : Canvas; Icon : Rect; Item : Badge; Store : access Cache) is
      Edge : constant Natural := Natural'Min (Icon.w, Icon.h);
      Large : constant Boolean := Edge >= Large_Edge;
      Size : constant Text_Size := (if Large then Body_Size else Superscript_Size);
      Text : constant String := Label (Item, Edge);
      Box : Rect;
      procedure Finish (With_Text, Side : Boolean; X, Y : Natural) is
         procedure Lettering (Target : Canvas; DX, DY : Natural; Ink : Color) is
         begin
            if Side then
               Draw_UI_Text_Transparent (Target, DX + X, DY, Text, Ink);
            else
               Draw_Styled_Text_Transparent (Target, DX + X, DY, Text, Ink, Emphasis_Face, Size);
            end if;
         end Lettering;
         Ink : constant Color :=
           (if Side then
              (if Item.Form = Reading then Item.Reading_Ink else Item.Side_Ink)
            else Item.Ink);
      begin
         if Store = null then
            if not Side then Capsule (C, Box, Item.Fill, null); end if;
            if With_Text then Lettering (With_Clip (C, Box), Box.x, Box.y + Y, Ink); end if;
            return;
         end if;
         if not Side and then (Box.w > Store.Pill'Length (2) or else Box.h > Store.Pill'Length (1)) then
            Store.Width := 0;
            return;
         end if;
         if not Side then Capsule (C, Box, Item.Fill, Store); end if;
         if With_Text then
            if Text'Length > Store.Run'Length then
               Store.Width := 0;
               return;
            end if;
            Store.Face := (if Side then Interface_Face else Emphasis_Face);
            Store.Size := (if Side then Body_Size else Size);
            Prepare_Run (Store.Run, Text, Store.Face, Store.Size);
            Store.Ink := Ink;
            Store.X := X;
            Store.Y := Y;
         end if;
         Store.Box := (Box.x - Icon.x, Box.y - Icon.y, Box.w, Box.h);
         Store.Side := Side;
         Store.Lettered := With_Text;
      end Finish;
   begin
      if Edge = 0 or else (Text = "" and Item.Form /= Dot)
        or else Icon.x > Natural'Last - Icon.w or else Icon.y > Natural'Last - Icon.h
      then
         return;
      end if;
      if (Item.Form = Percentage or else Item.Form = Reading) and then not Large then
         if Item.Form = Percentage and then Item.Compact = Pill then
            declare
               Extra   : constant Natural := Extra_Width (Item, Edge);
               Total_W : constant Natural := Icon.w + Extra;
               TW      : constant Natural := Styled_Text_Width (Text, Emphasis_Face, Superscript_Size);
               TH      : constant Natural := Styled_Line_Height (Emphasis_Face, Superscript_Size);
               H       : constant Natural := Natural'Min (15, Natural'Max (14, TH + 4));
               W       : constant Natural := Natural'Max (H, TW + 6);
               Overlap : constant Natural := Natural'Min (Edge / 2, Pill_Overlap_Max);
            begin
               if Edge < 6 or else Icon.x > Natural'Last - Total_W then
                  return;
               end if;
               Box.w := Natural'Min (W, Total_W);
               Box.h := Natural'Min (H, Icon.h);
               case Item.Position is
                  when Top_Left | Bottom_Left =>
                     Box.x := Icon.x;
                  when Center =>
                     Box.x := Icon.x + Sub_Clamp (Total_W, Box.w) / 2;
                  when others =>
                     --  Hug the icon's right half closely so short labels ("5%")
                     --  stay attached to the icon while longer labels ("100%")
                     --  stay strictly inside Icon.w + Extra_Width.
                     Box.x := Icon.x + Natural'Min
                       (Sub_Clamp (Icon.w, Overlap), Sub_Clamp (Total_W, Box.w));
               end case;
               Box.y := Icon.y + (case Item.Position is
                  when Top_Left | Top_Right => 0,
                  when Center               => Sub_Clamp (Icon.h, Box.h) / 2,
                  when others               => Sub_Clamp (Icon.h, Box.h));
               Finish (Text /= "" and then Box.w = W and then Box.h = H, False,
                       Sub_Clamp (Box.w, TW) / 2, Sub_Clamp (Box.h, TH) / 2);
            end;
            return;
         end if;
         declare
            Extra : constant Natural := Extra_Width (Item, Edge);
            W : constant Natural := UI_Text_Width (Text);
         begin
            if Icon.x + Icon.w <= Natural'Last - Extra and then W + Gap <= Extra then
               Box := (Icon.x + Icon.w + Gap, Icon.y, Extra - Gap, Icon.h);
               Finish (True, True, Box.w - W, Sub_Clamp (Box.h, UI_Text_Height) / 2);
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
         Finish (Text /= "" and then Box.w = W and then Box.h = H, False,
                 Sub_Clamp (W, TW) / 2, Sub_Clamp (H, TH) / 2);
      end;
   end Paint;

   procedure Draw (C : Canvas; Icon : Rect; Item : Badge) is
   begin
      Paint (C, Icon, Item, null);
   end Draw;

   procedure Draw (C : Canvas; Icon : Rect; Item : Badge; Store : in out Cache) is
      Key : Badge := Item;
      R : Rect renames Store.Box;
   begin
      if Item.Form = None or else Icon.w = 0 or else Icon.h = 0
        or else Icon.x > Natural'Last - Icon.w or else Icon.y > Natural'Last - Icon.h
      then
         return;
      end if;
      if Key.Form = Count then
         Key.Value := Natural'Min (Key.Value, 1 +
           (if Natural'Min (Icon.w, Icon.h) < Large_Edge then Natural'Min (9, Key.Limit) else Key.Limit));
      elsif Key.Form = Percentage and then not Key.Known then
         Key.Level := 0;
      end if;
      if Key /= Store.Key or else Store.Width /= Icon.w or else Store.Height /= Icon.h then
         Store.Box := (others => 0);
         Store.Key := Key;
         Store.Width := Icon.w;
         Store.Height := Icon.h;
         Paint (C, (0, 0, Icon.w, Icon.h), Key, Store'Access);
         if Store.Width = 0 then
            Draw (C, Icon, Item);
            return;
         end if;
         if Store.Builds < Natural'Last then Store.Builds := Store.Builds + 1; end if;
      end if;
      if Is_Empty (R) or else R.x > Natural'Last - Icon.x or else R.y > Natural'Last - Icon.y then return; end if;
      if not Store.Side then
         Draw_Bitmap_Region (C, Icon.x + R.x, Icon.y + R.y, Store.Pill, R.w, R.h);
      end if;
      if Store.Lettered then
         declare
            Box : constant Rect := (Icon.x + R.x, Icon.y + R.y, R.w, R.h);
         begin
            if Box.x <= Natural'Last - Box.w and then Box.y <= Natural'Last - Box.h then
               Draw_Run (With_Clip (C, Box), Box.x + Store.X, Box.y + Store.Y, Store.Run,
                         Store.Ink, Store.Face, Store.Size);
            end if;
         end;
      end if;
   end Draw;
end CuBit.UI.Icon_Badges;
