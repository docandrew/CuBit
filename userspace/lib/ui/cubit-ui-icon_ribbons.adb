with CuBit.Fonts;
package body CuBit.UI.Icon_Ribbons is
   package F renames CuBit.Fonts;
   function Valid (Text : String) return Boolean is
     (Text'Length in 1 .. 4 and then (for all Ch of Text => Ch in ' ' .. '~')
      and then (for some Ch of Text => Ch /= ' '));

   function Make (Text : String; Fill : Theme_Color := Default_Fill;
                  Position : Placement := Bottom) return Ribbon is
      R : Ribbon;
   begin
      if Valid (Text) then
         R.Text (1 .. Text'Length) := Text;
         R.Length := Text'Length;
         R.Fill := Fill;
         R.Position := Position;
      end if;
      return R;
   end Make;

   --  Each octal digit is one 3-pixel scanline. Pixel-hinted capitals
   --  and digits keep four-character legends distinct down to 16 px.
   function Mini (Ch : Character) return Natural is
     (case Ch is
         when 'A' => 8#25755#, when 'B' => 8#65656#, when 'C' => 8#34443#,
         when 'D' => 8#65556#, when 'E' => 8#74647#, when 'F' => 8#74644#,
         when 'G' => 8#34553#, when 'H' => 8#55755#, when 'I' => 8#72227#,
         when 'J' => 8#11152#, when 'K' => 8#55655#, when 'L' => 8#44447#,
         when 'M' => 8#57755#, when 'N' => 8#57775#, when 'O' => 8#25552#,
         when 'P' => 8#65644#, when 'Q' => 8#25573#, when 'R' => 8#65655#,
         when 'S' => 8#34216#, when 'T' => 8#72222#, when 'U' => 8#55557#,
         when 'V' => 8#55552#, when 'W' => 8#55775#, when 'X' => 8#55255#,
         when 'Y' => 8#55222#, when 'Z' => 8#71247#, when '0' => 8#75557#,
         when '1' => 8#26227#, when '2' => 8#61247#, when '3' => 8#61216#,
         when '4' => 8#55711#, when '5' => 8#74616#, when '6' => 8#34652#,
         when '7' => 8#71122#, when '8' => 8#25252#, when '9' => 8#25316#,
         when '+' => 8#02720#, when '-' => 8#00700#, when others => 0);

   procedure Paint (Image : out ARGB_Bitmap; Item : Ribbon) is
      W : constant Positive := Image'Length (2);
      H : constant Positive := Image'Length (1);
      Ink : constant Color := 16#FF00_0000#;
      Rim : constant Color := 16#13223B#;
      Hi : constant Color := Blend (16#FFFFFF#, Item.Fill, 59);
      Lo : constant Color := Blend (16#041125#, Item.Fill, 83);
      N : constant Positive := Item.Length;
      Tiny : constant Boolean := W <= 23;
      GH : constant Positive := (if Tiny then 5 else (H * 55 + 50) / 100);
      Gap : constant Positive := (if Tiny then 1 else Positive'Max (1, GH / 5));
      GW : constant Positive := (if Tiny then 3 else
         Positive'Min ((GH * 4 + 2) / 5, (W - W / 5 - Gap * (N - 1)) / N));
      Left : constant Natural := (W - N * GW - (N - 1) * Gap) / 2;
      Top_Y : constant Natural := (H - GH + 1) / 2;
      Radius : constant Positive := Positive'Max (1, H / 6);
      procedure Letter (Ch : Character; X0 : Natural) is
         Mask : constant Natural := Mini (Ch);
      begin
         if Ch = ' ' then return; end if;
         if Tiny and then Mask /= 0 then
            for Y in 0 .. 4 loop
               for X in 0 .. 2 loop
                  if (Mask / (2 ** (14 - (Y * 3 + X)))) mod 2 = 1 then
                     Image (Top_Y + Y, X0 + X) := 16#FFFF_FFFF#;
                  end if;
               end loop;
            end loop;
         else
            declare
               G : constant F.Glyph_Access := F.Get (F.Sans_Semibold, Ch, F.Double_Size);
               SW : constant Natural := Natural (G.Ink_Width);
               SH : constant Natural := Natural (G.Ink_Height);
               --  Fit ink, retaining narrow letters and punctuation.
               DW : constant Positive := Positive'Min (GW, Natural'Max (1, (SW * GH + 11) / 22));
               DH : constant Positive := Positive'Min (GH, Natural'Max (1, (SH * GH + 11) / 22));
               DX : constant Natural := X0 + (GW - DW) / 2;
               DY : constant Natural := Top_Y + (if Ch in '-' | '+' | '=' then (GH - DH) / 2 else GH - DH);
            begin
               if SW = 0 or SH = 0 then return; end if;
               for Y in 0 .. DH - 1 loop
                  for X in 0 .. DW - 1 loop
                     declare
                        A : Natural := 0;
                        P : Color renames Image (DY + Y, DX + X);
                     begin
                        for J in 0 .. 1 loop
                           for I in 0 .. 1 loop
                              A := A + Natural (G.Alpha
                                (Natural (G.Ink_Top) + (4 * Y + 2 * J + 1) * SH / (4 * DH),
                                 Natural (G.Ink_Left) + (4 * X + 2 * I + 1) * SW / (4 * DW)));
                           end loop;
                        end loop;
                        P := Ink or Blend (16#FFFFFF#, P, Unsigned_8 (Natural'Min (255, (A * 5 + 8) / 16)));
                     end;
                  end loop;
               end loop;
            end;
         end if;
      end Letter;
   begin
      for Y in 0 .. H - 1 loop
         declare
            Shade : constant Color := Blend (Lo, Hi, Unsigned_8 (Y * 255 / (H - 1)));
            Side : constant Natural := Natural'Max (0, Radius - Integer'Min (Y, H - 1 - Y));
            Inset : constant Natural := (Side * Side + Radius - 1) / (2 * Radius);
         begin
            for X in 0 .. W - 1 loop
               declare
                  Edge : constant Natural := Natural'Min (X, W - 1 - X);
               begin
                  Image (Y, X) :=
                    (if Edge < Inset then 0
                     elsif Y = 0 or Y = H - 1 or Edge = Inset then Ink or Rim
                     elsif Y = 1 and H > 9 then Ink or Blend (16#FFFFFF#, Hi, 112)
                     else Ink or Shade);
               end;
            end loop;
         end;
      end loop;
      for I in 1 .. N loop
         Letter (Item.Text (I), Left + (I - 1) * (GW + Gap));
      end loop;
   end Paint;

   function Bounds (Icon : Rect; Item : Ribbon) return Rect is
      Edge : constant Natural := Natural'Min (Icon.w, Icon.h);
   begin
      if Edge not in 16 .. 128 or else Item.Length = 0
        or else Icon.x > Natural'Last - Edge or else Icon.y > Natural'Last - Edge
      then
         return (others => 0);
      end if;
      declare
         W : constant Positive := Positive'Max (16, (Edge * 9 + 5) / 10);
         H : constant Positive := Positive'Max (7, (Edge * 44 + 50) / 100);
         Margin : constant Natural := (Edge - W) / 2;
         Y : constant Natural := (case Item.Position is
            when Top => Margin, when Middle => (Edge - H) / 2, when Bottom => Edge - H - Margin);
      begin
         return (Icon.x + Margin, Icon.y + Y, W, H);
      end;
   end Bounds;

   procedure Draw (C : Canvas; Icon : Rect; Item : Ribbon) is
      R : constant Rect := Bounds (Icon, Item);
   begin
      if Is_Empty (Clamp_Rect (C, R)) then return; end if;
      declare
         Image : ARGB_Bitmap (0 .. R.h - 1, 0 .. R.w - 1);
      begin
         Paint (Image, Item);
         Draw_Bitmap (C, R.x, R.y, Image);
      end;
   end Draw;

   procedure Prepare (Pixels : in out ARGB_Bitmap; R : Rect; Item : Ribbon) is
      Image : ARGB_Bitmap (0 .. R.h - 1, 0 .. R.w - 1);
   begin
      Paint (Image, Item);
      for Y in Image'Range (1) loop
         for X in Image'Range (2) loop
            Pixels (Pixels'First (1) + Y, Pixels'First (2) + X) := Image (Y, X);
         end loop;
      end loop;
   end Prepare;

   procedure Draw (C : Canvas; Icon : Rect; Item : Ribbon; Store : in out Stamp) is
      R : constant Rect := Bounds (Icon, Item);
      Edge : constant Natural := Natural'Min (Icon.w, Icon.h);
      procedure Blit (Pixels : in out ARGB_Bitmap) is
      begin
         if R.w > Pixels'Length (2) or else R.h > Pixels'Length (1) then
            Draw (C, Icon, Item);
            return;
         end if;
         if Store.Edge /= Edge or else Store.Key /= Item then
            Prepare (Pixels, R, Item);
            Store.Edge := Edge;
            Store.Key := Item;
            if Store.Builds < Natural'Last then Store.Builds := Store.Builds + 1; end if;
         end if;
         Draw_Bitmap_Region (C, R.x, R.y, Pixels, R.w, R.h);
      end Blit;
   begin
      if Is_Empty (Clamp_Rect (C, R)) then return; end if;
      case Store.Max_Edge is
         when 1 .. 16 => Blit (Store.Small);
         when 17 .. 24 => Blit (Store.Row);
         when 25 .. 32 => Blit (Store.Tile);
         when 33 .. 40 => Blit (Store.Card);
         when 41 .. 48 => Blit (Store.Hero);
         when others => Blit (Store.Preview);
      end case;
   end Draw;

   procedure Draw (C : Canvas; Icon : Rect; Item : Ribbon; Store : in out Cache) is
      R : constant Rect := Bounds (Icon, Item);
      Edge : constant Natural := Natural'Min (Icon.w, Icon.h);
      Slot : Tile renames Store.Data (Store.Next);
   begin
      if Is_Empty (Clamp_Rect (C, R)) then return; end if;
      if Edge > 32 then Draw (C, Icon, Item); return; end if;
      for T of Store.Data loop
         if T.Edge = Edge and then T.Key = Item then
            Draw_Bitmap_Region (C, R.x, R.y, T.Pixels, R.w, R.h);
            return;
         end if;
      end loop;
      Prepare (Slot.Pixels, R, Item);
      Slot.Edge := Edge;
      Slot.Key := Item;
      Store.Next := (if Store.Next = Store.Capacity then 1 else Store.Next + 1);
      Draw_Bitmap_Region (C, R.x, R.y, Slot.Pixels, R.w, R.h);
   end Draw;
end CuBit.UI.Icon_Ribbons;
