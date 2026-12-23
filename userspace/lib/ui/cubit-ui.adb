with Client_Raster;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Small immediate-mode UI drawing primitives for user surfaces
------------------------------------------------------------------------------
with System.Storage_Elements; use System.Storage_Elements;
with Font8x16;
with CuBit.Fonts;
with CuBit.Reading_Faces;
with Icon_Edge_Choice;
with Glyph_Pen;
with Client_Glyphs;
with Client_Glyph_Blend;
with Compositor_Glyph_Placement;
with Text_Fit;
with Client_Text_Encoding;
with Client_Text_Fold;
with CuBit.UI.Machined_LUTs;

package body CuBit.UI is
   --  Glyph cells are overlaid as Client_Raster masks: one shape.
   pragma Compile_Time_Error
     (CuBit.Fonts.Coverage'Length (1) /= Client_Raster.MASK_ROWS or else
      CuBit.Fonts.Coverage'Length (2) /= Client_Raster.MASK_COLUMNS,
      "Client_Raster's mask must have CuBit.Fonts.Coverage's shape");
   Selected_Theme : Theme := CuBit_Alloy;
   Palettes : array (CuBit.Appearance.Color_Scheme) of Theme :=
     [CuBit_Alloy, CuBit_Alloy_Dark];
   function Palette (Scheme : CuBit.Appearance.Color_Scheme) return Theme is
     (Palettes (Scheme));
   procedure Install_Palette (Scheme : CuBit.Appearance.Color_Scheme; Value : Theme) is
   begin
      Palettes (Scheme) := Value;
   end Install_Palette;
   procedure Set_Color_Scheme (Scheme : CuBit.Appearance.Color_Scheme) is
   begin
      Selected_Theme := Palette (Scheme);
   end Set_Color_Scheme;
   procedure Set_Theme (Value : Theme) is
   begin
      Selected_Theme := Value;
   end Set_Theme;
   function Current_Theme return Theme is (Selected_Theme);
   use type System.Address;

   procedure Take_Top (R : in out Rect; Height : Natural; Slice : out Rect; Gap : Natural := 0) is
      B : UI_Rect_Geometry.Box := To_Box (R);
      S : UI_Rect_Geometry.Box;
   begin
      UI_Rect_Geometry.Take_Top (B, Height, S, Gap);
      R := From_Box (B);
      Slice := From_Box (S);
   end Take_Top;

   procedure Take_Bottom (R : in out Rect; Height : Natural; Slice : out Rect; Gap : Natural := 0) is
      B : UI_Rect_Geometry.Box := To_Box (R);
      S : UI_Rect_Geometry.Box;
   begin
      UI_Rect_Geometry.Take_Bottom (B, Height, S, Gap);
      R := From_Box (B);
      Slice := From_Box (S);
   end Take_Bottom;

   procedure Take_Left (R : in out Rect; Width : Natural; Slice : out Rect; Gap : Natural := 0) is
      B : UI_Rect_Geometry.Box := To_Box (R);
      S : UI_Rect_Geometry.Box;
   begin
      UI_Rect_Geometry.Take_Left (B, Width, S, Gap);
      R := From_Box (B);
      Slice := From_Box (S);
   end Take_Left;

   procedure Take_Right (R : in out Rect; Width : Natural; Slice : out Rect; Gap : Natural := 0) is
      B : UI_Rect_Geometry.Box := To_Box (R);
      S : UI_Rect_Geometry.Box;
   begin
      UI_Rect_Geometry.Take_Right (B, Width, S, Gap);
      R := From_Box (B);
      Slice := From_Box (S);
   end Take_Right;

   function Is_Empty (r : Rect) return Boolean is
   begin
      return r.w = 0 or else r.h = 0;
   end Is_Empty;

   function Point_In_Rect (x, y : Natural; r : Rect) return Boolean is
   begin
      return not Is_Empty (r) and then
         x >= r.x and then x < Saturating_Add (r.x, r.w) and then
         y >= r.y and then y < Saturating_Add (r.y, r.h);
   end Point_In_Rect;

   function Union_Rect (a, b : Rect) return Rect is
      x1 : Natural;
      y1 : Natural;
      x2 : Natural;
      y2 : Natural;
   begin
      if Is_Empty (a) then
         return b;
      elsif Is_Empty (b) then
         return a;
      end if;

      x1 := Natural'Min (a.x, b.x);
      y1 := Natural'Min (a.y, b.y);
      x2 := Natural'Max (Saturating_Add (a.x, a.w), Saturating_Add (b.x, b.w));
      y2 := Natural'Max (Saturating_Add (a.y, a.h), Saturating_Add (b.y, b.h));
      return (x => x1, y => y1, w => Saturating_Sub (x2, x1), h => Saturating_Sub (y2, y1));
   end Union_Rect;

   function Inflate_Rect (r : Rect; amount : Natural) return Rect is
      nx : Natural := 0;
      ny : Natural := 0;
      two_amount : constant Natural := Saturating_Add (amount, amount);
      nw : constant Natural := Saturating_Add (r.w, two_amount);
      nh : constant Natural := Saturating_Add (r.h, two_amount);
   begin
      if Is_Empty (r) then
         return r;
      end if;

      nx := Saturating_Sub (r.x, amount);
      ny := Saturating_Sub (r.y, amount);

      return (x => nx, y => ny, w => nw, h => nh);
   end Inflate_Rect;

   function Clamp_Rect (c : Canvas; r : Rect) return Rect is
      minX : Natural := r.x;
      minY : Natural := r.y;
      maxX : Natural := Client_Canvas_Geometry.Clamped_End (r.x, r.w, c.width);
      maxY : Natural := Client_Canvas_Geometry.Clamped_End (r.y, r.h, c.height);
   begin
      if Is_Empty (r) or else r.x >= c.width or else r.y >= c.height then
         return (others => 0);
      end if;

      if c.clipEnabled then
         if minX < c.clip.x then
            minX := c.clip.x;
         end if;
         if minY < c.clip.y then
            minY := c.clip.y;
         end if;
         if maxX > Client_Canvas_Geometry.Clamped_End (c.clip.x, c.clip.w, c.width) then
            maxX := Client_Canvas_Geometry.Clamped_End (c.clip.x, c.clip.w, c.width);
         end if;
         if maxY > Client_Canvas_Geometry.Clamped_End (c.clip.y, c.clip.h, c.height) then
            maxY := Client_Canvas_Geometry.Clamped_End (c.clip.y, c.clip.h, c.height);
         end if;
      end if;

      if maxX > c.width then
         maxX := c.width;
      end if;
      if maxY > c.height then
         maxY := c.height;
      end if;
      if minX >= maxX or else minY >= maxY then
         return (others => 0);
      end if;

      return (x => minX, y => minY, w => maxX - minX, h => maxY - minY);
   end Clamp_Rect;

   function Input_Rect (c : Canvas; r : Rect) return Rect is
      layout : Canvas := c;
   begin
      if c.inputClipEnabled then
         layout.clipEnabled := True;
         layout.clip := c.inputClip;
      end if;
      return Clamp_Rect (layout, r);
   end Input_Rect;

   function With_Repair_Clip (c : Canvas; repair : Rect) return Canvas is
      ret : Canvas := c;
   begin
      ret.inputClip := Input_Rect (c, (0, 0, c.width, c.height));
      ret.inputClipEnabled := True;
      ret.clip := Clamp_Rect (c, repair);
      ret.clipEnabled := True;
      return ret;
   end With_Repair_Clip;

   function With_Clip (c : Canvas; clip : Rect) return Canvas is
      ret : Canvas := c;
   begin
      if c.inputClipEnabled then
         ret.inputClip := Input_Rect (c, clip);
      end if;
      ret.clip := Clamp_Rect (c, clip);
      ret.clipEnabled := True;
      return ret;
   end With_Clip;

   procedure Set_Pixel (c : Canvas; x, y : Natural; fill : Color) is
   begin
      if x < c.width and then y < c.height then
         Fill_Rect (c, (x, y, 1, 1), fill);
      end if;
   end Set_Pixel;

   function Raster_Rect (c : Canvas; r : Rect) return Rect is
      package G renames Client_Canvas_Geometry;
      clipped : Rect;
      left, top, right, bottom : Natural;
   begin
      if c.width > G.Logical_Edge'Last - c.originX or else
        c.height > G.Logical_Edge'Last - c.originY
      then return (others => 0); end if;
      clipped := Clamp_Rect (c, r);
      if Is_Empty (clipped) or else c.densityNumerator = c.densityDenominator then
         return clipped;
      end if;
      left := G.Relative (c.originX, clipped.x, c.densityNumerator, c.densityDenominator);
      right := G.Relative (c.originX, clipped.x + clipped.w, c.densityNumerator, c.densityDenominator);
      top := G.Relative (c.originY, clipped.y, c.densityNumerator, c.densityDenominator);
      bottom := G.Relative (c.originY, clipped.y + clipped.h, c.densityNumerator, c.densityDenominator);
      return (left, top, right - left, bottom - top);
   end Raster_Rect;

   function Logical_X (c : Canvas; pixel : Natural) return Natural is
     (if c.densityNumerator = c.densityDenominator then pixel else
       Client_Canvas_Geometry.Sample
         (c.originX, c.width, pixel, c.densityNumerator, c.densityDenominator));
   function Logical_Y (c : Canvas; pixel : Natural) return Natural is
     (if c.densityNumerator = c.densityDenominator then pixel else
       Client_Canvas_Geometry.Sample
         (c.originY, c.height, pixel, c.densityNumerator, c.densityDenominator));

   procedure Fill_Rect (c : Canvas; r : Rect; fill : Color) is
      clipped : constant Rect := Raster_Rect (c, r);
   begin
      if c.addr = System.Null_Address or else Is_Empty (clipped) or else c.pitch mod 4 /= 0 or else
        clipped.x + clipped.w > c.pitch / 4
      then
         return;
      end if;
      declare
         Pitch : constant Positive := c.pitch / 4;
         --  Only the rows touched, from the first of them (Client_Raster).
         Target : Client_Raster.Pixels (0 .. (clipped.h - 1) * Pitch + clipped.x + clipped.w - 1)
           with Import, Address => c.addr + Storage_Offset (clipped.y * c.pitch);
      begin
         Client_Raster.Fill (Target, Pitch, (clipped.x, 0, clipped.w, clipped.h), fill);
      end;
   end Fill_Rect;

   procedure Copy_Moved (c, Source : Canvas; Area : Rect; From_Y : Natural; Copied : out Boolean) is
      function Memmove (Target, From : System.Address; Bytes : Storage_Count) return System.Address
        with Import, Convention => C, External_Name => "memmove";
      Target : constant Rect := Raster_Rect (c, Area);
      Ignore : System.Address;
      Source_Top : Integer;
   begin
      Copied := False;
      if c.addr = System.Null_Address or else Source.addr = System.Null_Address or else
        c.pitch /= Source.pitch or else c.width /= Source.width or else c.height /= Source.height or else
        c.densityNumerator /= c.densityDenominator or else
        Source.densityNumerator /= c.densityNumerator or else
        Source.densityDenominator /= c.densityDenominator or else
        c.originX /= Source.originX or else c.originY /= Source.originY or else
        c.pitch mod 4 /= 0 or else Is_Empty (Target) or else Target.x + Target.w > c.pitch / 4
      then
         return;
      end if;
      --  Unit density: physical rows are logical rows plus the origin, so
      --  the move is the same in both.
      Source_Top := Target.y + (From_Y - Area.y);
      if Source_Top < 0 or else Source_Top + Target.h > Source.height then
         return;
      end if;
      for Row in 0 .. Target.h - 1 loop
         Ignore := Memmove
           (c.addr + Storage_Offset ((Target.y + Row) * c.pitch + Target.x * 4),
            Source.addr + Storage_Offset ((Source_Top + Row) * Source.pitch + Target.x * 4),
            Storage_Count (Target.w * 4));
      end loop;
      Copied := True;
   end Copy_Moved;

   procedure Stroke_Rect
      (c : Canvas; r : Rect; light : Color; dark : Color)
   is
   begin
      if r.w < 2 or else r.h < 2 then
         return;
      end if;

      Fill_Rect (c, (x => r.x, y => r.y, w => r.w, h => 1), light);
      Fill_Rect (c, (x => r.x, y => r.y, w => 1, h => r.h), light);
      Fill_Rect (c, (x => r.x, y => r.y + r.h - 1, w => r.w, h => 1), dark);
      Fill_Rect (c, (x => r.x + r.w - 1, y => r.y, w => 1, h => r.h), dark);
   end Stroke_Rect;

   function Scale_Color (c : Color; num, den : Positive) return Color is
      R : constant Natural := Natural'Min (255, (Natural ((Unsigned_32 (c) / 65_536) mod 256) * num) / den);
      G : constant Natural := Natural'Min (255, (Natural ((Unsigned_32 (c) / 256) mod 256) * num) / den);
      B : constant Natural := Natural'Min (255, (Natural (Unsigned_32 (c) mod 256) * num) / den);
   begin
      return Color (Unsigned_32 (R) * 65_536 + Unsigned_32 (G) * 256 + Unsigned_32 (B));
   end Scale_Color;

   procedure Draw_Raised_Box (c : Canvas; r : Rect; colors : Theme) is
      Top_F : constant Color := Blend (colors.highlight, colors.face, (if Is_Dark_Theme (colors) then 50 else 110));
      Bot_F : constant Color := Blend (colors.shadow, colors.face, (if Is_Dark_Theme (colors) then 55 else 30));
      B_Top : constant Color := Blend (colors.shadow, colors.panel, (if Is_Dark_Theme (colors) then 210 else 170));
      B_Bot : constant Color := Blend (colors.darkShadow, colors.panel, (if Is_Dark_Theme (colors) then 230 else 180));
   begin
      Draw_Machined_Box
        (c, r, Top_F, Bot_F, B_Top, B_Bot,
         innerTop => colors.highlight, hasInnerTop => True,
         innerBottom => Blend (colors.shadow, colors.face, 60), hasInnerBottom => True,
         radius => 3);
   end Draw_Raised_Box;

   procedure Draw_Sunken_Box (c : Canvas; r : Rect; fill : Color; colors : Theme) is
      B_Top : constant Color := Blend (colors.darkShadow, colors.panel, (if Is_Dark_Theme (colors) then 220 else 175));
      B_Bot : constant Color := (if Is_Dark_Theme (colors) then colors.edge else Blend (colors.shadow, colors.panel, 105));
      In_Top : constant Color := Blend (colors.shadow, fill, (if Is_Dark_Theme (colors) then 85 else 42));
   begin
      Draw_Machined_Box
        (c, r, fill, fill, B_Top, B_Bot,
         innerTop => In_Top, hasInnerTop => True,
         radius => 3);
   end Draw_Sunken_Box;

   procedure Draw_Sunken_Bar
      (c : Canvas; r : Rect; colors : Theme; pct : Natural; accent : Color;
       stroked : Boolean := False)
   is
      Inner_W : constant Natural := (if r.w > 4 then r.w - 4 else 0);
      Inner_H : constant Natural := (if r.h > 4 then r.h - 4 else 0);
      Fill_W  : constant Natural := (Inner_W * Natural'Min (100, pct)) / 100;
      Top_Col : constant Color := Scale_Color (accent, 118, 100);
      Bot_Col : constant Color := Scale_Color (accent, 82, 100);
   begin
      Draw_Sunken_Box (c, r, Blend (colors.shadow, colors.panel, (if Is_Dark_Theme (colors) then 90 else 38)), colors);
      if Fill_W > 0 and then Inner_H > 0 then
         Draw_Machined_Box
           (c, (r.x + 2, r.y + 2, Fill_W, Inner_H),
            Top_Col, Bot_Col,
            (if stroked then Bot_Col else Top_Col),
            (if stroked then colors.darkShadow else Bot_Col),
            innerTop => Blend (colors.highlight, Top_Col, 70), hasInnerTop => True,
            radius => 2);
      end if;
   end Draw_Sunken_Bar;

   procedure Draw_Modal_Frame
      (c : Canvas; bounds : Rect; colors : Theme; width, height : Natural;
       title : String; frame : out Rect; danger : Boolean := False)
   is
      MX  : constant Natural := bounds.x + (if bounds.w > width then (bounds.w - width) / 2 else 0);
      MY  : constant Natural := bounds.y + (if bounds.h > height then (bounds.h - height) / 2 else 0);
      Stripe : constant Color := (if danger then colors.danger else colors.accent);
      Border : constant Color := (if Is_Dark_Theme (colors) then colors.darkShadow else Blend (colors.text, colors.panel, 125));
      Header_H : constant Natural := 30;
   begin
      frame := (MX, MY, width, height);
      Draw_Machined_Box
        (c, frame, colors.panel, colors.panel, Border, Border,
         innerTop => colors.highlight, hasInnerTop => True,
         radius => 4);
      if width > 6 and then height > Header_H + 4 then
         --  Unified Machined Alloy header continuing Window_Chrome's language:
         --  3px precision stripe + bright titleBar + crisp hairline divider.
         Fill_Rect (c, (MX + 1, MY + 4, width - 2, Header_H - 3), colors.titleBar);
         Fill_Rect (c, (MX + 4, MY + 1, width - 8, 3), Stripe);
         Fill_Rect (c, (MX + 4, MY + 1, width - 8, 1), Blend (colors.highlight, Stripe, 65));
         Fill_Rect (c, (MX + 1, MY + Header_H + 1, width - 2, 1), colors.edge);
         Draw_Emphasis_Text_Transparent
           (With_Clip (c, (MX + 12, MY + 4, (if width > 24 then width - 24 else 0), Header_H - 3)),
            MX + 12, MY + 4 + (if Header_H - 3 > UI_Text_Height then (Header_H - 3 - UI_Text_Height) / 2 else 0),
            title, colors.text);
      end if;
   end Draw_Modal_Frame;



   function Center_Text_Y (r : Rect) return Natural is
      y : Natural := r.y;
   begin
      if r.h > UI_Text_Height then
         y := r.y + (r.h - UI_Text_Height) / 2;
      end if;
      if y > r.y then
         y := y - 1;
      end if;
      return y;
   end Center_Text_Y;

   procedure Draw_Glyph
      (c : Canvas; x, y : Natural; ch : Character; fg, bg : Color)
   is
      glyph : Font8x16.GlyphData renames Font8x16.font (Character'Pos (ch));
      clipped : constant Rect :=
        Raster_Rect (c, (x => x, y => y,
                        w => Font8x16.GLYPH_WIDTH,
                        h => Font8x16.GLYPH_HEIGHT));
      offset : Storage_Offset;
      row : Natural;
      bit : Natural;
   begin
      if c.addr = System.Null_Address or else Is_Empty (clipped) then
         return;
      end if;

      for yy in clipped.y .. clipped.y + clipped.h - 1 loop
         row := Logical_Y (c, yy) - y;
         declare
            bits : constant Unsigned_8 := glyph (row);
         begin
            for xx in clipped.x .. clipped.x + clipped.w - 1 loop
               bit := Logical_X (c, xx) - x;
               offset := Storage_Offset (yy * c.pitch + xx * 4);
               declare
                  pixel : Color with Import, Address => c.addr + offset;
               begin
               if (bits and Shift_Right (16#80#, bit)) /= 0 then
                     pixel := fg;
               else
                     pixel := bg;
               end if;
               end;
            end loop;
         end;
      end loop;
   end Draw_Glyph;

   procedure Draw_Text
      (c : Canvas; x, y : Natural; text : String; fg, bg : Color)
   is
      cx : Natural := x;
      glyphW : constant Natural := Font8x16.GLYPH_WIDTH;
      glyphH : constant Natural := Font8x16.GLYPH_HEIGHT;
      textW  : constant Natural := text'Length * glyphW;
   begin
      if c.clipEnabled and then
         (text'Length = 0 or else
          x >= c.clip.x + c.clip.w or else
          x + textW <= c.clip.x or else
          y >= c.clip.y + c.clip.h or else
          y + glyphH <= c.clip.y)
      then
         return;
      end if;

      for i in text'Range loop
         exit when cx + glyphW > c.width;
         if not c.clipEnabled or else
            (cx < c.clip.x + c.clip.w and then
             cx + glyphW > c.clip.x)
         then
            Draw_Glyph (c, cx, y, text (i), fg, bg);
         end if;
         cx := cx + glyphW;
      end loop;
   end Draw_Text;

   function Blend (fg, bg : Color; alpha : Unsigned_8) return Color is
      a : constant Unsigned_32 := Unsigned_32 (alpha);
      inv : constant Unsigned_32 := 255 - a;
      fr : constant Unsigned_32 := Shift_Right (fg, 16) and 16#FF#;
      fgG : constant Unsigned_32 := Shift_Right (fg, 8) and 16#FF#;
      fb : constant Unsigned_32 := fg and 16#FF#;
      br : constant Unsigned_32 := Shift_Right (bg, 16) and 16#FF#;
      bgG : constant Unsigned_32 := Shift_Right (bg, 8) and 16#FF#;
      bb : constant Unsigned_32 := bg and 16#FF#;
      r : constant Unsigned_32 := (fr * a + br * inv + 127) / 255;
      g : constant Unsigned_32 := (fgG * a + bgG * inv + 127) / 255;
      b : constant Unsigned_32 := (fb * a + bb * inv + 127) / 255;
   begin
      return Shift_Left (r, 16) or Shift_Left (g, 8) or b;
   end Blend;

   procedure Blend_Pixel (c : Canvas; x, y : Natural; fill : Color; alpha : Unsigned_8) is
      clipped : Rect;
      pitch_px : Natural;
      offset : Storage_Offset;
   begin
      if alpha = 0 or else x >= c.width or else y >= c.height then
         return;
      elsif alpha = 255 then
         Set_Pixel (c, x, y, fill);
         return;
      end if;
      clipped := Raster_Rect (c, (x, y, 1, 1));
      if c.addr = System.Null_Address or else Is_Empty (clipped) or else c.pitch mod 4 /= 0 then
         return;
      end if;
      pitch_px := c.pitch / 4;
      if clipped.x + clipped.w > pitch_px then
         return;
      end if;
      for yy in clipped.y .. clipped.y + clipped.h - 1 loop
         for xx in clipped.x .. clipped.x + clipped.w - 1 loop
            offset := Storage_Offset (yy * c.pitch + xx * 4);
            declare
               px : Color with Import, Address => c.addr + offset;
            begin
               px := Blend (fill, px, alpha);
            end;
         end loop;
      end loop;
   end Blend_Pixel;

   function Is_Dark_Theme (Colors : Theme) return Boolean is
      R : constant Unsigned_32 := Shift_Right (Colors.panel, 16) and 16#FF#;
      G : constant Unsigned_32 := Shift_Right (Colors.panel, 8) and 16#FF#;
      B : constant Unsigned_32 := Colors.panel and 16#FF#;
   begin
      return (77 * R + 150 * G + 29 * B) < 32_768;
   end Is_Dark_Theme;

   procedure Draw_Machined_Box
     (c : Canvas; r : Rect;
      topFill, bottomFill : Color;
      borderTop, borderBottom : Color;
      innerTop : Color; hasInnerTop : Boolean := False;
      innerBottom : Color := 0; hasInnerBottom : Boolean := False;
      radius : Natural := 3;
      roundTop : Boolean := True;
      roundBottom : Boolean := True)
   is
      package LUT renames CuBit.UI.Machined_LUTs;
      Max_R : constant Natural :=
        Natural'Min (radius, Natural'Min (LUT.Max_Corner_Radius, Natural'Min (r.w / 2, r.h / 2)));
      R_Top : constant Natural := (if roundTop and then r.w >= 2 * Max_R + 2 and then r.h >= 2 * Max_R + 2 then Max_R else 0);
      R_Bot : constant Natural := (if roundBottom and then r.w >= 2 * Max_R + 2 and then r.h >= 2 * Max_R + 2 then Max_R else 0);
      Side_Mid : constant Color := Blend (borderBottom, borderTop, 128);

      function Row_Fill (Row : Natural) return Color is
      begin
         if topFill = bottomFill or else r.h <= 1 then
            return topFill;
         end if;
         return Blend (bottomFill, topFill, Unsigned_8 ((Row * 255) / (r.h - 1)));
      end Row_Fill;

      procedure Paint_Corner (CX_Corner, CY_Corner : Natural; Rad : LUT.Corner_Radius;
                              Right_Side, Bottom_Side : Boolean)
      is
         S : LUT.Corner_Sample;
         PX, PY : Natural;
         Row : Natural;
         Fill_C, Border_C, Pix : Color;
      begin
         for CY in 0 .. Rad - 1 loop
            for CX in 0 .. Rad - 1 loop
               S := LUT.Corner (Rad, CY, CX);
               if S.Outer > 0 then
                  PX := (if Right_Side then CX_Corner + Rad - 1 - CX else CX_Corner + CX);
                  PY := (if Bottom_Side then CY_Corner + Rad - 1 - CY else CY_Corner + CY);
                  Row := PY - r.y;
                  Fill_C := Row_Fill (Row);
                  if Row = 1 and then hasInnerTop then
                     Fill_C := innerTop;
                  elsif Row = r.h - 2 and then hasInnerBottom then
                     Fill_C := innerBottom;
                  end if;
                  Border_C := (if Bottom_Side then borderBottom else borderTop);
                  if S.Inner = 255 then
                     Set_Pixel (c, PX, PY, Fill_C);
                  elsif S.Outer = 255 then
                     Set_Pixel (c, PX, PY, Blend (Fill_C, Border_C, S.Inner));
                  else
                     if S.Inner = 0 then
                        Pix := Border_C;
                     else
                        Pix := Blend (Fill_C, Border_C,
                                      Unsigned_8 ((Unsigned_32 (S.Inner) * 255) / Unsigned_32 (S.Outer)));
                     end if;
                     Blend_Pixel (c, PX, PY, Pix, S.Outer);
                  end if;
               end if;
            end loop;
         end loop;
      end Paint_Corner;
   begin
      if Is_Empty (r) then
         return;
      end if;
      if r.w < 3 or else r.h < 3 then
         Fill_Rect (c, r, topFill);
         return;
      end if;

      --  1. Top and bottom straight outer hairline borders (non-overlapping with corners).
      if r.w > 2 * R_Top then
         Fill_Rect (c, (r.x + R_Top, r.y, r.w - 2 * R_Top, 1), borderTop);
      end if;
      if r.w > 2 * R_Bot then
         Fill_Rect (c, (r.x + R_Bot, r.y + r.h - 1, r.w - 2 * R_Bot, 1), borderBottom);
      end if;

      --  2. Left and right straight outer borders (split top/bottom for gentle lighting).
      if r.h > R_Top + R_Bot then
         declare
            Side_Y : constant Natural := r.y + R_Top;
            Side_H : constant Natural := r.h - R_Top - R_Bot;
            Half_H : constant Natural := Side_H / 2;
         begin
            if Half_H > 0 then
               Fill_Rect (c, (r.x, Side_Y, 1, Half_H), borderTop);
               Fill_Rect (c, (r.x + r.w - 1, Side_Y, 1, Half_H), borderTop);
            end if;
            if Side_H > Half_H then
               Fill_Rect (c, (r.x, Side_Y + Half_H, 1, Side_H - Half_H), Side_Mid);
               Fill_Rect (c, (r.x + r.w - 1, Side_Y + Half_H, 1, Side_H - Half_H), Side_Mid);
            end if;
         end;
      end if;

      --  3. Zero-overdraw interior satin bands (strictly disjoint from outer border & corner tiles).
      if topFill = bottomFill then
         --  Fast solid interior (at most 3 horizontal bands + optional inner specular lines).
         if R_Top > 1 and then r.w > 2 * R_Top then
            if hasInnerTop then
               Fill_Rect (c, (r.x + R_Top, r.y + 1, r.w - 2 * R_Top, 1), innerTop);
               if R_Top > 2 then
                  Fill_Rect (c, (r.x + R_Top, r.y + 2, r.w - 2 * R_Top, R_Top - 2), topFill);
               end if;
            else
               Fill_Rect (c, (r.x + R_Top, r.y + 1, r.w - 2 * R_Top, R_Top - 1), topFill);
            end if;
         end if;
         declare
            Mid_Top : constant Natural := (if R_Top > 1 then R_Top else 1);
            Mid_Bot : constant Natural := (if R_Bot > 1 then r.h - R_Bot else r.h - 1);
         begin
            if Mid_Bot > Mid_Top and then r.w > 2 then
               if R_Top <= 1 and then hasInnerTop then
                  Fill_Rect (c, (r.x + 1, r.y + Mid_Top, r.w - 2, 1), innerTop);
                  if Mid_Bot > Mid_Top + 1 then
                     Fill_Rect (c, (r.x + 1, r.y + Mid_Top + 1, r.w - 2, Mid_Bot - Mid_Top - 1), topFill);
                  end if;
               elsif R_Bot <= 1 and then hasInnerBottom then
                  if Mid_Bot > Mid_Top + 1 then
                     Fill_Rect (c, (r.x + 1, r.y + Mid_Top, r.w - 2, Mid_Bot - Mid_Top - 1), topFill);
                  end if;
                  Fill_Rect (c, (r.x + 1, r.y + Mid_Bot - 1, r.w - 2, 1), innerBottom);
               else
                  Fill_Rect (c, (r.x + 1, r.y + Mid_Top, r.w - 2, Mid_Bot - Mid_Top), topFill);
               end if;
            end if;
         end;
         if R_Bot > 1 and then r.w > 2 * R_Bot then
            if hasInnerBottom then
               if R_Bot > 2 then
                  Fill_Rect (c, (r.x + R_Bot, r.y + r.h - R_Bot, r.w - 2 * R_Bot, R_Bot - 2), bottomFill);
               end if;
               Fill_Rect (c, (r.x + R_Bot, r.y + r.h - 2, r.w - 2 * R_Bot, 1), innerBottom);
            else
               Fill_Rect (c, (r.x + R_Bot, r.y + r.h - R_Bot, r.w - 2 * R_Bot, R_Bot - 1), bottomFill);
            end if;
         end if;
      else
         --  Smooth satin vertical gradient (each row painted once, zero overdraw).
         for Row in 1 .. r.h - 2 loop
            declare
               Inset : constant Natural :=
                 (if Row < R_Top then R_Top
                  elsif Row >= r.h - R_Bot then R_Bot
                  else 1);
               Col : constant Color :=
                 (if Row = 1 and then hasInnerTop then innerTop
                  elsif Row = r.h - 2 and then hasInnerBottom then innerBottom
                  else Row_Fill (Row));
            begin
               if r.w > 2 * Inset then
                  Fill_Rect (c, (r.x + Inset, r.y + Row, r.w - 2 * Inset, 1), Col);
               end if;
            end;
         end loop;
      end if;

      --  4. Precomputed 4x4 supersampled AA corner tiles (touched exactly once).
      if R_Top > 0 then
         Paint_Corner (r.x, r.y, R_Top, Right_Side => False, Bottom_Side => False);
         Paint_Corner (r.x + r.w - R_Top, r.y, R_Top, Right_Side => True, Bottom_Side => False);
      end if;
      if R_Bot > 0 then
         Paint_Corner (r.x, r.y + r.h - R_Bot, R_Bot, Right_Side => False, Bottom_Side => True);
         Paint_Corner (r.x + r.w - R_Bot, r.y + r.h - R_Bot, R_Bot, Right_Side => True, Bottom_Side => True);
      end if;
   end Draw_Machined_Box;

   procedure Draw_Micro_Glyph
     (c : Canvas; r : Rect; glyph : CuBit.UI.Machined_LUTs.Micro_Glyph;
      ink : Color; dx : Integer := 0; dy : Integer := 0;
      Even_Center : Boolean := False)
   is
      package LUT renames CuBit.UI.Machined_LUTs;
      pc : constant Canvas := With_Clip (c, r);
      Span : constant Integer := (if Even_Center then LUT.Glyph_Mask_Size + 1 else LUT.Glyph_Mask_Size);
      X0 : constant Integer := Integer (r.x) + (Integer (r.w) - Span) / 2 + dx;
      Y0 : constant Integer := Integer (r.y) + (Integer (r.h) - Span) / 2 + dy;
      A : Unsigned_8;
      PX, PY : Integer;
   begin
      if Is_Empty (r) then
         return;
      end if;
      for Row in LUT.Glyph_Mask_Coord loop
         PY := Y0 + Row;
         if PY >= Integer (r.y) and then PY < Integer (r.y + r.h) then
            for Col in LUT.Glyph_Mask_Coord loop
               A := LUT.Glyph_Alpha (glyph, Row, Col);
               if A > 0 then
                  PX := X0 + Col;
                  if PX >= Integer (r.x) and then PX < Integer (r.x + r.w) then
                     Blend_Pixel (pc, Natural (PX), Natural (PY), ink, A);
                  end if;
               end if;
            end loop;
         end if;
      end loop;
   end Draw_Micro_Glyph;

   procedure Draw_Checkmark_Glyph (c : Canvas; r : Rect; ink : Color) is
   begin
      Draw_Micro_Glyph (c, r, CuBit.UI.Machined_LUTs.Glyph_Checkmark, ink);
   end Draw_Checkmark_Glyph;

   procedure Draw_Chevron_Glyph (c : Canvas; r : Rect; direction : Arrow_Direction; ink : Color) is
      package LUT renames CuBit.UI.Machined_LUTs;
      Use_Even : constant Boolean :=
        (case direction is
            when Arrow_Up | Arrow_Down     => r.w mod 2 = 0,
            when Arrow_Left | Arrow_Right  => r.h mod 2 = 0);
      G : constant LUT.Micro_Glyph :=
        (if Use_Even then
           (case direction is
               when Arrow_Up    => LUT.Glyph_Chevron_Up_Even,
               when Arrow_Down  => LUT.Glyph_Chevron_Down_Even,
               when Arrow_Left  => LUT.Glyph_Chevron_Left_Even,
               when Arrow_Right => LUT.Glyph_Chevron_Right_Even)
         else
           (case direction is
               when Arrow_Up    => LUT.Glyph_Chevron_Up,
               when Arrow_Down  => LUT.Glyph_Chevron_Down,
               when Arrow_Left  => LUT.Glyph_Chevron_Left,
               when Arrow_Right => LUT.Glyph_Chevron_Right));
   begin
      Draw_Micro_Glyph (c, r, G, ink, Even_Center => Use_Even);
   end Draw_Chevron_Glyph;

   --  Disabled artwork: desaturated (Rec. 601 luma), pulled halfway to the
   --  theme's muted text colour so it stays visible on dark faces as well
   --  as light ones, and faded.
   LUMA_RED : constant := 77;
   LUMA_GREEN : constant := 150;
   LUMA_BLUE : constant := 29;
   LUMA_SCALE : constant := 256;
   MUTED_PULL : constant := 128;
   DISABLED_ALPHA : constant := 112;
   OPAQUE : constant := 255;
   procedure Shade_Disabled (source : in out Color; alpha : in out Unsigned_8) is
      gray : constant Unsigned_32 :=
        (LUMA_RED * (Shift_Right (source, 16) and 16#FF#) +
         LUMA_GREEN * (Shift_Right (source, 8) and 16#FF#) +
         LUMA_BLUE * (source and 16#FF#) + LUMA_SCALE / 2) / LUMA_SCALE;
   begin
      source := Blend (Shift_Left (gray, 16) or Shift_Left (gray, 8) or gray, Selected_Theme.muted, MUTED_PULL);
      alpha := Unsigned_8 (Unsigned_32 (alpha) * DISABLED_ALPHA / OPAQUE);
   end Shade_Disabled;

   procedure Draw_Bitmap
     (c : Canvas; x, y : Natural; pixels : ARGB_Bitmap;
      enabled : Boolean := True)
   is
   begin
      Draw_Bitmap_Region (c, x, y, pixels, pixels'Length (2), pixels'Length (1), enabled);
   end Draw_Bitmap;

   procedure Draw_Bitmap_Region
     (c : Canvas; x, y : Natural; pixels : ARGB_Bitmap;
      width, height : Natural; enabled : Boolean := True)
   is
      clipped : constant Rect := Raster_Rect
        (c, (x => x, y => y, w => width, h => height));
      source : Color;
      alpha : Unsigned_8;
   begin
      if c.addr = System.Null_Address or else Is_Empty (clipped) then
         return;
      end if;

      for row in clipped.y .. clipped.y + clipped.h - 1 loop
         for col in clipped.x .. clipped.x + clipped.w - 1 loop
            source := pixels
              (pixels'First (1) + (Logical_Y (c, row) - y), pixels'First (2) + (Logical_X (c, col) - x));
            alpha := Unsigned_8 (Shift_Right (source, 24));
            if alpha /= 0 then
               if not enabled then
                  Shade_Disabled (source, alpha);
               end if;
               declare
                  offset : constant Storage_Offset :=
                    Storage_Offset (row * c.pitch + col * 4);
                  destination : Color with Import, Address => c.addr + offset;
               begin
                  destination :=
                    (if alpha = 255 then source and 16#00FF_FFFF#
                     else Blend (source, destination, alpha));
               end;
            end if;
         end loop;
      end loop;
   end Draw_Bitmap_Region;

   procedure Draw_Bitmap_Native
     (c : Canvas; r : Rect; pixels : ARGB_Bitmap; enabled : Boolean := True)
   is
      package G renames Client_Canvas_Geometry;
      --  The canvas's clip in physical pixels.
      clip : constant Rect := Raster_Rect (c, (0, 0, c.width, c.height));
      boxLeft, boxTop, boxRight, boxBottom : Natural;
      left, top : Integer;
      source : Color;
      alpha : Unsigned_8;
   begin
      if c.addr = System.Null_Address or else Is_Empty (clip) or else Is_Empty (r)
        or else pixels'Length (1) = 0 or else pixels'Length (2) = 0
        or else pixels'Length (1) > Icon_Edge_Choice.Largest_Edge
        or else pixels'Length (2) > Icon_Edge_Choice.Largest_Edge
        or else c.width > G.Logical_Edge'Last - c.originX or else c.height > G.Logical_Edge'Last - c.originY
        or else r.x > G.Logical_Edge'Last - r.w or else r.y > G.Logical_Edge'Last - r.h
      then
         return;
      end if;
      if c.densityNumerator = c.densityDenominator then
         boxLeft := r.x; boxTop := r.y; boxRight := r.x + r.w; boxBottom := r.y + r.h;
      else
         boxLeft := G.Relative (c.originX, r.x, c.densityNumerator, c.densityDenominator);
         boxRight := G.Relative (c.originX, r.x + r.w, c.densityNumerator, c.densityDenominator);
         boxTop := G.Relative (c.originY, r.y, c.densityNumerator, c.densityDenominator);
         boxBottom := G.Relative (c.originY, r.y + r.h, c.densityNumerator, c.densityDenominator);
      end if;
      if boxRight < boxLeft or else boxBottom < boxTop or else
        boxRight > Icon_Edge_Choice.Pixel_Bound or else boxBottom > Icon_Edge_Choice.Pixel_Bound
      then
         return;
      end if;
      left := Icon_Edge_Choice.Centered (boxLeft, boxRight, pixels'Length (2));
      top := Icon_Edge_Choice.Centered (boxTop, boxBottom, pixels'Length (1));
      for row in clip.y .. clip.y + clip.h - 1 loop
         for col in clip.x .. clip.x + clip.w - 1 loop
            if row >= top and then row < top + pixels'Length (1) and then
              col >= left and then col < left + pixels'Length (2)
            then
               source := pixels (pixels'First (1) + (row - top), pixels'First (2) + (col - left));
               alpha := Unsigned_8 (Shift_Right (source, 24));
               if alpha /= 0 then
                  if not enabled then
                     Shade_Disabled (source, alpha);
                  end if;
                  declare
                     offset : constant Storage_Offset := Storage_Offset (row * c.pitch + col * 4);
                     destination : Color with Import, Address => c.addr + offset;
                  begin
                     destination :=
                       (if alpha = 255 then source and 16#00FF_FFFF# else Blend (source, destination, alpha));
                  end;
               end if;
            end if;
         end loop;
      end loop;
   end Draw_Bitmap_Native;

   procedure Fill_Vertical_Gradient
      (c : Canvas; r : Rect; topColor, bottomColor : Color)
   is
      alpha : Unsigned_8;
   begin
      if Is_Empty (r) then
         return;
      elsif r.h = 1 then
         Fill_Rect (c, r, topColor);
         return;
      end if;

      for row in 0 .. r.h - 1 loop
         alpha := Unsigned_8 (row * 255 / (r.h - 1));
         Fill_Rect
           (c, (x => r.x, y => r.y + row, w => r.w, h => 1),
            Blend (bottomColor, topColor, alpha));
      end loop;
   end Fill_Vertical_Gradient;

   --  The one measure (CuBit.Fonts.Width_UTF8): unrounded advances and kerning,
   --  the same pen positions the drawing below places glyphs at across the full
   --  bundled TrueType Unicode repertoire (ASCII, Latin, Greek, Cyrillic, etc.).
   function UI_Text_Width (text : String) return Natural is
     (CuBit.Fonts.Width_UTF8 (CuBit.Fonts.Sans, text));
   function Emphasis_Text_Width (text : String) return Natural is
     (CuBit.Fonts.Width_UTF8 (CuBit.Fonts.Sans_Semibold, text));

   function UI_Text_Caret_X (text : String; count : Natural) return Natural is
     (CuBit.Fonts.Boundary_UTF8 (CuBit.Fonts.Sans, text, Natural'Min (count, text'Length)));
   function UI_Text_Position_At (text : String; x : Natural) return Natural is
     (CuBit.Fonts.Boundary_At_UTF8 (CuBit.Fonts.Sans, text, x));

   function UI_Text_Height return Natural is
   begin
      return CuBit.Fonts.Line_Height;
   end UI_Text_Height;

   --  A text run's logical box, for its background.
   function Run_Box (x, y : Natural; width : Natural) return Rect is
     ((x, y, width, CuBit.Fonts.Line_Height));

   --  Pen positions are logical pixels and quarters; Pixel_Of may round up to
   --  the next pixel, which still fits Natural for any on-canvas text.
   function Pen_Pixel (Pen : Glyph_Pen.Position) return Natural is (Glyph_Pen.Pixel_Of (Pen));

   Density_Fonts : Client_Glyphs.State;
   -- Pointer access is the narrow bridge: Read pins the immutable A8 mask,
   -- this synchronous blend finishes all reads before returning its lease.
   -- The mask's pen origin sits CuBit.Fonts.Origin logical pixels from its
   -- left edge, so its left edge is that far left of the pen (possibly left
   -- of the canvas); nothing is clipped at the advance. The pen's fraction
   -- picks the mask's phase: the compositor's quarter-pixel placement
   -- (Compositor_Glyph_Placement.Snap_Phase), at the canvas density.
   pragma Compile_Time_Error
     (Glyph_Pen.Unit /= Client_Glyphs.L.Pen_Unit or else Glyph_Pen.Phases /= Client_Glyphs.L.Phases,
      "toolkit pens and density masks must share pen units and phases");
   --  A raster size's em over the base em.
   function Size_Numerator (Size : CuBit.Fonts.Raster_Size) return Positive is
     (case Size is when CuBit.Fonts.Normal => 1, when CuBit.Fonts.Double_Size => 2, when CuBit.Fonts.Small => 3);
   function Size_Denominator (Size : CuBit.Fonts.Raster_Size) return Positive is
     (case Size is when CuBit.Fonts.Small => 4, when others => 1);

   procedure Reduce_Fraction
     (Num, Den : Positive;
      Out_N, Out_D : out Client_Canvas_Geometry.Component)
   is
      A : Natural := Num;
      B : Natural := Den;
      T : Natural;
      R_N, R_D : Positive;
   begin
      while B /= 0 loop
         T := A mod B;
         A := B;
         B := T;
      end loop;
      R_N := Num / Positive'Max (1, A);
      R_D := Den / Positive'Max (1, A);
      if R_N <= 16 and then R_D <= 16 then
         Out_N := Client_Canvas_Geometry.Component (R_N);
         Out_D := Client_Canvas_Geometry.Component (R_D);
         return;
      end if;
      --  Nearest rational N/D in 1..16 x 1..16 minimizing |N/D - R_N/R_D|.
      declare
         Best_N : Client_Canvas_Geometry.Component := 1;
         Best_D : Client_Canvas_Geometry.Component := 1;
         Best_Err : Unsigned_64 := Unsigned_64'Last;
      begin
         for D in Client_Canvas_Geometry.Component loop
            for N in Client_Canvas_Geometry.Component loop
               declare
                  LHS : constant Unsigned_64 := Unsigned_64 (N) * Unsigned_64 (R_D);
                  RHS : constant Unsigned_64 := Unsigned_64 (R_N) * Unsigned_64 (D);
                  Diff : constant Unsigned_64 := (if LHS >= RHS then LHS - RHS else RHS - LHS);
                  --  Scale error by 1 / (D * R_D) -> compare Diff * 65536 / D.
                  Err : constant Unsigned_64 := (Diff * 65_536) / Unsigned_64 (D);
               begin
                  if Err < Best_Err then
                     Best_Err := Err;
                     Best_N := N;
                     Best_D := D;
                  end if;
               end;
            end loop;
         end loop;
         Out_N := Best_N;
         Out_D := Best_D;
      end;
   end Reduce_Fraction;

   procedure Zoom_To_Fraction
     (Zoom_Percent : Positive;
      Num, Den     : out Client_Canvas_Geometry.Component) is
   begin
      Reduce_Fraction (Zoom_Percent, 100, Num, Den);
   end Zoom_To_Fraction;

   function Scaled_Sub_Canvas
     (Parent          : Canvas;
      Viewport_Bounds : Rect;
      Screen_X        : Integer;
      Screen_Y        : Integer;
      Logical_W       : Positive;
      Logical_H       : Positive;
      Num, Den        : Client_Canvas_Geometry.Component) return Canvas
   is
      package G renames Client_Canvas_Geometry;
      Empty : Canvas;
      Eff_N, Eff_D : G.Component;
      P_Clip : constant Rect := Clamp_Rect (Parent, Viewport_Bounds);
      VP_L, VP_T, VP_R, VP_B : Integer;
      Phys_SX, Phys_SY : Integer;
      Phys_W, Phys_H : Integer;
      Vis_L, Vis_T, Vis_R, Vis_B : Integer;
      Origin_Pad : constant G.Logical_Edge := 4;
      Log_CL, Log_CT, Log_CR, Log_CB : Integer;
      Pitch_Px : Natural;
      Addr_Off : Integer_Address;
   begin
      if Parent.addr = System.Null_Address or else Is_Empty (P_Clip)
        or else Parent.pitch = 0 or else Parent.pitch mod 4 /= 0
      then
         return Empty;
      end if;

      Reduce_Fraction (Positive (Parent.densityNumerator) * Positive (Num),
                       Positive (Parent.densityDenominator) * Positive (Den),
                       Eff_N, Eff_D);

      --  Viewport clip in Parent's physical pixels.
      if Parent.densityNumerator = Parent.densityDenominator then
         VP_L := Integer (P_Clip.x);
         VP_T := Integer (P_Clip.y);
         VP_R := Integer (P_Clip.x + P_Clip.w);
         VP_B := Integer (P_Clip.y + P_Clip.h);
         Phys_SX := Screen_X;
         Phys_SY := Screen_Y;
      else
         VP_L := Integer (G.Relative (Parent.originX, P_Clip.x, Parent.densityNumerator, Parent.densityDenominator));
         VP_T := Integer (G.Relative (Parent.originY, P_Clip.y, Parent.densityNumerator, Parent.densityDenominator));
         VP_R := Integer (G.Relative (Parent.originX, P_Clip.x + P_Clip.w, Parent.densityNumerator, Parent.densityDenominator));
         VP_B := Integer (G.Relative (Parent.originY, P_Clip.y + P_Clip.h, Parent.densityNumerator, Parent.densityDenominator));
         Phys_SX := (Screen_X * Integer (Parent.densityNumerator)) / Integer (Parent.densityDenominator);
         Phys_SY := (Screen_Y * Integer (Parent.densityNumerator)) / Integer (Parent.densityDenominator);
      end if;

      Phys_W := Integer (G.Relative (Origin_Pad, Logical_W, Eff_N, Eff_D));
      Phys_H := Integer (G.Relative (Origin_Pad, Logical_H, Eff_N, Eff_D));
      Vis_L := Integer'Max (VP_L, Phys_SX);
      Vis_T := Integer'Max (VP_T, Phys_SY);
      Vis_R := Integer'Min (VP_R, Phys_SX + Phys_W);
      Vis_B := Integer'Min (VP_B, Phys_SY + Phys_H);
      if Vis_L >= Vis_R or else Vis_T >= Vis_B then
         return Empty;
      end if;

      --  Ensure pixel coordinates relative to child addr stay within pitch bounds.
      Pitch_Px := Parent.pitch / 4;
      if Vis_R - Phys_SX > Integer (Pitch_Px) then
         Vis_R := Phys_SX + Integer (Pitch_Px);
      end if;
      if Vis_L >= Vis_R then
         return Empty;
      end if;

      --  Convert visible physical clip back into exact logical bounds so that
      --  G.Relative(Origin_Pad, Log_CL/CT) >= Vis_L/T - Phys_SX/SY and
      --  G.Relative(Origin_Pad, Log_CR/CB) <= Vis_R/B - Phys_SX/SY with zero 1px gaps.
      if Vis_L <= Phys_SX then
         Log_CL := 0;
      else
         Log_CL := Integer'Max (0, ((Vis_L - Phys_SX) * Integer (Eff_D)) / Integer (Eff_N));
         while Log_CL < Integer (Logical_W)
           and then Integer (G.Relative (Origin_Pad, Natural (Log_CL), Eff_N, Eff_D)) < Vis_L - Phys_SX
         loop
            Log_CL := Log_CL + 1;
         end loop;
      end if;
      if Vis_T <= Phys_SY then
         Log_CT := 0;
      else
         Log_CT := Integer'Max (0, ((Vis_T - Phys_SY) * Integer (Eff_D)) / Integer (Eff_N));
         while Log_CT < Integer (Logical_H)
           and then Integer (G.Relative (Origin_Pad, Natural (Log_CT), Eff_N, Eff_D)) < Vis_T - Phys_SY
         loop
            Log_CT := Log_CT + 1;
         end loop;
      end if;
      if Vis_R >= Phys_SX + Phys_W then
         Log_CR := Integer (Logical_W);
      else
         Log_CR := Integer'Min (Integer (Logical_W),
                     ((Vis_R - Phys_SX) * Integer (Eff_D) + Integer (Eff_N) - 1) / Integer (Eff_N));
         while Log_CR > 0
           and then Integer (G.Relative (Origin_Pad, Natural (Log_CR), Eff_N, Eff_D)) > Vis_R - Phys_SX
         loop
            Log_CR := Log_CR - 1;
         end loop;
      end if;
      if Vis_B >= Phys_SY + Phys_H then
         Log_CB := Integer (Logical_H);
      else
         Log_CB := Integer'Min (Integer (Logical_H),
                     ((Vis_B - Phys_SY) * Integer (Eff_D) + Integer (Eff_N) - 1) / Integer (Eff_N));
         while Log_CB > 0
           and then Integer (G.Relative (Origin_Pad, Natural (Log_CB), Eff_N, Eff_D)) > Vis_B - Phys_SY
         loop
            Log_CB := Log_CB - 1;
         end loop;
      end if;
      if Log_CL >= Log_CR or else Log_CT >= Log_CB then
         return Empty;
      end if;

      declare
         Base_Int : constant Integer_Address := To_Integer (Parent.addr);
         Row_Off  : constant Integer_64 := Integer_64 (Phys_SY) * Integer_64 (Parent.pitch);
         Col_Off  : constant Integer_64 := Integer_64 (Phys_SX) * 4;
         Delta_B  : constant Integer_64 := Row_Off + Col_Off;
      begin
         if Delta_B < 0 and then Integer_Address (-Delta_B) > Base_Int then
            return Empty;
         end if;
         if Delta_B >= 0 then
            Addr_Off := Base_Int + Integer_Address (Delta_B);
         else
            Addr_Off := Base_Int - Integer_Address (-Delta_B);
         end if;
      end;

      return
        (addr               => To_Address (Addr_Off),
         width              => Logical_W,
         height             => Logical_H,
         pitch              => Parent.pitch,
         clipEnabled        => True,
         clip               => (x => Natural (Log_CL), y => Natural (Log_CT),
                                w => Natural (Log_CR - Log_CL), h => Natural (Log_CB - Log_CT)),
         inputClipEnabled   => False,
         inputClip          => (others => 0),
         densityNumerator   => Eff_N,
         densityDenominator => Eff_D,
         originX            => Origin_Pad,
         originY            => Origin_Pad);
   end Scaled_Sub_Canvas;

   procedure Draw_Density_Glyph_Code
     (c : Canvas; Pen : Glyph_Pen.Position; y : Natural; code : Unsigned_32; face : CuBit.Fonts.Face; fg : Color;
      Size : CuBit.Fonts.Raster_Size := CuBit.Fonts.Normal)
   is
      package G renames Client_Canvas_Geometry;
      package F renames Client_Glyphs;
      package P renames Compositor_Glyph_Placement;
      Key : F.C.Key;
      View : F.View;
      Layout : F.L.Layout;
      --  The raster's em: the canvas density times the size's, in lowest
      --  terms; a size the masks cannot express at this density is not drawn.
      Em_N : constant Positive := c.densityNumerator * Size_Numerator (Size);
      Em_D : constant Positive := c.densityDenominator * Size_Denominator (Size);
      --  The raster's left edge, Origin pixels of its own em left of the pen.
      Margin : constant Natural :=
        CuBit.Fonts.Origin * Glyph_Pen.Unit * Size_Numerator (Size) / Size_Denominator (Size);
      Edge_Pen : constant Natural := (if Pen > Margin then Pen - Margin else 0);
      --  The edge may lie left of the canvas: placed signed, clipped after.
      Signed_Edge : constant Integer := Integer (Pen) - Integer (Margin);
      Edge_Pixel : constant Integer :=
        (if Signed_Edge >= 0 then Signed_Edge / Glyph_Pen.Unit
         else -((-Signed_Edge + Glyph_Pen.Unit - 1) / Glyph_Pen.Unit));
      Pen_X : constant Natural := Pen / Glyph_Pen.Unit;
      Box_X : constant Natural := Edge_Pen / Glyph_Pen.Unit;
      Place : P.Subpixel_Origin;
      Clipped : constant Rect := Raster_Rect
        (c, (Box_X, y, CuBit.Fonts.Max_Width * Size_Numerator (Size) / Size_Denominator (Size) + 1,
             CuBit.Fonts.Line_Height * Size_Numerator (Size) / Size_Denominator (Size) + 1));
      Left, Top, Right, Bottom, X0, Y0 : Integer;
      Em_C_N, Em_C_D : G.Component;
   begin
      Reduce_Fraction (Em_N, Em_D, Em_C_N, Em_C_D);
      if c.addr = System.Null_Address or else Is_Empty (Clipped) or else
        Pen_X > G.Logical_Edge'Last - c.originX or else y > G.Logical_Edge'Last - c.originY
      then return; end if;
      Key := (CuBit.Fonts.Face'Pos (face),
        F.L.Code_Of_Scalar (Natural (Unsigned_32'Min (code, Unsigned_32 (F.L.Last_Code)))),
        (F.L.G.Scale_Component (Em_C_N), F.L.G.Scale_Component (Em_C_D)));
      F.Read (Density_Fonts, Key, View);
      if not F.Ready (View) then return; end if;
      Layout := F.Raster (View);
      --  The raster's left column in the surface, less the canvas's own
      --  first column (Edge of its origin): canvas-relative.
      Place := P.Snap_Phase
        (P.G.Logical_Coordinate (c.originX + Edge_Pixel), Signed_Edge - Edge_Pixel * Glyph_Pen.Unit, 0,
         (P.G.Scale_Component (c.densityNumerator), P.G.Scale_Component (c.densityDenominator)));
      Left := Integer (Place.Pixel) - Integer (G.Edge (c.originX, c.densityNumerator, c.densityDenominator));
      Top := Integer (G.Relative (c.originY, y, c.densityNumerator, c.densityDenominator));
      Right := Integer'Min (Left + Layout.Width, Clipped.x + Clipped.w);
      Bottom := Integer'Min (Top + Layout.Height, Clipped.y + Clipped.h);
      --  The visible part: the clip and the raster's own box.
      X0 := Integer'Max (Clipped.x, Left);
      Y0 := Integer'Max (Clipped.y, Top);
      declare
         package B renames Client_Glyph_Blend;
         -- Imported arrays cover only the accessed prefix, including a partial
         -- final row. Mapping validity and exclusive writable ownership remain
         -- caller obligations; the pure core proves indexing and damage bounds.
         procedure Paint_View is
            Pitch, Length : Natural;
            Source, Destination : B.Rectangle;
            Mask_Address : constant Integer_Address := To_Integer (F.Pixels (View));
            Target_Address : constant Integer_Address := To_Integer (c.addr);
            Target_Bytes, Row_Address : Integer_Address;
         begin
            if X0 >= Right or else Y0 >= Bottom or else
              X0 < Left or else Y0 < Top or else
              c.pitch = 0 or else c.pitch mod 4 /= 0 or else
              Target_Address mod 4 /= 0
            then return; end if;
            Pitch := c.pitch / 4;
            if Right > Pitch or else Right > Natural'Last / 4 or else
              Bottom - 1 > (Natural'Last / 4 - Right) / Pitch
            then return; end if;
            --  Only the rows the glyph touches: the imported target starts at
            --  its first row, so its contracts never span the whole surface.
            Length := (Bottom - 1 - Y0) * Pitch + Right;
            Source := (X0 - Left, Y0 - Top + Place.Phase * Layout.Height,
                       Right - X0, Bottom - Y0);
            Destination := (X0, 0, Source.Width, Source.Height);
            if not B.Fits (Layout.Bytes, Layout.Pitch, Source) or else
              not B.Fits (Length, Pitch, Destination)
            then return; end if;
            Target_Bytes := Integer_Address (Length) * 4;
            Row_Address := Target_Address + Integer_Address (Y0) * Integer_Address (c.pitch);
            if Mask_Address = 0 or else
              Mask_Address > Integer_Address'Last - Integer_Address (Layout.Bytes) or else
              Row_Address > Integer_Address'Last - Target_Bytes
            then return; end if;
            if Mask_Address < Row_Address + Target_Bytes and then
              Row_Address < Mask_Address + Integer_Address (Layout.Bytes)
            then return; end if;
            declare
               Mask : B.Bytes (0 .. Layout.Bytes - 1)
                 with Import, Address => F.Pixels (View);
               Target : B.Pixels (0 .. Length - 1)
                 with Import, Address => To_Address (Row_Address);
            begin
               B.Paint (Mask, Target, Layout.Pitch, Pitch, Source, Destination, fg);
            end;
         end Paint_View;
      begin
         Paint_View;
      end;
      F.Finish (Density_Fonts, View);
   end Draw_Density_Glyph_Code;

   procedure Draw_Density_Glyph
     (c : Canvas; Pen : Glyph_Pen.Position; y : Natural; ch : Character; face : CuBit.Fonts.Face; fg : Color;
      Size : CuBit.Fonts.Raster_Size := CuBit.Fonts.Normal) is
   begin
      Draw_Density_Glyph_Code (c, Pen, y, Unsigned_32 (Character'Pos (ch)), face, fg, Size);
   end Draw_Density_Glyph;

   --  Paint mask columns of Glyph into clipped, the mask's pen origin column
   --  (CuBit.Fonts.Origin) at Pen_X and its top row at y. The pixel loop is
   --  Client_Raster's, proved; this checks everything it relies on.
   type Ramp_Access is access constant Client_Raster.Ramp;
   procedure Blit_Glyph
     (c : Canvas; clipped : Rect; Glyph : CuBit.Fonts.Glyph_Access; Pen_X, y : Natural;
      fg : Color; Opaque : Boolean; bg : Color; Over : Ramp_Access := null)
   is
      package R renames Client_Raster;
   begin
      if c.addr = System.Null_Address or else Is_Empty (clipped) or else c.pitch mod 4 /= 0 or else
        clipped.x + clipped.w > c.pitch / 4 or else clipped.x + CuBit.Fonts.Origin < Pen_X or else clipped.y < y or else
        clipped.y - y > R.Mask_Row'Last or else clipped.x + CuBit.Fonts.Origin - Pen_X > R.Mask_Column'Last or else
        clipped.h > R.MASK_ROWS - (clipped.y - y) or else
        clipped.w > R.MASK_COLUMNS - (clipped.x + CuBit.Fonts.Origin - Pen_X)
      then
         return;
      end if;
      declare
         Row : constant R.Mask_Row := clipped.y - y;
         Column : constant R.Mask_Column := clipped.x + CuBit.Fonts.Origin - Pen_X;
         Pitch : constant Positive := c.pitch / 4;
         Target : R.Pixels (0 .. (clipped.h - 1) * Pitch + clipped.x + clipped.w - 1)
           with Import, Address => c.addr + Storage_Offset (clipped.y * c.pitch);
         Source : R.Mask with Import, Address => Glyph.Alpha'Address;
      begin
         if Over /= null then
            R.Blit_Mask_Over (Target, Pitch, (clipped.x, 0, clipped.w, clipped.h), Source, Row, Column, fg, bg, Over.all);
         else
            R.Blit_Mask (Target, Pitch, (clipped.x, 0, clipped.w, clipped.h), Source, Row, Column, fg, Opaque, bg);
         end if;
      end;
   end Blit_Glyph;

   --  Blend only Glyph's ink box over what is drawn (density 1): its pen
   --  origin at (Pen_X, y). Ink left of the canvas is clipped.
   procedure Blit_Ink
     (c : Canvas; Glyph : CuBit.Fonts.Glyph_Access; Pen_X, y : Natural; fg : Color;
      Under : Color := 0; Over : Ramp_Access := null)
   is
      Ink_Left : constant Natural := Natural (Glyph.Ink_Left);
      Width : constant Natural := Natural (Glyph.Ink_Width);
      Left : Natural;
      Lost : Natural := 0;
   begin
      if Width = 0 or else Glyph.Ink_Height = 0 or else Ink_Left > Client_Raster.MASK_COLUMNS or else
        Width > Client_Raster.MASK_COLUMNS - Ink_Left or else
        Glyph.Ink_Top > Unsigned_32 (Client_Raster.MASK_ROWS) or else
        Glyph.Ink_Height > Unsigned_32 (Client_Raster.MASK_ROWS) - Glyph.Ink_Top or else
        Pen_X > Natural'Last / 2 or else y > Natural'Last / 2
      then return; end if;
      if Pen_X + Ink_Left >= CuBit.Fonts.Origin then
         Left := Pen_X + Ink_Left - CuBit.Fonts.Origin;
      else
         Left := 0;
         Lost := CuBit.Fonts.Origin - Pen_X - Ink_Left;
      end if;
      if Lost >= Width then return; end if;
      Blit_Glyph (c, Clamp_Rect (c, (Left, y + Natural (Glyph.Ink_Top), Width - Lost, Natural (Glyph.Ink_Height))),
                  Glyph, Pen_X, y, fg, False, Under, Over);
   end Blit_Ink;

   --  Glyphs already blended over a solid background, for text whose
   --  background is known: drawing one is then row copies of its cell
   --  instead of blending every pixel. Whole-number densities up to 2 only
   --  (a cell's physical width is then the same everywhere); a glyph whose
   --  ink leaves its cell, or that does not fit a block, is never cached.
   --  Monospace cells only: proportional text overlaps (kerning, phases).
   COMPOSITE_ENTRIES : constant := 256;
   COMPOSITE_WIDTH : constant := 64;
   COMPOSITE_HEIGHT : constant := 2 * CuBit.Fonts.Line_Height;
   subtype Composite_Index is Natural range 0 .. COMPOSITE_ENTRIES - 1;
   type Composite_Key is record
      Face : CuBit.Fonts.Face := CuBit.Fonts.Sans;
      Code : Unsigned_32 := Character'Pos (' ');
      Scale : Positive := 1;
      Ink, Under : Color := 0;
   end record;
   type Composite_Entry is record
      Key : Composite_Key;
      Filled : Boolean := False;
      --  False: the glyph is drawn by blending (overhang, or too large).
      Usable : Boolean := False;
      Cell_Width : Natural := 0;
      Pixels : Client_Raster.Pixels (0 .. COMPOSITE_WIDTH * COMPOSITE_HEIGHT - 1) := [others => 0];
   end record;
   type Composite_Table is array (Composite_Index) of Composite_Entry;
   Composites : Composite_Table;

   function Composite_Slot (Key : Composite_Key) return Composite_Index is
      H : Unsigned_32 := Key.Code * 16#9E37_79B1#;
   begin
      H := H xor (Unsigned_32 (CuBit.Fonts.Face'Pos (Key.Face)) * 16#85EB_CA6B#);
      H := H xor (Key.Ink * 16#C2B2_AE35#) xor (Key.Under * 16#27D4_EB2F#) xor Unsigned_32 (Key.Scale);
      H := H xor Shift_Right (H, 15);
      return Composite_Index (H mod COMPOSITE_ENTRIES);
   end Composite_Slot;

   --  The glyph's whole cell (Advance logical pixels wide, a line high),
   --  ink over Under: what an opaque density glyph draws.
   procedure Draw_Density_Cell_Code
     (c : Canvas; x, y : Natural; code : Unsigned_32; face : CuBit.Fonts.Face; fg, bg : Color;
      Advance : Natural)
   is
      package F renames Client_Glyphs;
      package B renames Client_Glyph_Blend;
      package G renames Client_Canvas_Geometry;
      Cell : constant Rect := Raster_Rect (c, (x, y, Advance, CuBit.Fonts.Line_Height));
      Scale : constant Natural :=
        (if c.densityNumerator mod c.densityDenominator = 0
         then Natural (c.densityNumerator / c.densityDenominator) else 0);
      Key : constant Composite_Key := (face, code, Positive'Max (1, Scale), fg, bg);
      Slot : constant Composite_Index := Composite_Slot (Key);
      E : Composite_Entry renames Composites (Slot);
      --  Physical columns of the mask left of its pen origin.
      Margin : constant Natural := CuBit.Fonts.Origin * Positive'Max (1, Scale);

      procedure Fill_Entry is
         Glyph_Key : F.C.Key;
         View : F.View;
         Layout : F.L.Layout;
      begin
         E.Key := Key;
         E.Filled := True;
         E.Usable := False;
         E.Cell_Width := Advance * Scale;
         if Scale not in 1 .. 2 or else E.Cell_Width > COMPOSITE_WIDTH then
            return;
         end if;
         Glyph_Key := (CuBit.Fonts.Face'Pos (face),
           F.L.Code_Of_Scalar (Natural (Unsigned_32'Min (code, Unsigned_32 (F.L.Last_Code)))),
           (F.L.G.Scale_Component (c.densityNumerator), F.L.G.Scale_Component (c.densityDenominator)));
         F.Read (Density_Fonts, Glyph_Key, View);
         if not F.Ready (View) then
            return;
         end if;
         Layout := F.Raster (View);
         if Layout.Width <= COMPOSITE_WIDTH and then Layout.Width > Margin and then
           Layout.Height <= COMPOSITE_HEIGHT and then Layout.Height >= CuBit.Fonts.Line_Height * Scale
         then
            declare
               Mask : B.Bytes (0 .. Layout.Bytes - 1) with Import, Address => F.Pixels (View);
               Ink_Outside : Boolean := False;
            begin
               for Row in 0 .. Layout.Height - 1 loop
                  for Column in 0 .. Layout.Width - 1 loop
                     if Column < Margin or else Column >= Margin + E.Cell_Width then
                        Ink_Outside := Ink_Outside or else Mask (Row * Layout.Pitch + Column) /= 0;
                     end if;
                  end loop;
               end loop;
               if not Ink_Outside then
                  E.Pixels := [others => bg];
                  B.Paint (Mask, B.Pixels (E.Pixels), Layout.Pitch, COMPOSITE_WIDTH,
                           (Margin, 0, Layout.Width - Margin, Layout.Height),
                           (0, 0, Layout.Width - Margin, Layout.Height), fg);
                  E.Usable := True;
               end if;
            end;
         end if;
         F.Finish (Density_Fonts, View);
      end Fill_Entry;
   begin
      if c.addr = System.Null_Address or else Is_Empty (Cell) then
         return;
      end if;
      if not E.Filled or else E.Key /= Key then
         Fill_Entry;
      end if;
      if not E.Usable then
         Fill_Rect (c, (x, y, Advance, CuBit.Fonts.Line_Height), bg);
         Draw_Density_Glyph_Code (c, Glyph_Pen.Start (x), y, code, face, fg);
         return;
      end if;
      declare
         Left : constant Natural := G.Relative (c.originX, x, c.densityNumerator, c.densityDenominator);
         Top : constant Natural := G.Relative (c.originY, y, c.densityNumerator, c.densityDenominator);
      begin
         if c.pitch mod 4 /= 0 or else Cell.x + Cell.w > c.pitch / 4 or else Cell.x < Left or else Cell.y < Top
           or else Cell.x - Left + Cell.w > E.Cell_Width or else Cell.y - Top + Cell.h > COMPOSITE_HEIGHT
         then
            return;
         end if;
         declare
            Pitch : constant Positive := c.pitch / 4;
            Target : Client_Raster.Pixels (0 .. (Cell.h - 1) * Pitch + Cell.x + Cell.w - 1)
              with Import, Address => c.addr + Storage_Offset (Cell.y * c.pitch);
         begin
            Client_Raster.Copy_Block
              (Target, Pitch, (Cell.x, 0, Cell.w, Cell.h), E.Pixels, COMPOSITE_WIDTH, Cell.x - Left, Cell.y - Top);
         end;
      end;
   end Draw_Density_Cell_Code;

   --  Opaque monospace cells at density 1 (code over a known background)
   --  have their own cache of small cells: an editor's palette (token inks
   --  over line, selection, match and occurrence backgrounds) needs far more
   --  entries than the density cache's large blocks allow. Only the keys are
   --  static (about 48 KiB); a slot's pixels come from the process heap the
   --  first time it is filled, so an app pays for the cells it draws (at
   --  most DIRECT_ENTRIES of 1 KiB).
   DIRECT_ENTRIES : constant := 2_048;
   DIRECT_WIDTH : constant := 16;
   DIRECT_HEIGHT : constant := CuBit.Fonts.Line_Height;
   subtype Direct_Index is Natural range 0 .. DIRECT_ENTRIES - 1;
   subtype Direct_Cell is Client_Raster.Pixels (0 .. DIRECT_WIDTH * DIRECT_HEIGHT - 1);
   type Direct_Cell_Access is access Direct_Cell;
   type Direct_Entry is record
      Code : Unsigned_32 := Character'Pos (' ');
      Face : CuBit.Fonts.Face := CuBit.Fonts.Sans;
      Ink, Under : Color := 0;
      Width : Natural := 0;   --  0: empty
      Cell : Direct_Cell_Access := null;
   end record;
   type Direct_Table is array (Direct_Index) of Direct_Entry;
   Directs : Direct_Table;

   function Direct_Slot (code : Unsigned_32; face : CuBit.Fonts.Face; fg, bg : Color) return Direct_Index is
      H : Unsigned_32 := code * 16#9E37_79B1#;
   begin
      H := H xor (Unsigned_32 (CuBit.Fonts.Face'Pos (face)) * 16#85EB_CA6B#);
      H := H xor (fg * 16#C2B2_AE35#) xor (bg * 16#27D4_EB2F#);
      H := H xor Shift_Right (H, 16);
      H := H * 16#7FEB_352D#;
      H := H xor Shift_Right (H, 15);
      return Direct_Index (H mod DIRECT_ENTRIES);
   end Direct_Slot;

   --  An opaque glyph cell (Width logical pixels by a line) at density 1:
   --  blended over bg once into the direct cache, then row copies. The
   --  cached cell is exactly what Blit_Glyph paints, so the pixels are the
   --  same either way; a cell the cache cannot hold is blended directly.
   procedure Draw_Opaque_Glyph_Code
     (c : Canvas; x, y : Natural; code : Unsigned_32; face : CuBit.Fonts.Face; glyph : CuBit.Fonts.Glyph_Access;
      Width : Natural; fg, bg : Color)
   is
      package R renames Client_Raster;
      pragma Compile_Time_Error
        (CuBit.Fonts.Line_Height > R.MASK_ROWS, "glyph cell taller than raster mask");
      clipped : constant Rect := Clamp_Rect (c, (x => x, y => y, w => Width, h => CuBit.Fonts.Line_Height));
   begin
      if Width = 0 or else Width > DIRECT_WIDTH or else Width > R.MASK_COLUMNS - CuBit.Fonts.Origin
      then
         Blit_Glyph (c, clipped, glyph, x, y, fg, True, bg);
         return;
      end if;
      if c.addr = System.Null_Address or else Is_Empty (clipped) or else c.pitch mod 4 /= 0 or else
        clipped.x + clipped.w > c.pitch / 4 or else clipped.x < x or else clipped.y < y or else
        clipped.x - x + clipped.w > Width or else clipped.y - y + clipped.h > CuBit.Fonts.Line_Height
      then
         return;
      end if;
      declare
         E : Direct_Entry renames Directs (Direct_Slot (code, face, fg, bg));
      begin
         if E.Width /= Width or else E.Code /= code or else CuBit.Fonts."/=" (E.Face, face) or else E.Ink /= fg or else E.Under /= bg
         then
            declare
               Source : R.Mask with Import, Address => glyph.Alpha'Address;
            begin
               E.Code := code;
               E.Face := face;
               E.Ink := fg;
               E.Under := bg;
               E.Width := Width;
               if E.Cell = null then
                  E.Cell := new Direct_Cell;
               end if;
               E.Cell.all := [others => bg];
               R.Blit_Mask (E.Cell.all, DIRECT_WIDTH, (0, 0, Width, CuBit.Fonts.Line_Height), Source, 0,
                            CuBit.Fonts.Origin, fg, True, bg);
            end;
         end if;
         declare
            Pitch : constant Positive := c.pitch / 4;
            Target : R.Pixels (0 .. (clipped.h - 1) * Pitch + clipped.x + clipped.w - 1)
              with Import, Address => c.addr + Storage_Offset (clipped.y * c.pitch);
         begin
            R.Copy_Block (Target, Pitch, (clipped.x, 0, clipped.w, clipped.h), E.Cell.all, DIRECT_WIDTH,
                          clipped.x - x, clipped.y - y);
         end;
      end;
   end Draw_Opaque_Glyph_Code;

   --  Ink-over-background colour ramps for opaque text (Draw_UI_Text), one
   --  per recent (ink, background) pair. Only the keys are static (3 KiB); a
   --  slot's ramp (1 KiB) comes from the process heap the first time it is
   --  filled, so an app pays for the colour pairs it draws. A miss costs one
   --  ramp (256 blends); an app's palette (Files: rows, selection, header,
   --  muted text) must fit without thrashing.
   RAMP_ENTRIES : constant := 256;
   subtype Ramp_Index is Natural range 0 .. RAMP_ENTRIES - 1;
   type Ramp_Cell is access all Client_Raster.Ramp;
   type Ramp_Entry is record
      Ink, Under : Color := 0;
      Shades : Ramp_Cell := null;
   end record;
   type Ramp_Table is array (Ramp_Index) of Ramp_Entry;
   Ramps : Ramp_Table;

   function Ramp_For (fg, bg : Color) return Ramp_Access is
      H : Unsigned_32 := (fg * 16#9E37_79B1#) xor (bg * 16#85EB_CA6B#);
   begin
      H := H xor Shift_Right (H, 16);
      H := H * 16#7FEB_352D#;
      H := H xor Shift_Right (H, 15);
      declare
         E : Ramp_Entry renames Ramps (Ramp_Index (H mod RAMP_ENTRIES));
      begin
         if E.Shades = null then
            E.Shades := new Client_Raster.Ramp;
         elsif E.Ink = fg and then E.Under = bg then
            return Ramp_Access (E.Shades);
         end if;
         E.Ink := fg;
         E.Under := bg;
         E.Shades.all := Client_Raster.Shades (fg, bg);
         return Ramp_Access (E.Shades);
      end;
   end Ramp_For;

   --  Proportional text: one pass of CuBit.Fonts.Lay_Out, each glyph's ink
   --  blended at its pen position (quarter-pixel phase at density 1, the
   --  nearest pixel through the density cache otherwise). Opaque: the run
   --  is already filled with bg.
   procedure Draw_Sans_Glyphs
     (c : Canvas; x, y : Natural; text : String; fg : Color; Opaque : Boolean := False; bg : Color := 0;
      Face : CuBit.Fonts.Face := CuBit.Fonts.Sans; Size : CuBit.Fonts.Raster_Size := CuBit.Fonts.Normal)
   is
      Over : constant Ramp_Access :=
        (if Opaque and then c.densityNumerator = c.densityDenominator then Ramp_For (fg, bg) else null);
      procedure Place (Index : Positive; Ch : Character; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (Index);
      begin
         if c.densityNumerator /= c.densityDenominator then
            Draw_Density_Glyph (c, Pen, y, Ch, Face, fg, Size);
         else
            Blit_Ink (c, CuBit.Fonts.Get (Face, Ch, Size, Glyph_Pen.Phase_Of (Pen)),
                      Pen_Pixel (Pen), y, fg, bg, Over);
         end if;
      end Place;
      procedure Each is new CuBit.Fonts.Lay_Out (Place);
   begin
      if x > Glyph_Pen.Last_Pixel then return; end if;
      Each (Face, text, x, Size);
   end Draw_Sans_Glyphs;

   procedure Draw_Sans_UTF8
     (c : Canvas; x, y : Natural; text : String; fg : Color; Opaque : Boolean := False; bg : Color := 0;
      Face : CuBit.Fonts.Face := CuBit.Fonts.Sans; Size : CuBit.Fonts.Raster_Size := CuBit.Fonts.Normal)
   is
      Over : constant Ramp_Access :=
        (if Opaque and then c.densityNumerator = c.densityDenominator then Ramp_For (fg, bg) else null);
      procedure Place (Index : Positive; Code : Unsigned_32; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (Index);
      begin
         if c.densityNumerator /= c.densityDenominator then
            Draw_Density_Glyph_Code (c, Pen, y, Code, Face, fg, Size);
         else
            Blit_Ink (c, CuBit.Fonts.Get_Code (Face, Code, Size, Glyph_Pen.Phase_Of (Pen)),
                      Pen_Pixel (Pen), y, fg, bg, Over);
         end if;
      end Place;
      procedure Each is new CuBit.Fonts.Lay_Out_UTF8 (Place);
   begin
      if x > Glyph_Pen.Last_Pixel then return; end if;
      Each (Face, text, x, Size);
   end Draw_Sans_UTF8;

   --  The run is visible at all (before measuring or rasterizing anything).
   function Run_Visible (c : Canvas; x, y : Natural; text : String) return Boolean is
     (text'Length > 0 and then x < c.width and then y < c.height and then
      (not c.clipEnabled or else
         (x < c.clip.x + c.clip.w and then y < c.clip.y + c.clip.h and then
          y + CuBit.Fonts.Line_Height > c.clip.y)));

   procedure Draw_UI_Text
      (c : Canvas; x, y : Natural; text : String; fg, bg : Color)
   is
   begin
      if not Run_Visible (c, x, y, text) then
         return;
      end if;
      --  One background for the run, then every glyph over it: kerned and
      --  phased glyphs overlap their neighbours' cells.
      Fill_Rect (c, Run_Box (x, y, CuBit.Fonts.Width_UTF8 (CuBit.Fonts.Sans, text)), bg);
      Draw_Sans_UTF8 (c, x, y, text, fg, Opaque => True, bg => bg);
   end Draw_UI_Text;

   procedure Draw_UI_Text_Transparent
      (c : Canvas; x, y : Natural; text : String; fg : Color)
   is
   begin
      if not Run_Visible (c, x, y, text) then
         return;
      end if;
      Draw_Sans_UTF8 (c, x, y, text, fg);
   end Draw_UI_Text_Transparent;

   function Font_Of (face : Text_Face) return CuBit.Fonts.Face is
     (case face is
         when Interface_Face => CuBit.Fonts.Sans, when Emphasis_Face => CuBit.Fonts.Sans_Semibold,
         when Code_Face => CuBit.Fonts.Monospace, when Reading_Face => CuBit.Reading_Faces.Chosen_Face);
   function Raster_Of (size : Text_Size) return CuBit.Fonts.Raster_Size is
     (case size is
         when Body_Size => CuBit.Fonts.Normal, when Heading_Size => CuBit.Fonts.Double_Size,
         when Superscript_Size => CuBit.Fonts.Small);

   procedure Prepare_Run (Run : out Short_Run; Text : String; Face : Text_Face; Size : Text_Size) is
      procedure Place (Index : Positive; Code : Unsigned_32; Pen : Glyph_Pen.Position) is
         Slot : constant Natural := Index - Text'First + 1;
      begin
         if Slot in Run'Range then
            Run (Slot) := (Code, Pen);
         end if;
      end Place;
      procedure Each is new CuBit.Fonts.Lay_Out_UTF8 (Place);
   begin
      Run := [others => (0, 0)];
      Each (Font_Of (Face), Text, 0, Raster_Of (Size));
   end Prepare_Run;

   procedure Draw_Run (C : Canvas; X, Y : Natural; Run : Short_Run; Ink : Color;
                       Face : Text_Face; Size : Text_Size)
   is
      Font : constant CuBit.Fonts.Face := Font_Of (Face);
      Raster : constant CuBit.Fonts.Raster_Size := Raster_Of (Size);
      Pen : Glyph_Pen.Position;
   begin
      if X > Glyph_Pen.Last_Pixel or else X >= C.width or else Y >= C.height then return; end if;
      for G of Run loop
         if G.Code /= 0 then
            Pen := Natural'Min (Glyph_Pen.Last_Position, Glyph_Pen.Start (X) + G.Pen);
            if C.densityNumerator /= C.densityDenominator then
               Draw_Density_Glyph_Code (C, Pen, Y, G.Code, Font, Ink, Raster);
            else
               Blit_Ink (C, CuBit.Fonts.Get_Code (Font, G.Code, Raster, Glyph_Pen.Phase_Of (Pen)),
                         Pen_Pixel (Pen), Y, Ink, 0);
            end if;
         end if;
      end loop;
   end Draw_Run;

   --  A reading face's text is in the faces' encoding already (its
   --  caller's, Bible_Text.To_Face); the others' is native UTF-8.
   function Styled_Text_Width (text : String; face : Text_Face; size : Text_Size := Body_Size) return Natural is
     (if face = Reading_Face
      then CuBit.Fonts.Width (Font_Of (face), text, Raster_Of (size))
      else CuBit.Fonts.Width_UTF8 (Font_Of (face), text, Raster_Of (size)));
   function Styled_Line_Height (face : Text_Face; size : Text_Size := Body_Size) return Natural is
     (CuBit.Fonts.Line_Height * Size_Numerator (Raster_Of (size)) / Size_Denominator (Raster_Of (size)));
   function Styled_Baseline (face : Text_Face; size : Text_Size := Body_Size) return Natural is
     (CuBit.Fonts.Baseline (Font_Of (face), Raster_Of (size)));

   procedure Draw_Styled_Text_Transparent
      (c : Canvas; x, y : Natural; text : String; fg : Color; face : Text_Face; size : Text_Size := Body_Size)
   is
      Height : constant Natural := Styled_Line_Height (face, size);
   begin
      if text'Length = 0 or else x >= c.width or else y >= c.height or else
        (c.clipEnabled and then
           (x >= c.clip.x + c.clip.w or else y >= c.clip.y + c.clip.h or else y + Height <= c.clip.y))
      then
         return;
      end if;
      if face = Reading_Face then
         Draw_Sans_Glyphs (c, x, y, text, fg, Face => Font_Of (face), Size => Raster_Of (size));
      else
         Draw_Sans_UTF8 (c, x, y, text, fg, Face => Font_Of (face), Size => Raster_Of (size));
      end if;
   end Draw_Styled_Text_Transparent;

   procedure Draw_Emphasis_Text_Transparent
      (c : Canvas; x, y : Natural; text : String; fg : Color)
   is
   begin
      if not Run_Visible (c, x, y, text) then
         return;
      end if;
      Draw_Sans_UTF8 (c, x, y, text, fg, Face => CuBit.Fonts.Sans_Semibold);
   end Draw_Emphasis_Text_Transparent;

   procedure Draw_Code_Text_Transparent
      (c : Canvas; x, y : Natural; text : String; fg : Color)
   is
      cx : Natural := x;
      Index : Positive;
      Scalar : Natural;
      Length : Positive;
      Valid : Boolean;
      Code : Unsigned_32;
      glyph : CuBit.Fonts.Glyph_Access;
      clipped : Rect;
   begin
      if text'Length = 0 then
         return;
      end if;
      if c.clipEnabled and then
        (x >= c.clip.x + c.clip.w or else
         y >= c.clip.y + c.clip.h or else
         y + CuBit.Fonts.Line_Height <= c.clip.y)
      then
         return;
      end if;
      Index := text'First;
      loop
         exit when cx >= c.width or else (c.clipEnabled and then cx >= c.clip.x + c.clip.w);
         Client_Text_Fold.Decode (text, Index, Scalar, Length, Valid);
         if Valid and then (Scalar in 32 .. 126 or else Scalar >= 16#A0#) then
            Code := Unsigned_32 (Scalar);
         elsif not Valid and then Character'Pos (text (Index)) in 16#80# .. 16#FF# then
            Code := Unsigned_32 (Character'Pos (text (Index)));
            Length := 1;
         else
            Code := Character'Pos ('?');
         end if;
         if c.densityNumerator /= c.densityDenominator then
            Draw_Density_Glyph_Code (c, Glyph_Pen.Start (cx), y, Code, CuBit.Fonts.Monospace, fg);
         else
            glyph := CuBit.Fonts.Get_Code (CuBit.Fonts.Monospace, Code);
            clipped := Clamp_Rect (c, (x => cx, y => y, w => CuBit.Fonts.Mono_Width, h => CuBit.Fonts.Line_Height));
            Blit_Glyph (c, clipped, glyph, cx, y, fg, False, 0);
         end if;
         cx := cx + CuBit.Fonts.Mono_Width;
         exit when text'Last - Index < Length;
         Index := Index + Length;
      end loop;
   end Draw_Code_Text_Transparent;

   function Code_Text_Width (text : String) return Natural is
     (CuBit.Fonts.Width_UTF8 (CuBit.Fonts.Monospace, text));

   function Code_Text_Height return Natural is
     (CuBit.Fonts.Line_Height);

   --  Fitting works on the faces' encoding (one byte, one glyph), then
   --  cuts the UTF-8 at the same character.
   function Sans_Width (text : String) return Natural is (CuBit.Fonts.Width (CuBit.Fonts.Sans, text));
   function Sans_Boundary_At (text : String; x : Natural) return Natural is
     (CuBit.Fonts.Boundary_At (CuBit.Fonts.Sans, text, x));
   function Mono_Width (text : String) return Natural is (CuBit.Fonts.Width (CuBit.Fonts.Monospace, text));
   function Mono_Boundary_At (text : String; x : Natural) return Natural is
     (CuBit.Fonts.Boundary_At (CuBit.Fonts.Monospace, text, x));
   package UI_Fit is new Text_Fit (Sans_Width, Sans_Boundary_At);
   package Code_Fit is new Text_Fit (Mono_Width, Mono_Boundary_At);

   --  Opt-in text truncation observer (enabled only by hosted layout audits).
   Truncation_Audit_Enabled : Boolean := False;
   Truncation_Total         : Natural := 0;
   subtype Trunc_Text is String (1 .. 96);
   type Trunc_Entry is record
      Text : Trunc_Text := [others => ' '];
      Len  : Natural range 0 .. 96 := 0;
   end record;
   Truncation_Samples : array (1 .. Max_Tracked_Truncations) of Trunc_Entry;
   Truncation_Stored  : Natural range 0 .. Max_Tracked_Truncations := 0;

   procedure Reset_Truncation_Audit (Enable : Boolean := True) is
   begin
      Truncation_Audit_Enabled := Enable;
      Truncation_Total := 0;
      Truncation_Stored := 0;
   end Reset_Truncation_Audit;

   function Truncation_Count return Natural is (Truncation_Total);

   function Truncation_Sample (Index : Positive) return String is
   begin
      if Index <= Truncation_Stored then
         return Truncation_Samples (Index).Text (1 .. Truncation_Samples (Index).Len);
      end if;
      return "";
   end Truncation_Sample;

   procedure Note_Truncation (Original, Fitted : String) is
      Entry_Str : constant String := Original & " -> " & Fitted;
      L         : constant Natural := Natural'Min (Entry_Str'Length, Trunc_Text'Length);
   begin
      Truncation_Total := Truncation_Total + 1;
      if Truncation_Stored < Max_Tracked_Truncations then
         Truncation_Stored := Truncation_Stored + 1;
         Truncation_Samples (Truncation_Stored).Text := [others => ' '];
         if L > 0 then
            Truncation_Samples (Truncation_Stored).Text (1 .. L) :=
              Entry_Str (Entry_Str'First .. Entry_Str'First + L - 1);
         end if;
         Truncation_Samples (Truncation_Stored).Len := L;
      end if;
   end Note_Truncation;

   --  The fitted label: text, a prefix of whole characters and "...", or
   --  "". Text past Last_Index (no room to append the ellipsis) is left
   --  whole for the clip; no label comes near it.
   generic
      with package Fit is new Text_Fit (<>);
   function Fit_Bytes (text : String; width : Natural) return String;
   function Fit_Bytes (text : String; width : Natural) return String is
      Shown : constant String := Client_Text_Encoding.Face_Text (text);
   begin
      if Shown'Last > Fit.Last_Index or else Shown'Length = 0 or else Fit.Width (Shown) <= width then
         return text;
      elsif not Fit.Prefix_Fits (Shown, Fit.Kept (Shown, width), width) then
         if Truncation_Audit_Enabled then
            Note_Truncation (text, "");
         end if;
         return "";
      end if;
      declare
         Fitted : constant String :=
           text (text'First .. text'First + Client_Text_Encoding.Source_Count (text, Fit.Kept (Shown, width)) - 1)
           & Fit.Ellipsis;
      begin
         if Truncation_Audit_Enabled then
            Note_Truncation (text, Fitted);
         end if;
         return Fitted;
      end;
   end Fit_Bytes;
   function Fit_UI_Text_Bytes is new Fit_Bytes (UI_Fit);
   function Fit_Code_Text_Bytes is new Fit_Bytes (Code_Fit);

   function Fit_UI_Text (text : String; width : Natural) return String renames Fit_UI_Text_Bytes;
   function Fit_Code_Text (text : String; width : Natural) return String renames Fit_Code_Text_Bytes;
   function Kept_Code_Text (text : String; width : Natural) return Natural is
      Shown : constant String := Client_Text_Encoding.Face_Text (text);
   begin
      if Shown'Last > Code_Fit.Last_Index or else Shown'Length = 0 or else Mono_Width (Shown) <= width then
         return text'Length;
      elsif not Code_Fit.Prefix_Fits (Shown, Code_Fit.Kept (Shown, width), width) then
         return 0;
      end if;
      return Client_Text_Encoding.Source_Count (text, Code_Fit.Kept (Shown, width));
   end Kept_Code_Text;
   function Fit_UI_Text_Tail (text : String; width : Natural) return String is
      Shown : constant String := Client_Text_Encoding.Face_Text (text);
      Kept : Natural;
   begin
      if Shown'Last > UI_Fit.Last_Index or else Shown'Length = 0 or else Sans_Width (Shown) <= width then
         return text;
      end if;
      Kept := UI_Fit.Kept_Tail (Shown, width);
      if not UI_Fit.Suffix_Fits (Shown, Kept, width) then
         return "";
      end if;
      declare
         Start : constant Natural := Client_Text_Encoding.Source_Start (text, Shown'Length - Kept);
      begin
         return UI_Fit.Ellipsis & text (text'First + Start .. text'Last);
      end;
   end Fit_UI_Text_Tail;

   function Room_Right_Of (box : Rect; x : Natural) return Natural is
     (if box.x + box.w > x then box.x + box.w - x else 0);

   procedure Draw_UI_Text_Fitted
      (c : Canvas; box : Rect; x, y : Natural; text : String; fg, bg : Color) is
   begin
      Draw_UI_Text (With_Clip (c, box), x, y, Fit_UI_Text (text, Room_Right_Of (box, x)), fg, bg);
   end Draw_UI_Text_Fitted;

   procedure Draw_Code_Text_Fitted
      (c : Canvas; box : Rect; x, y : Natural; text : String; fg, bg : Color) is
   begin
      Draw_Code_Text (With_Clip (c, box), x, y, Fit_Code_Text (text, Room_Right_Of (box, x)), fg, bg);
   end Draw_Code_Text_Fitted;

   procedure Draw_Code_Text
      (c : Canvas; x, y : Natural; text : String; fg, bg : Color)
   is
      cx : Natural := x;
      Index : Positive;
      Scalar : Natural;
      Length : Positive;
      Valid : Boolean;
      Code : Unsigned_32;
   begin
      if text'Length = 0 then
         return;
      end if;
      if c.clipEnabled and then
        (x >= c.clip.x + c.clip.w or else
         y >= c.clip.y + c.clip.h or else
         y + CuBit.Fonts.Line_Height <= c.clip.y)
      then
         return;
      end if;
      Index := text'First;
      loop
         exit when cx >= c.width or else (c.clipEnabled and then cx >= c.clip.x + c.clip.w);
         Client_Text_Fold.Decode (text, Index, Scalar, Length, Valid);
         if Valid and then (Scalar in 32 .. 126 or else Scalar >= 16#A0#) then
            Code := Unsigned_32 (Scalar);
         elsif not Valid and then Character'Pos (text (Index)) in 16#80# .. 16#FF# then
            Code := Unsigned_32 (Character'Pos (text (Index)));
            Length := 1;
         else
            Code := Character'Pos ('?');
         end if;
         if not c.clipEnabled or else
           (cx < c.clip.x + c.clip.w and then cx + CuBit.Fonts.Mono_Width > c.clip.x)
         then
            if c.densityNumerator /= c.densityDenominator then
               Draw_Density_Cell_Code (c, cx, y, Code, CuBit.Fonts.Monospace, fg, bg, CuBit.Fonts.Mono_Width);
            else
               declare
                  glyph : constant CuBit.Fonts.Glyph_Access := CuBit.Fonts.Get_Code (CuBit.Fonts.Monospace, Code);
               begin
                  Draw_Opaque_Glyph_Code (c, cx, y, Code, CuBit.Fonts.Monospace, glyph, CuBit.Fonts.Mono_Width, fg, bg);
               end;
            end if;
         end if;
         cx := cx + CuBit.Fonts.Mono_Width;
         exit when text'Last - Index < Length;
         Index := Index + Length;
      end loop;
   end Draw_Code_Text;

   function Content_Rect (R : Rect; X_Pad, Y_Pad : Natural) return Rect is
     ((R.x + Natural'Min (X_Pad, R.w), R.y + Natural'Min (Y_Pad, R.h),
       R.w - Natural'Min (2 * X_Pad, R.w),
       R.h - Natural'Min (2 * Y_Pad, R.h)));

   function Control_Edge (Colors : Theme) return Color is
     (if Is_Dark_Theme (Colors) then Blend (Colors.darkShadow, Colors.panel, 200)
      else Blend (Colors.darkShadow, Colors.panel, 165));

   --  Label insets: a button's text keeps BUTTON_TEXT_INSET from both
   --  sides; a tab's starts TAB_TEXT_LEFT in and ends TAB_TEXT_INSET short.
   --  (BUTTON_TEXT_INSET, TAB_TEXT_LEFT and TAB_TEXT_INSET: in the spec, so
   --  layouts size buttons and tabs from the same insets.)
   PANE_TITLE_INSET : constant := CuBit.UI_Metrics.Space_L;

   function Layout_Activity_Grid (Count : Positive) return Activity_Grid_Layout is
      Clamped   : constant Positive := Positive'Min (Count, 64);
      Rows      : Positive range 1 .. 4;
      Columns   : Positive range 1 .. 16;
      Cell_Size : Positive range 2 .. 10;
      Gap       : Natural range 0 .. 2;
   begin
      if Clamped = 1 then
         Rows := 1; Columns := 1; Cell_Size := 10; Gap := 0;
      elsif Clamped = 2 then
         Rows := 1; Columns := 2; Cell_Size := 7; Gap := 2;
      elsif Clamped <= 8 then
         Rows := 2; Columns := (Clamped + 1) / 2; Cell_Size := 6; Gap := 2;
      elsif Clamped <= 16 then
         Rows := 4; Columns := (Clamped + 3) / 4; Cell_Size := 3; Gap := 1;
      else
         Rows := 4; Columns := (Clamped + 3) / 4; Cell_Size := 2; Gap := 1;
      end if;
      return
        (Rows      => Rows,
         Columns   => Columns,
         Cell_Size => Cell_Size,
         Gap       => Gap,
         Width     => Columns * Cell_Size + (Columns - 1) * Gap,
         Height    => Rows * Cell_Size + (Rows - 1) * Gap);
   end Layout_Activity_Grid;

   function Measure_Activity_Grid (Count : Positive; Label : String := "") return Natural is
      Grid  : constant Activity_Grid_Layout := Layout_Activity_Grid (Count);
      WellW : constant Natural := Grid.Width + 2 * Activity_Well_Inset;
   begin
      if Label'Length = 0 then
         return WellW;
      end if;
      return UI_Text_Width (Label) + Activity_Label_Gap + WellW;
   end Measure_Activity_Grid;

   function Measure_Level_Meter
     (Label : String := ""; Bar_Width : Positive := Activity_Meter_Bar_Width) return Natural
   is
      WellW : constant Natural := Bar_Width + 2 * Activity_Well_Inset;
   begin
      if Label'Length = 0 then
         return WellW;
      end if;
      return UI_Text_Width (Label) + Activity_Label_Gap + WellW;
   end Measure_Level_Meter;

   package body Control_Renderer is
      procedure Stroke_Sunken (c : Canvas; r : Rect; colors : Theme) is
         Top_Edge : constant Color :=
           (if Is_Dark_Theme (colors) then colors.darkShadow else colors.shadow);
         Bot_Edge : constant Color :=
           (if Is_Dark_Theme (colors) then colors.edge else Blend (colors.highlight, colors.edge, 130));
      begin
         Stroke_Rect (c, r, Top_Edge, Bot_Edge);
         if r.w > 2 and then r.h > 2 then
            Stroke_Rect (c, Content_Rect (r, 1, 1),
              Blend (colors.shadow, colors.field, (if Is_Dark_Theme (colors) then 85 else 45)), colors.field);
         end if;
      end Stroke_Sunken;

      procedure Stroke_Raised (c : Canvas; r : Rect; colors : Theme) is
         Top_Edge : constant Color :=
           (if Is_Dark_Theme (colors) then colors.darkShadow else Blend (colors.shadow, colors.panel, 195));
         Bot_Edge : constant Color :=
           (if Is_Dark_Theme (colors) then colors.darkShadow else colors.darkShadow);
      begin
         Stroke_Rect (c, r, Top_Edge, Bot_Edge);
         if r.w > 2 and then r.h > 2 then
            Stroke_Rect (c, Content_Rect (r, 1, 1), colors.highlight,
              Blend (colors.shadow, colors.face, (if Is_Dark_Theme (colors) then 120 else 95)));
         end if;
      end Stroke_Raised;

      function Button_Face (colors : Theme; style : Button_Style) return Color is
        (case style is
           when Button_Hot => Blend (colors.accent, colors.face, 18),
           when Button_Pressed => Blend (colors.accent, colors.face, 45),
           when Button_Disabled => colors.face,
           --  A chosen option: the selection colours, as a selected menu
           --  item or list row (4.5:1 in both schemes; the accent is text-
           --  coloured in the dark one).
           when Button_Active => colors.selection,
           when Button_Normal => Blend (colors.highlight, colors.face, 35));

      procedure Draw_Button_Frame
         (c : Canvas; r : Rect; colors : Theme; style : Button_Style)
      is
         border : constant Color :=
           (case style is
              when Button_Hot => Blend (colors.accent, colors.face, 130),
              when Button_Pressed => colors.accent,
              when Button_Active => colors.selection,
              when Button_Disabled => Blend (colors.text, colors.face, 35),
              when Button_Normal => Control_Edge (colors));
      begin
         if Is_Empty (r) then return; end if;
         -- The small edge bands give depth without repainting the whole face.
         Fill_Rect (c, r, Button_Face (colors, style));
         if r.w > 8 and then r.h > 8 and then
           style not in Button_Disabled | Button_Pressed
         then
            Fill_Rect (c, (r.x + 2, r.y + 2, r.w - 4, 2),
              Blend (colors.highlight, Button_Face (colors, style), 65));
            Fill_Rect (c, (r.x + 2, r.y + r.h - 4, r.w - 4, 2),
              Blend (colors.shadow, Button_Face (colors, style), 35));
         end if;
         case style is
            when Button_Normal => Stroke_Raised (c, r, colors);
            when Button_Pressed =>
               Stroke_Rect (c, r, colors.darkShadow, colors.highlight);
               if r.w > 2 and then r.h > 2 then
                  Stroke_Rect (c, Content_Rect (r, 1, 1), colors.shadow,
                    Button_Face (colors, style));
               end if;
            when Button_Hot | Button_Active =>
               Stroke_Rect (c, r, border, Blend (colors.darkShadow, border, 150));
               if r.w > 2 and then r.h > 2 then
                  Stroke_Rect (c, Content_Rect (r, 1, 1),
                    Blend (colors.highlight, border, 175), border);
               end if;
            when Button_Disabled => Stroke_Rect (c, r, border, border);
         end case;
      end Draw_Button_Frame;

      procedure Draw_Button
         (c : Canvas; r : Rect; colors : Theme; style : Button_Style;
          label : String)
      is
         --  The label elided to the frame's padded inside.
         shown : constant String :=
           Fit_UI_Text (label, (if r.w > 2 * BUTTON_TEXT_INSET then r.w - 2 * BUTTON_TEXT_INSET else 0));
         textW : constant Natural := UI_Text_Width (shown);
         tx : Natural := r.x + BUTTON_TEXT_INSET;
         ty : Natural := r.y;
         fg : Color := colors.text;
      begin
         Draw_Button_Frame (c, r, colors, style);

         if r.w > textW then
            tx := r.x + (r.w - textW) / 2;
         end if;
         ty := Center_Text_Y (r);
         if style = Button_Disabled then
            fg := colors.muted;
         elsif style = Button_Active then
            fg := colors.selectionText;
         end if;

         Draw_UI_Text (With_Clip (c, Content_Rect (r, BUTTON_TEXT_INSET, 2)), tx, ty, shown, fg,
           Button_Face (colors, style));
      end Draw_Button;

      procedure Draw_Tab
         (c : Canvas; r : Rect; colors : Theme;
          selected : Boolean; hot : Boolean; active : Boolean;
          label : String;
          orientation : Tab_Orientation := Horizontal)
      is
         Dark : constant Boolean := Is_Dark_Theme (colors);
         bg : Color := colors.panel;
         fg : constant Color :=
           (if selected or else hot or else active then colors.text
            elsif orientation = Vertical then colors.muted
            else colors.text);
         ty : Natural := r.y;
         clipped : constant Canvas := With_Clip (c, Content_Rect (r, TAB_TEXT_INSET, 2));
         --  The label elided to end at the right inset.
         shown : constant String :=
           Fit_UI_Text (label, (if r.w > TAB_TEXT_LEFT + TAB_TEXT_INSET then r.w - TAB_TEXT_LEFT - TAB_TEXT_INSET else 0));
         seam : constant Color := Control_Edge (colors);
      begin
         if Is_Empty (r) then return; end if;
         if orientation = Vertical then
            --  Precision Workstation attached vertical notebook tab:
            --  * Selected tab bridges seamlessly into the page canvas on the right
            --    (colors.face fill covering the seam, 3px left accent rail, crisp
            --    top/left/bottom hairline border + 1px inner top specular).
            --  * Unselected tabs sit quietly on the sidebar rail (no floating button
            --    box!), with a soft machined hover wash and the 1px vertical seam
            --    preserved on the right edge.
            if selected then
               bg := colors.face;
               Fill_Rect (c, r, bg);
               if r.w > 2 and then r.h > 2 then
                  --  Top, left, and bottom hairline frame; right edge stays open into page!
                  Fill_Rect (c, (r.x, r.y, r.w, 1), seam);
                  Fill_Rect (c, (r.x, r.y + r.h - 1, r.w, 1), seam);
                  Fill_Rect (c, (r.x, r.y, 1, r.h), seam);
                  --  Subtle 1px inner top specular sheen
                  Fill_Rect (c, (r.x + 1, r.y + 1, r.w - 1, 1),
                    Blend (colors.highlight, bg, (if Dark then 45 else 160)));
                  --  Crisp 3px left accent indicator bar
                  Fill_Rect (c, (r.x, r.y + 1, Natural'Min (3, r.w), r.h - 2), colors.accent);
               end if;
            else
               bg := (if active then Blend (colors.shadow, colors.panel, (if Dark then 90 else 45))
                      elsif hot then Blend (colors.face, colors.panel, (if Dark then 115 else 155))
                      else colors.panel);
               Fill_Rect (c, r, bg);
               if (hot or else active) and then r.w > 4 and then r.h > 2 then
                  Fill_Rect (c, (r.x, r.y + 1, Natural'Min (2, r.w), r.h - 2),
                    Blend (colors.accent, bg, 120));
               end if;
               --  Preserve the continuous 1px vertical notebook seam along the right edge
               Fill_Rect (c, (r.x + r.w - 1, r.y, 1, r.h), seam);
            end if;
            ty := Center_Text_Y (r);
            Draw_UI_Text (clipped, r.x + TAB_TEXT_LEFT, ty, shown, fg, bg);
            return;
         end if;

         if selected then
            bg := colors.face;
         elsif hot then
            bg := colors.edge;
         end if;
         if active then
            bg := colors.edge;
         end if;

         Fill_Rect (c, r, bg);
         if active then
            Stroke_Sunken (c, r, colors);
         else
            Stroke_Raised (c, r, colors);
         end if;
         if r.w > 8 and then r.h > 8 and then not active then
            Fill_Rect (c, (r.x + 2, r.y + 2, r.w - 4, 2),
              Blend (colors.highlight, bg, 65));
         end if;
         -- Tabs have side/top relief, never a lower bevel.
         if r.h > 1 and then r.w > 2 then
            Fill_Rect (c, (r.x + 1, r.y + r.h - 2, r.w - 2, 1), bg);
         end if;
         Fill_Rect (c, (r.x, r.y + r.h - 1, r.w, 1), seam);
         ty := Center_Text_Y (r);
         Draw_UI_Text (clipped, r.x + TAB_TEXT_LEFT, ty, shown, fg, bg);
         if selected then
            Fill_Rect (c, (r.x, r.y, r.w, Natural'Min (2, r.h)), colors.accent);
            if r.w > 2 then
               Fill_Rect (c, (r.x, r.y, 1, Natural'Min (2, r.h)),
                 Blend (colors.highlight, colors.accent, 90));
               Fill_Rect (c, (r.x + r.w - 1, r.y, 1, Natural'Min (2, r.h)),
                 Blend (colors.shadow, colors.accent, 85));
            end if;
            if r.w > 2 then
               Fill_Rect
                 (c, (r.x + 1, r.y + r.h - 1, r.w - 2, 1), bg);
            end if;
         end if;
      end Draw_Tab;

      function Activity_Fill (Colors : Theme; Tier : Activity_Tier) return Color is
        (case Tier is
           when Activity_Idle     =>
             (if Is_Dark_Theme (Colors)
              then Blend (Colors.muted, Colors.panel, 82)
              else Blend (Colors.muted, Colors.panel, 145)),
           when Activity_Low      => 16#26B364#,
           when Activity_Moderate => 16#E0961B#,
           when Activity_High     => 16#DC3A3E#);

      --  Compact machined telemetry well height: fits 1..64 CPU grids (up to
      --  15px inner height) and pairs cleanly with 24px Deskbar icons inside
      --  a 32px status capsule (6px top and bottom breathing room).
      Activity_Well_Target_Height : constant Natural := 20;

      procedure Draw_Activity_Well
        (C : Canvas; Well : Rect; Colors : Theme; Hot : Boolean)
      is
         Dark     : constant Boolean := Is_Dark_Theme (Colors);
         Interior : constant Color :=
           (if Dark then Blend (Colors.darkShadow, Colors.panel, 185)
            else Blend (Colors.darkShadow, Colors.panel, 72));
         Top_Rim  : constant Color :=
           (if Dark then Colors.darkShadow else Colors.shadow);
         Bot_Rim  : constant Color :=
           (if Dark then Colors.edge else Colors.highlight);
         Inner_Sh : constant Color := Blend (Colors.darkShadow, Interior, 45);
      begin
         if Is_Empty (Well) then
            return;
         end if;
         Fill_Rect (C, Well, Interior);
         Stroke_Rect (C, Well, Top_Rim, Bot_Rim);
         if Well.w > 2 and then Well.h > 2 then
            Fill_Rect (C, (Well.x + 1, Well.y + 1, Well.w - 2, 1), Inner_Sh);
         end if;
         if Hot then
            Stroke_Rect (C, Well, Colors.accent, Blend (Colors.darkShadow, Colors.accent, 140));
         end if;
      end Draw_Activity_Well;

      procedure Draw_Activity_Grid
        (C : Canvas; R : Rect; Colors : Theme;
         Cells : Activity_Tier_Array;
         Label : String := "";
         Background : Color := 0;
         Use_Background : Boolean := False;
         Hot : Boolean := False)
      is
         BG    : constant Color := (if Use_Background then Background else Colors.face);
         WellX : Natural := R.x;
         WellH : constant Natural := Natural'Min (R.h, Activity_Well_Target_Height);
         WellY : constant Natural := R.y + (if R.h > WellH then (R.h - WellH) / 2 else 0);
      begin
         if Is_Empty (R) or else Cells'Length = 0 then
            return;
         end if;
         if Label'Length > 0 then
            Draw_UI_Text (C, R.x, Center_Text_Y (R), Label, Colors.muted, BG);
            WellX := R.x + UI_Text_Width (Label) + Activity_Label_Gap;
         end if;
         declare
            Count  : constant Positive := Positive'Min (Cells'Length, 64);
            Grid   : constant Activity_Grid_Layout := Layout_Activity_Grid (Count);
            WellW  : constant Natural := Grid.Width + 2 * Activity_Well_Inset;
            Well   : constant Rect := (WellX, WellY, WellW, WellH);
            PadY   : constant Natural :=
              (if WellH >= Grid.Height + 2 * Activity_Well_Inset
               then Activity_Well_Inset
               else 2);
            InnerH : constant Natural :=
              (if WellH > 2 * PadY then WellH - 2 * PadY else 0);
            BaseX  : constant Natural := WellX + Activity_Well_Inset;
            BaseY  : constant Natural :=
              WellY + PadY + (if InnerH > Grid.Height then (InnerH - Grid.Height) / 2 else 0);
         begin
            Draw_Activity_Well (C, Well, Colors, Hot);
            for Idx in 0 .. Count - 1 loop
               declare
                  Row  : constant Natural := Idx / Grid.Columns;
                  Col  : constant Natural := Idx mod Grid.Columns;
                  CX   : constant Natural := BaseX + Col * (Grid.Cell_Size + Grid.Gap);
                  CY   : constant Natural := BaseY + Row * (Grid.Cell_Size + Grid.Gap);
                  Tier : constant Activity_Tier := Cells (Cells'First + Idx);
                  Fill : constant Color := Activity_Fill (Colors, Tier);
               begin
                  Fill_Rect (C, (CX, CY, Grid.Cell_Size, Grid.Cell_Size), Fill);
                  if Grid.Cell_Size >= 5 then
                     declare
                        Hi : constant Color := Blend (Colors.highlight, Fill, 65);
                        Lo : constant Color := Blend (Colors.darkShadow, Fill, 42);
                     begin
                        Fill_Rect (C, (CX, CY, Grid.Cell_Size, 1), Hi);
                        Fill_Rect (C, (CX, CY, 1, Grid.Cell_Size), Hi);
                        Fill_Rect (C, (CX, CY + Grid.Cell_Size - 1, Grid.Cell_Size, 1), Lo);
                        Fill_Rect (C, (CX + Grid.Cell_Size - 1, CY, 1, Grid.Cell_Size), Lo);
                     end;
                  end if;
               end;
            end loop;
         end;
      end Draw_Activity_Grid;

      procedure Draw_Level_Meter
        (C : Canvas; R : Rect; Colors : Theme;
         Percent : Natural;
         Tier : Activity_Tier;
         Label : String := "";
         Background : Color := 0;
         Use_Background : Boolean := False;
         Hot : Boolean := False;
         Bar_Width : Positive := Activity_Meter_Bar_Width)
      is
         BG      : constant Color := (if Use_Background then Background else Colors.face);
         Clamped : constant Natural := Natural'Min (Percent, 100);
         WellX   : Natural := R.x;
         WellW   : constant Natural := Bar_Width + 2 * Activity_Well_Inset;
         WellH   : constant Natural := Natural'Min (R.h, Activity_Well_Target_Height);
         WellY   : constant Natural := R.y + (if R.h > WellH then (R.h - WellH) / 2 else 0);
         InnerH  : constant Natural :=
           (if WellH > 2 * Activity_Well_Inset then WellH - 2 * Activity_Well_Inset else 0);
         FillH   : Natural := InnerH * Clamped / 100;
      begin
         if Is_Empty (R) then
            return;
         end if;
         if Label'Length > 0 then
            Draw_UI_Text (C, R.x, Center_Text_Y (R), Label, Colors.muted, BG);
            WellX := R.x + UI_Text_Width (Label) + Activity_Label_Gap;
         end if;
         Draw_Activity_Well (C, (WellX, WellY, WellW, WellH), Colors, Hot);
         if Clamped > 0 and then InnerH > 0 and then FillH = 0 then
            FillH := 1;
         end if;
         if FillH > 0 then
            declare
               Fill : constant Color := Activity_Fill (Colors, Tier);
               FX   : constant Natural := WellX + Activity_Well_Inset;
               FY   : constant Natural := WellY + Activity_Well_Inset + (InnerH - FillH);
            begin
               Fill_Rect (C, (FX, FY, Bar_Width, FillH), Fill);
               if Bar_Width >= 3 then
                  Fill_Rect (C, (FX, FY, Bar_Width, 1), Blend (Colors.highlight, Fill, 85));
                  Fill_Rect (C, (FX, FY, 1, FillH), Blend (Colors.highlight, Fill, 50));
               end if;
            end;
         end if;
      end Draw_Level_Meter;
   end Control_Renderer;

   package Canvas_Controls is new Control_Renderer
     (Fill_Rect, Stroke_Rect, Draw_UI_Text);

   procedure Draw_Activity_Grid
     (C : Canvas; R : Rect; Colors : Theme;
      Cells : Activity_Tier_Array;
      Label : String := "";
      Background : Color := 0;
      Use_Background : Boolean := False;
      Hot : Boolean := False)
   is
   begin
      Canvas_Controls.Draw_Activity_Grid (C, R, Colors, Cells, Label, Background, Use_Background, Hot);
   end Draw_Activity_Grid;

   procedure Draw_Level_Meter
     (C : Canvas; R : Rect; Colors : Theme;
      Percent : Natural;
      Tier : Activity_Tier;
      Label : String := "";
      Background : Color := 0;
      Use_Background : Boolean := False;
      Hot : Boolean := False;
      Bar_Width : Positive := Activity_Meter_Bar_Width)
   is
   begin
      Canvas_Controls.Draw_Level_Meter
        (C, R, Colors, Percent, Tier, Label, Background, Use_Background, Hot, Bar_Width);
   end Draw_Level_Meter;

   procedure Draw_Button_Frame
      (c : Canvas; r : Rect; colors : Theme; style : Button_Style)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      Top_F, Bot_F, B_Top, B_Bot, In_Top, In_Bot : Color;
      Has_Top : Boolean := True;
      Has_Bot : Boolean := True;
   begin
      if Is_Empty (r) then
         return;
      end if;
      case style is
         when Button_Normal =>
            Top_F  := Blend (colors.highlight, colors.face, (if Dark then 65 else 155));
            Bot_F  := Blend (colors.shadow, colors.face, (if Dark then 55 else 42));
            B_Top  := (if Dark then colors.shadow else Blend (colors.shadow, colors.panel, 200));
            B_Bot  := (if Dark then colors.darkShadow else Blend (colors.darkShadow, colors.shadow, 150));
            In_Top := colors.highlight;
            In_Bot := Blend (colors.shadow, colors.face, (if Dark then 80 else 60));
         when Button_Hot =>
            Top_F  := (if Dark then Blend (colors.highlight, colors.face, 110) else colors.highlight);
            Bot_F  := Blend (colors.accent, colors.face, (if Dark then 32 else 22));
            B_Top  := Blend (colors.accent, colors.panel, (if Dark then 180 else 195));
            B_Bot  := B_Top;
            In_Top := colors.highlight;
            In_Bot := Blend (colors.accent, colors.face, 38);
         when Button_Pressed =>
            Top_F  := Blend (colors.shadow, colors.panel, (if Dark then 115 else 72));
            Bot_F  := Blend (colors.shadow, colors.panel, (if Dark then 65 else 35));
            B_Top  := (if Dark then colors.darkShadow else colors.darkShadow);
            B_Bot  := (if Dark then colors.edge else Blend (colors.shadow, colors.panel, 160));
            In_Top := Blend (colors.darkShadow, Top_F, (if Dark then 95 else 65));
            In_Bot := Bot_F;
            Has_Bot := False;
         when Button_Active =>
            Top_F  := Scale_Color (colors.selection, 118, 100);
            Bot_F  := Scale_Color (colors.selection, 84, 100);
            B_Top  := Scale_Color (colors.selection, 68, 100);
            B_Bot  := Scale_Color (colors.selection, 60, 100);
            In_Top := Blend (colors.highlight, Top_F, 65);
            In_Bot := Scale_Color (colors.selection, 72, 100);
         when Button_Disabled =>
            Top_F  := Blend (colors.panel, colors.face, 140);
            Bot_F  := Top_F;
            B_Top  := Blend (colors.edge, colors.panel, 185);
            B_Bot  := B_Top;
            In_Top := Top_F;
            In_Bot := Top_F;
            Has_Top := False;
            Has_Bot := False;
      end case;

      Draw_Machined_Box
        (c, r, Top_F, Bot_F, B_Top, B_Bot,
         innerTop => In_Top, hasInnerTop => Has_Top,
         innerBottom => In_Bot, hasInnerBottom => Has_Bot,
         radius => 3);
   end Draw_Button_Frame;

   procedure Draw_Button
      (c : Canvas; r : Rect; colors : Theme; style : Button_Style;
       label : String)
   is
      shown : constant String :=
        Fit_UI_Text (label, (if r.w > 2 * BUTTON_TEXT_INSET then r.w - 2 * BUTTON_TEXT_INSET else 0));
      textW : constant Natural :=
        (if style = Button_Active then Emphasis_Text_Width (shown) else UI_Text_Width (shown));
      tx : Natural := r.x + BUTTON_TEXT_INSET;
      ty : constant Natural := Center_Text_Y (r) + (if style = Button_Pressed then 1 else 0);
      fg : Color := colors.text;
      clipBox : constant Canvas := With_Clip (c, Content_Rect (r, BUTTON_TEXT_INSET, 2));
   begin
      if Is_Empty (r) then
         return;
      end if;
      Draw_Button_Frame (c, r, colors, style);
      if r.w > textW then
         tx := r.x + (r.w - textW) / 2;
      end if;
      if style = Button_Disabled then
         fg := colors.muted;
      elsif style = Button_Active then
         fg := colors.selectionText;
      end if;
      if style = Button_Active then
         Draw_Emphasis_Text_Transparent (clipBox, tx, ty, shown, fg);
      else
         Draw_UI_Text_Transparent (clipBox, tx, ty, shown, fg);
      end if;
   end Draw_Button;

   --  The menu bar continues the compositor's title bar (one flat band, the
   --  title/menu rule between them drawn by the compositor) and ends in a
   --  one-pixel rule (CuBit.UI.Window_Chrome).
   procedure Draw_Menu_Surface (c : Canvas; r : Rect; colors : Theme) is
   begin
      Fill_Rect (c, (r.x, r.y, r.w, r.h - 1), colors.titleBar);
      Fill_Rect (c, (r.x, r.y + r.h - 1, r.w, 1), colors.menuRule);
   end Draw_Menu_Surface;

   procedure Draw_Menu_Bar (c : Canvas; r : Rect; colors : Theme) is
   begin
      if Is_Empty (r) then return; end if;
      Draw_Menu_Surface (c, r, colors);
   end Draw_Menu_Bar;

   procedure Draw_Menu_Title
      (c : Canvas; r : Rect; colors : Theme;
       hot : Boolean; active : Boolean; label : String)
   is
      fg : constant Color := (if active then colors.selectionText else colors.text);
      inner : constant Rect := Content_Rect (r, 2, 2);
   begin
      if Is_Empty (r) then return; end if;
      -- Use the same row colors as the strip, including during partial repair.
      Draw_Menu_Surface (c, r, colors);
      if active then
         Draw_Machined_Box
           (c, inner,
            Scale_Color (colors.selection, 114, 100), Scale_Color (colors.selection, 88, 100),
            Scale_Color (colors.selection, 68, 100), Scale_Color (colors.selection, 68, 100),
            innerTop => Blend (colors.highlight, colors.selection, 55), hasInnerTop => True,
            radius => 2);
      elsif hot then
         Draw_Machined_Box
           (c, inner,
            Blend (colors.highlight, colors.face, 90), Blend (colors.shadow, colors.face, 28),
            colors.edge, colors.shadow,
            innerTop => colors.highlight, hasInnerTop => True,
            radius => 2);
      end if;
      Draw_UI_Text_Transparent (With_Clip (c, inner),
        r.x + MENU_TITLE_PADDING, Center_Text_Y (r), label, fg);
   end Draw_Menu_Title;

   function Menu_Title_Width (label : String) return Natural is
     (UI_Text_Width (label) + 2 * MENU_TITLE_PADDING);

   procedure Draw_Status_Bar
      (c : Canvas; r : Rect; colors : Theme; left, right : String)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      barBg : constant Color := Blend (colors.shadow, colors.panel, (if Dark then 65 else 24));
      textBounds : constant Rect := Content_Rect (r, 8, 2);
      rightWidth : constant Natural :=
        (if right'Length = 0 or else textBounds.w < 120 then 0
         else Natural'Min (UI_Text_Width (right), textBounds.w / 3));
      gap : constant Natural := (if rightWidth > 0 then 16 else 0);
      leftBounds : constant Rect :=
        (textBounds.x, textBounds.y, textBounds.w - rightWidth - gap, textBounds.h);
      rightBounds : constant Rect :=
        (textBounds.x + textBounds.w - rightWidth, textBounds.y, rightWidth, textBounds.h);
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, barBg);
      Fill_Rect (c, (r.x, r.y, r.w, 1), colors.edge);
      if r.h > 1 and then not Dark then
         Fill_Rect (c, (r.x, r.y + 1, r.w, 1), Blend (colors.highlight, barBg, 140));
      end if;
      Draw_UI_Text_Transparent (With_Clip (c, leftBounds), leftBounds.x, Center_Text_Y (r),
        Fit_UI_Text (left, leftBounds.w), colors.text);
      if rightWidth > 0 then
         Draw_UI_Text_Transparent (With_Clip (c, rightBounds), rightBounds.x, Center_Text_Y (r),
           Fit_UI_Text (right, rightBounds.w), colors.muted);
      end if;
   end Draw_Status_Bar;

   function Fit_UI_Parts (text : String; width : Natural) return String is
      Last : Natural := text'Last;
   begin
      --  Trailing separators are not part of what shows.
      while Last >= text'First and then text (Last) = ' ' loop
         Last := Last - 1;
      end loop;
      loop
         if UI_Text_Width (text (text'First .. Last)) <= width then
            return text (text'First .. Last);
         end if;
         --  Drop the last whole part.
         declare
            Cut : Natural := 0;
         begin
            for I in reverse text'First .. Last - PART_SEPARATOR'Length + 1 loop
               if text (I .. I + PART_SEPARATOR'Length - 1) = PART_SEPARATOR then
                  Cut := I;
                  exit;
               end if;
            end loop;
            if Cut = 0 then
               --  One part left that does not fit: elide it.
               return Fit_UI_Text (text (text'First .. Last), width);
            end if;
            Last := Cut - 1;
            while Last >= text'First and then text (Last) = ' ' loop
               Last := Last - 1;
            end loop;
         end;
      end loop;
   end Fit_UI_Parts;

   procedure Draw_Status_Parts
      (c : Canvas; r : Rect; colors : Theme; left, right : String)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      barBg : constant Color := Blend (colors.shadow, colors.panel, (if Dark then 65 else 24));
      STATUS_INSET : constant := 8;
      STATUS_GAP : constant := 16;
      textBounds : constant Rect := Content_Rect (r, STATUS_INSET, 2);
      shownRight : constant String := Fit_UI_Parts (right, textBounds.w / 2);
      rightWidth : constant Natural := UI_Text_Width (shownRight);
      gap : constant Natural := (if rightWidth > 0 then STATUS_GAP else 0);
      shownLeft : constant String :=
        Fit_UI_Parts (left, (if textBounds.w > rightWidth + gap then textBounds.w - rightWidth - gap else 0));
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, barBg);
      Fill_Rect (c, (r.x, r.y, r.w, 1), colors.edge);
      if r.h > 1 and then not Dark then
         Fill_Rect (c, (r.x, r.y + 1, r.w, 1), Blend (colors.highlight, barBg, 140));
      end if;
      Draw_UI_Text_Transparent (With_Clip (c, textBounds), textBounds.x, Center_Text_Y (r), shownLeft, colors.text);
      if rightWidth > 0 then
         Draw_UI_Text_Transparent
           (With_Clip (c, textBounds), textBounds.x + textBounds.w - rightWidth, Center_Text_Y (r), shownRight,
            colors.muted);
      end if;
   end Draw_Status_Parts;

   procedure Draw_Pane
      (c : Canvas; r : Rect; colors : Theme; title : String)
   is
      --  The title starts PANE_TITLE_INSET in and ends as far from the right.
      shown : constant String :=
        Fit_UI_Text (title, (if r.w > 2 * PANE_TITLE_INSET then r.w - 2 * PANE_TITLE_INSET else 0));
      titleW : constant Natural :=
        Natural'Min
          (Emphasis_Text_Width (shown),
           (if r.w > 2 * PANE_TITLE_INSET then r.w - 2 * PANE_TITLE_INSET else 0));
      frameY : constant Natural := r.y + UI_Text_Height / 2;
      frame : constant Rect :=
        (x => r.x + 2, y => frameY,
         w => (if r.w > 4 then r.w - 4 else 0),
         h => (if r.h > UI_Text_Height / 2 + 2 then
                  r.h - UI_Text_Height / 2 - 2
               else 0));
      titleRect : constant Rect :=
        (x => r.x + 8, y => r.y, w => titleW + 8, h => UI_Text_Height);
      pc : constant Canvas := With_Clip (c, r);
      ruleCol : constant Color := colors.edge;
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (pc, r, colors.panel);
      if not Is_Empty (frame) then
         Draw_Machined_Box
           (pc, frame, colors.panel, colors.panel, ruleCol, ruleCol,
            innerTop => Blend (colors.highlight, colors.panel, (if Is_Dark_Theme (colors) then 35 else 150)),
            hasInnerTop => True,
            radius => 3);
      end if;
      if shown'Length > 0 then
         Fill_Rect (With_Clip (pc, Content_Rect (r, 8, 0)), titleRect, colors.panel);
         Draw_Emphasis_Text_Transparent
           (With_Clip (pc, Content_Rect (r, PANE_TITLE_INSET, 0)),
            titleRect.x + 4, titleRect.y, shown, colors.text);
      end if;
   end Draw_Pane;

   procedure Draw_Table_Viewport
      (c : Canvas; r : Rect; colors : Theme)
   is
   begin
      Draw_Sunken_Box (c, r, colors.field, colors);
   end Draw_Table_Viewport;

   procedure Draw_Table_Viewport_Frame
      (c : Canvas; r : Rect; colors : Theme)
   is
      B_Top : constant Color := Blend (colors.darkShadow, colors.panel, (if Is_Dark_Theme (colors) then 220 else 175));
      B_Bot : constant Color := (if Is_Dark_Theme (colors) then colors.edge else Blend (colors.shadow, colors.panel, 105));
   begin
      Stroke_Rect (c, r, B_Top, B_Bot);
   end Draw_Table_Viewport_Frame;

   function Table_Interior (r : Rect) return Rect is
      FRAME_WIDTH : constant Natural := 2;
      FRAME_PAIR  : constant Natural := FRAME_WIDTH * 2;
   begin
      if r.w > FRAME_PAIR and then r.h > FRAME_PAIR then
         return
           (x => r.x + FRAME_WIDTH,
            y => r.y + FRAME_WIDTH,
            w => r.w - FRAME_PAIR,
            h => r.h - FRAME_PAIR);
      else
         return (x => r.x, y => r.y, w => 0, h => 0);
      end if;
   end Table_Interior;

   function Layout_Table (viewport : Rect) return Table_Regions is
      interior : constant Rect := Table_Interior (viewport);
      headerHeight : constant Natural :=
        Natural'Min (Table_Header_Height, interior.h);
   begin
      return
        (Header =>
           (x => interior.x, y => interior.y,
            w => interior.w, h => headerHeight),
         Rows =>
           (x => interior.x, y => interior.y + headerHeight,
            w => interior.w, h => interior.h - headerHeight));
   end Layout_Table;

   procedure Draw_Table_Header
      (c : Canvas; r : Rect; colors : Theme; c1, c2, c3 : String;
       layout : Table_Column_Layout := Default_Table_Columns)
   is
      HEADER_FRAME_WIDTH : constant Natural := 2;
      firstWidth : constant Natural := Natural'Min (layout.First_Width, r.w);
      remaining : constant Natural := r.w - firstWidth;
      secondWidth : constant Natural :=
        Natural'Min (layout.Second_Width, remaining);
      thirdWidth : constant Natural := remaining - secondWidth;
      first : constant Rect :=
        (x => r.x, y => r.y, w => firstWidth, h => r.h);
      second : constant Rect :=
        (x => r.x + firstWidth, y => r.y, w => secondWidth, h => r.h);
      third : constant Rect :=
        (x => second.x + secondWidth, y => r.y, w => thirdWidth, h => r.h);
      labelBounds : constant Rect :=
        (if r.h > HEADER_FRAME_WIDTH * 2 then
           (x => r.x,
            y => r.y + HEADER_FRAME_WIDTH,
            w => r.w,
            h => r.h - HEADER_FRAME_WIDTH * 2)
         else r);
      labelY : constant Natural := Center_Text_Y (labelBounds);
   begin
      if Is_Empty (r) then return; end if;
      Fill_Vertical_Gradient
        (c, r,
         Blend (colors.highlight, colors.panel, (if Is_Dark_Theme (colors) then 35 else 95)),
         Blend (colors.shadow, colors.panel, (if Is_Dark_Theme (colors) then 35 else 18)));
      Fill_Rect (c, (r.x, r.y + r.h - 1, r.w, 1), colors.edge);
      if firstWidth > 0 and firstWidth < r.w then
         Fill_Rect (c, (r.x + firstWidth - 1, r.y + 3, 1, (if r.h > 6 then r.h - 6 else r.h)), colors.edge);
      end if;
      if secondWidth > 0 and firstWidth + secondWidth < r.w then
         Fill_Rect (c, (r.x + firstWidth + secondWidth - 1, r.y + 3, 1, (if r.h > 6 then r.h - 6 else r.h)), colors.edge);
      end if;
      Draw_Emphasis_Text_Transparent
        (With_Clip (c, Content_Rect (first, layout.Cell_Padding, 2)), first.x + layout.Cell_Padding,
         labelY, Fit_UI_Text (c1, (if first.w > 2 * layout.Cell_Padding then first.w - 2 * layout.Cell_Padding else 0)),
         colors.muted);
      Draw_Emphasis_Text_Transparent
        (With_Clip (c, Content_Rect (second, layout.Cell_Padding, 2)), second.x + layout.Cell_Padding,
         labelY, Fit_UI_Text (c2, (if second.w > 2 * layout.Cell_Padding then second.w - 2 * layout.Cell_Padding else 0)),
         colors.muted);
      Draw_Emphasis_Text_Transparent
        (With_Clip (c, Content_Rect (third, layout.Cell_Padding, 2)), third.x + layout.Cell_Padding,
         labelY, Fit_UI_Text (c3, (if third.w > 2 * layout.Cell_Padding then third.w - 2 * layout.Cell_Padding else 0)),
         colors.muted);
   end Draw_Table_Header;

   procedure Draw_Table_Row
      (c : Canvas; r : Rect; colors : Theme;
       selected : Boolean; hot : Boolean;
       c1, c2, c3 : String;
       layout : Table_Column_Layout := Default_Table_Columns;
       textStyle : Table_Text_Style := Table_Interface_Text;
       detail3 : String := "")
   is
      bg : Color := colors.field;
      fg : Color := colors.text;
      firstWidth : constant Natural := Natural'Min (layout.First_Width, r.w);
      remaining : constant Natural := r.w - firstWidth;
      secondWidth : constant Natural :=
        Natural'Min (layout.Second_Width, remaining);
      thirdWidth : constant Natural := remaining - secondWidth;
      first : constant Rect :=
        (x => r.x, y => r.y, w => firstWidth, h => r.h);
      second : constant Rect :=
        (x => r.x + firstWidth, y => r.y, w => secondWidth, h => r.h);
      third : constant Rect :=
        (x => second.x + secondWidth, y => r.y, w => thirdWidth, h => r.h);

      procedure Draw_Cell
        (cell : Rect; value : String; detail : String := "")
      is
         box : constant Rect := Content_Rect (cell, layout.Cell_Padding, 1);
         primaryY : constant Natural :=
           (if detail'Length > 0 then cell.y + 1
            elsif textStyle = Table_Code_Text and then
              cell.h > Code_Text_Height
            then cell.y + (cell.h - Code_Text_Height) / 2
            else Center_Text_Y (cell));
         detailForeground : constant Color :=
           (if selected then colors.selectionText else colors.muted);
      begin
         if textStyle = Table_Code_Text then
            Draw_Code_Text_Fitted
              (c, box, cell.x + layout.Cell_Padding, primaryY, value, fg, bg);
            if detail'Length > 0 then
               Draw_Code_Text_Fitted
                 (c, box, cell.x + layout.Cell_Padding,
                  primaryY + Code_Text_Height, detail,
                  detailForeground, bg);
            end if;
         else
            Draw_UI_Text_Fitted
              (c, box, cell.x + layout.Cell_Padding, primaryY,
               value, fg, bg);
            if detail'Length > 0 then
               Draw_UI_Text_Fitted
                 (c, box, cell.x + layout.Cell_Padding,
                  primaryY + UI_Text_Height, detail,
                  detailForeground, bg);
            end if;
         end if;
      end Draw_Cell;
   begin
      if Is_Empty (r) then return; end if;
      if selected then
         bg := colors.selection;
         fg := colors.selectionText;
      elsif hot then
         bg := Blend (colors.panel, colors.field, 155);
      end if;

      Fill_Rect (c, r, bg);
      declare
         Rule : constant Color :=
           (if selected then Scale_Color (colors.selection, 85, 100)
            else Blend (colors.edge, colors.field, 115));
      begin
         Fill_Rect (c, (x => r.x, y => r.y + r.h - 1, w => r.w, h => 1), Rule);
      end;
      Draw_Cell (first, c1);
      Draw_Cell (second, c2);
      Draw_Cell (third, c3, detail3);
   end Draw_Table_Row;

   procedure Draw_Vertical_Splitter
      (c : Canvas; r : Rect; colors : Theme;
       hot : Boolean; active : Boolean)
   is
      fill : constant Color :=
        (if active then colors.shadow
         elsif hot then colors.edge
         else colors.desktop);
      centerX : Natural;
      gripY : Natural;
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, fill);
      centerX := r.x + r.w / 2;
      if r.h >= 30 then
         gripY := r.y + r.h / 2 - 12;
         for Index in 0 .. 4 loop
            if centerX > 0 then
               Set_Pixel (c, centerX - 1, gripY + Index * 5,
                          colors.darkShadow);
            end if;
            Set_Pixel (c, centerX, gripY + Index * 5 + 1,
                       colors.highlight);
         end loop;
      end if;
   end Draw_Vertical_Splitter;

   procedure Draw_Tab_Strip
      (c : Canvas; r : Rect; colors : Theme)
   is
   begin
      Fill_Rect (c, r, colors.panel);
      if r.h > 0 then
         Fill_Rect
           (c, (x => r.x, y => r.y + r.h - 1, w => r.w, h => 1),
            colors.shadow);
      end if;
   end Draw_Tab_Strip;

   procedure Draw_Tab
      (c : Canvas; r : Rect; colors : Theme;
       selected : Boolean; hot : Boolean; active : Boolean;
       label : String;
       orientation : Tab_Orientation := Horizontal)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      shown : constant String :=
        Fit_UI_Text (label, (if r.w > TAB_TEXT_LEFT + TAB_TEXT_INSET then r.w - TAB_TEXT_LEFT - TAB_TEXT_INSET else 0));
      clipped : constant Canvas := With_Clip (c, Content_Rect (r, TAB_TEXT_INSET, 2));
      ty : constant Natural := Center_Text_Y (r);
      Top_F, Bot_F, B_Col : Color;
      fg : constant Color := (if selected or else hot or else active then colors.text else colors.muted);
   begin
      if Is_Empty (r) then return; end if;
      if selected then
         Top_F := colors.titleBar;
         Bot_F := colors.panel;
         B_Col := (if Dark then colors.edge else colors.shadow);
      elsif active then
         Top_F := Blend (colors.shadow, colors.panel, (if Dark then 90 else 55));
         Bot_F := colors.panel;
         B_Col := colors.shadow;
      elsif hot then
         Top_F := Blend (colors.titleBar, colors.panel, 165);
         Bot_F := colors.panel;
         B_Col := colors.shadow;
      else
         Top_F := Blend (colors.shadow, colors.panel, (if Dark then 75 else 26));
         Bot_F := Blend (colors.shadow, colors.panel, (if Dark then 40 else 14));
         B_Col := colors.edge;
      end if;

      case orientation is
         when Horizontal =>
            declare
               Tab_Box : constant Rect :=
                 (if selected or else r.h <= 4 then r
                  else (r.x, r.y + 2, r.w, r.h - 2));
            begin
               if not selected and then r.h > 4 then
                  Fill_Rect (c, (r.x, r.y, r.w, 2), colors.panel);
               end if;
               Draw_Machined_Box
                 (c, Tab_Box, Top_F, Bot_F, B_Col,
                  (if selected then colors.panel else colors.shadow),
                  innerTop => Blend (colors.highlight, Top_F, (if Dark then 55 else 150)),
                  hasInnerTop => not active,
                  radius => 3, roundTop => True, roundBottom => False);
               if selected then
                  if r.w > 4 and then r.h > 3 then
                     Fill_Rect (c, (r.x + 2, r.y + 1, r.w - 4, 2), colors.accent);
                  end if;
                  if r.w > 2 and then r.h > 1 then
                     Fill_Rect (c, (r.x + 1, r.y + r.h - 1, r.w - 2, 1), colors.panel);
                  end if;
               else
                  Fill_Rect (c, (r.x, r.y + r.h - 1, r.w, 1), colors.shadow);
               end if;
            end;
         when Vertical =>
            declare
               Seam : constant Color := Control_Edge (colors);
            begin
               if selected then
                  Draw_Machined_Box
                    (c, r, colors.face, colors.face, Seam, Seam,
                     innerTop => Blend (colors.highlight, colors.face, (if Dark then 45 else 160)),
                     hasInnerTop => True,
                     radius => 2);
                  if r.h > 2 then
                     --  Open the right edge seamlessly into the page canvas
                     Fill_Rect (c, (r.x + r.w - 2, r.y + 1, Natural'Min (2, r.w), r.h - 2), colors.face);
                     --  Crisp 3px left accent rail
                     Fill_Rect (c, (r.x, r.y + 1, Natural'Min (3, r.w), r.h - 2), colors.accent);
                  end if;
               else
                  declare
                     V_Bg : constant Color :=
                       (if active then Blend (colors.shadow, colors.panel, (if Dark then 90 else 45))
                        elsif hot then Blend (colors.face, colors.panel, (if Dark then 115 else 155))
                        else colors.panel);
                  begin
                     Fill_Rect (c, r, V_Bg);
                     if (hot or else active) and then r.w > 4 and then r.h > 2 then
                        Fill_Rect (c, (r.x, r.y + 1, Natural'Min (2, r.w), r.h - 2),
                          Blend (colors.accent, V_Bg, 120));
                     end if;
                     Fill_Rect (c, (r.x + r.w - 1, r.y, 1, r.h), Seam);
                  end;
               end if;
            end;
      end case;

      if selected then
         Draw_Emphasis_Text_Transparent (clipped, r.x + TAB_TEXT_LEFT, ty, shown, fg);
      else
         Draw_UI_Text_Transparent (clipped, r.x + TAB_TEXT_LEFT, ty, shown, fg);
      end if;
   end Draw_Tab;

   procedure Draw_Natural_Value
      (c : Canvas; r : Rect; colors : Theme; value : Natural)
   is
      buf : String (1 .. 10);
      pos : Natural := buf'Last;
      first : Natural;
      v : Natural := value;
   begin
      Fill_Rect (c, r, colors.panel);
      if v = 0 then
         Draw_UI_Text (c, r.x, r.y, "0", colors.text, colors.panel);
         return;
      end if;

      while v > 0 loop
         buf (pos) := Character'Val (Character'Pos ('0') + (v mod 10));
         v := v / 10;
         exit when pos = buf'First;
         pos := pos - 1;
      end loop;

      if v = 0 then
         if pos = buf'First then
            first := pos;
         else
            first := pos + 1;
         end if;
      else
         first := pos;
      end if;

      Draw_UI_Text (c, r.x, r.y, buf (first .. buf'Last),
                    colors.text, colors.panel);
   end Draw_Natural_Value;

   procedure Draw_Progress_Bar
      (c : Canvas; r : Rect; colors : Theme;
       minValue, maxValue, value : Natural)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      Track_Bg : constant Color := Blend (colors.shadow, colors.panel, (if Dark then 95 else 42));
      span : Natural := 1;
      pos : Natural := 0;
      innerW : constant Natural := (if r.w > 2 then r.w - 2 else 0);
      innerH : constant Natural := (if r.h > 2 then r.h - 2 else 0);
      fillW : Natural := 0;
      Top_G : constant Color := Scale_Color (colors.good, 118, 100);
      Bot_G : constant Color := Scale_Color (colors.good, 84, 100);
   begin
      if Is_Empty (r) then return; end if;
      if maxValue > minValue then
         span := maxValue - minValue;
      end if;
      if value > minValue then
         pos := Natural'Min (value - minValue, span);
      end if;
      if innerW > 0 then
         fillW := (pos * innerW) / span;
      end if;

      Draw_Machined_Box
        (c, r, Track_Bg, Track_Bg,
         (if Dark then colors.darkShadow else colors.shadow),
         (if Dark then colors.edge else Blend (colors.shadow, colors.panel, 110)),
         innerTop => Blend (colors.darkShadow, Track_Bg, 55), hasInnerTop => True,
         radius => 2);
      if fillW > 0 and then innerH > 0 then
         Draw_Machined_Box
           (c, (x => r.x + 1, y => r.y + 1, w => fillW, h => innerH),
            Top_G, Bot_G, Bot_G, Bot_G,
            innerTop => Blend (colors.highlight, Top_G, 75), hasInnerTop => True,
            radius => 1);
      end if;
   end Draw_Progress_Bar;

   procedure Draw_Swatch
      (c : Canvas; r : Rect; colors : Theme;
       fill : Color; label : String)
   is
      swatch : constant Rect := (x => r.x, y => r.y, w => Natural'Min (28, r.w), h => r.h);
   begin
      Fill_Rect (c, swatch, fill);
      Stroke_Rect (c, swatch, colors.edge, colors.shadow);
      Draw_UI_Text_Fitted (c, r, r.x + 36, Center_Text_Y (r), label, colors.text, colors.panel);
   end Draw_Swatch;

   procedure Draw_Text_Field
      (c : Canvas; r : Rect; colors : Theme; text : String;
       focused : Boolean; hot : Boolean)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      face : constant Color := colors.field;
      textX : constant Natural := r.x + 8;
      textY : Natural := r.y;
      cursorX : Natural := textX + UI_Text_Width (text);
      cursor : Rect;
      textCanvas : constant Canvas := With_Clip
        (c, Content_Rect (r, 8, 2));
      B_Top : constant Color :=
        (if focused then colors.accent
         elsif hot then Blend (colors.accent, colors.shadow, 145)
         elsif Dark then colors.darkShadow else colors.shadow);
      B_Bot : constant Color :=
        (if focused then colors.accent
         elsif hot then Blend (colors.accent, colors.shadow, 125)
         elsif Dark then colors.edge else Blend (colors.shadow, colors.panel, 110));
      In_Top : constant Color :=
        (if focused then Blend (colors.accent, face, (if Dark then 85 else 55))
         else Blend (colors.shadow, face, (if Dark then 85 else 38)));
   begin
      if Is_Empty (r) then return; end if;

      Draw_Machined_Box
        (c, r, face, face, B_Top, B_Bot,
         innerTop => In_Top, hasInnerTop => True,
         radius => 3);

      textY := Center_Text_Y (r);

      Draw_UI_Text_Transparent (textCanvas, textX, textY, text, colors.text);
      if focused then
         if cursorX + 2 > r.x + r.w - Natural'Min (8, r.w) then
            cursorX := r.x + r.w - Natural'Min (10, r.w);
         end if;
         cursor := (x => cursorX, y => textY + 2,
                    w => 2, h => Saturating_Sub (UI_Text_Height, 4));
         Fill_Rect (textCanvas, cursor, colors.accent);
      end if;
   end Draw_Text_Field;

   procedure Draw_Text_Edit_Field
      (c : Canvas; r : Rect; colors : Theme; text : String;
       cursor, selectionStart, selectionEnd : Natural;
       focused : Boolean; hot : Boolean; suggestion : String := "";
       masked : Boolean := False; mask : Mask_Style := Fixed_Length;
       placeholder : String := "")
   is
      face : constant Color := colors.field;
      textX : Natural := r.x + 8;
      textY : Natural := r.y;
      cursorX : Natural := textX;
      caret : Rect;
      textCanvas : constant Canvas := With_Clip
        (c, Content_Rect (r, 8, 2));
   begin
      if Is_Empty (r) then return; end if;
      if masked then
         declare
            package M renames CuBit.UI_Masking;
            use type M.Style;
            Shown : constant Natural := M.Shown_Length (text'Length, mask);
            Stand_In : constant String (1 .. Shown) :=
              (if mask = Per_Character then [others => M.Mask_Character]
               else M.Fixed_Mask (1 .. Shown));
            Selected : constant Boolean :=
              Shown > 0 and then selectionStart < selectionEnd;
         begin
            Draw_Text_Edit_Field
              (c, r, colors, Stand_In, M.Shown_Position (cursor, text'Length, mask),
               (if mask = Fixed_Length and Selected then 0
                else M.Shown_Position (selectionStart, text'Length, mask)),
               M.Shown_Position (selectionEnd, text'Length, mask), focused, hot,
               placeholder => (if text'Length = 0 then placeholder else ""));
            return;
         end;
      end if;

      declare
         Dark : constant Boolean := Is_Dark_Theme (colors);
         B_Top : constant Color :=
           (if focused then colors.accent
            elsif hot then Blend (colors.accent, colors.shadow, 145)
            elsif Dark then colors.darkShadow else colors.shadow);
         B_Bot : constant Color :=
           (if focused then colors.accent
            elsif hot then Blend (colors.accent, colors.shadow, 125)
            elsif Dark then colors.edge else Blend (colors.shadow, colors.panel, 110));
         In_Top : constant Color :=
           (if focused then Blend (colors.accent, face, (if Dark then 85 else 55))
            else Blend (colors.shadow, face, (if Dark then 85 else 38)));
      begin
         Draw_Machined_Box
           (c, r, face, face, B_Top, B_Bot,
            innerTop => In_Top, hasInnerTop => True,
            radius => 3);
      end;

      textY := Center_Text_Y (r);

      --  The text as one run (kerning, subpixel pens); when the caret lies
      --  past the visible inner width, scroll left along UTF-8 character
      --  boundaries so the caret always tracks the actual glyph boundary.
      declare
         Last       : constant Natural := text'Length;
         Clamped_C  : constant Natural := Natural'Min (cursor, Last);
         Avail_W    : constant Natural := Saturating_Sub (r.w, 18);
         Full_Caret : constant Natural := UI_Text_Caret_X (text, Clamped_C);
         Start_Off  : Natural := 0;
      begin
         if Avail_W > 0 and then Full_Caret > Avail_W and then Last > 0 then
            declare
               Need_Left : constant Natural := Full_Caret - Avail_W;
               Idx       : Positive := text'First;
            begin
               while Idx < text'First + Clamped_C loop
                  exit when UI_Text_Caret_X (text, Idx - text'First) >= Need_Left;
                  Idx := Idx + 1;
                  while Idx < text'First + Clamped_C
                    and then Character'Pos (text (Idx)) in 16#80# .. 16#BF#
                  loop
                     Idx := Idx + 1;
                  end loop;
               end loop;
               Start_Off := Idx - text'First;
            end;
         end if;

         declare
            Vis_Text : constant String :=
              (if Start_Off < Last then text (text'First + Start_Off .. text'Last) else "");
            Vis_Last : constant Natural := Vis_Text'Length;
            Vis_Cur  : constant Natural := Natural'Min (Saturating_Sub (Clamped_C, Start_Off), Vis_Last);
            Vis_S0   : constant Natural := Natural'Min (Saturating_Sub (selectionStart, Start_Off), Vis_Last);
            Vis_S1   : constant Natural := Natural'Min (Saturating_Sub (selectionEnd, Start_Off), Vis_Last);
            From     : constant Natural := textX + UI_Text_Caret_X (Vis_Text, Vis_S0);
            To       : constant Natural := textX + UI_Text_Caret_X (Vis_Text, Vis_S1);
            Selected : constant Boolean := focused and then selectionStart < selectionEnd and then From < To;
            Line     : constant Natural := UI_Text_Height;
         begin
            if Selected then
               Fill_Rect (textCanvas, (From, textY, To - From, Line), colors.selection);
               Draw_UI_Text_Transparent (With_Clip (textCanvas, (0, textY, From, Line)), textX, textY, Vis_Text, colors.text);
               Draw_UI_Text_Transparent (With_Clip (textCanvas, (From, textY, To - From, Line)), textX, textY, Vis_Text,
                                         colors.selectionText);
               Draw_UI_Text_Transparent
                 (With_Clip (textCanvas, (To, textY, Natural'Max (r.x + r.w, To) - To, Line)), textX, textY, Vis_Text,
                  colors.text);
            else
               Draw_UI_Text_Transparent (textCanvas, textX, textY, Vis_Text, colors.text);
            end if;
            cursorX := textX + UI_Text_Caret_X (Vis_Text, Vis_Cur);
            textX := textX + UI_Text_Width (Vis_Text);
         end;
      end;

      if text'Length = 0 and then placeholder'Length > 0 then
         --  Render placeholder cleanly on exact textY baseline, clearing the
         --  caret when focused and clipping within textCanvas (UI-065.2).
         declare
            Place_X : constant Natural := (if focused then textX + 4 else textX);
            Avail_W : constant Natural :=
              (if r.x + r.w > Place_X + 8 then (r.x + r.w) - Place_X - 8 else 0);
         begin
            Draw_UI_Text_Transparent
              (textCanvas, Place_X, textY, Fit_UI_Text (placeholder, Avail_W), colors.muted);
         end;
      elsif focused and then cursor = text'Length and then
        selectionStart = selectionEnd
      then
         Draw_UI_Text_Transparent (textCanvas, textX, textY, suggestion, colors.muted);
      end if;

      if focused then
         if cursorX + 2 > r.x + r.w - Natural'Min (8, r.w) then
            cursorX := r.x + r.w - Natural'Min (10, r.w);
         end if;
         caret := (x => cursorX, y => textY + 2,
                   w => 2, h => Saturating_Sub (UI_Text_Height, 4));
         Fill_Rect (textCanvas, caret, colors.accent);
      end if;
   end Draw_Text_Edit_Field;

   procedure Draw_Multiline_Text_Edit
      (c : Canvas; r : Rect; colors : Theme; text : String;
       firstLine, visibleLines, cursor, selectionStart, selectionEnd : Positive;
       focused : Boolean; hot : Boolean; firstColumn : Positive := 1)
   is
   begin
      Draw_Multiline_Text_Edit_Multiple
         (c, r, colors, text, firstLine, visibleLines,
         [(cursor, selectionStart, selectionEnd)], focused, hot, firstColumn);
   end Draw_Multiline_Text_Edit;

   procedure Draw_Multiline_Text_Edit_Multiple
      (c : Canvas; r : Rect; colors : Theme; text : String;
       firstLine, visibleLines : Positive; cursors : Text_Cursor_States;
       focused : Boolean; hot : Boolean; firstColumn : Positive := 1)
   is
      Plain_Text : constant Text_Style_Spans :=
        [(firstPosition => 1, lastPosition => 1,
          foreground => colors.text,
          decoration => No_Text_Decoration, decorationColor => 0)];
   begin
      Draw_Multiline_Text_Edit_Multiple_Styled
        (c, r, colors, text, firstLine, visibleLines, cursors, Plain_Text,
         focused, hot, firstColumn);
   end Draw_Multiline_Text_Edit_Multiple;

   procedure Draw_Multiline_Text_Edit_Multiple_Styled
      (c : Canvas; r : Rect; colors : Theme; text : String;
       firstLine, visibleLines : Positive; cursors : Text_Cursor_States;
       styles : Text_Style_Spans;
       focused : Boolean; hot : Boolean; firstColumn : Positive := 1)
   is
      face : Color := colors.field;
      lineHeight : constant Natural := Code_Text_Height + Multiline_Line_Gap;
      line : Positive := 1;
      column : Positive := 1;
      textX : Natural := r.x + Multiline_Text_Left;
      textY : Natural := r.y + Multiline_Text_Top;
      charW : Natural;
      fg : Color;
      bg : Color;
      absolutePosition : Positive := 1;
      lastVisible : constant Natural := firstLine + visibleLines - 1;
      styleIndex : Positive := styles'First;
      hasStyle : Boolean := styles'Length > 0;
      previousStyleEnd : Natural := 0;
      textCanvas : constant Canvas := With_Clip
        (c, (x => r.x + 3, y => r.y + 3,
             w => (if r.w > 6 then r.w - 6 else 0),
             h => (if r.h > 6 then r.h - 6 else 0)));

      function Selected (Position : Positive) return Boolean is
      begin
         for State of cursors loop
            if Position >= State.selectionStart and then
              Position < State.selectionEnd
            then
               return True;
            end if;
         end loop;
         return False;
      end Selected;

      function Foreground_At (Position : Positive) return Color is
      begin
         while hasStyle and then
           Position > styles (styleIndex).lastPosition
         loop
            if styleIndex = styles'Last then
               hasStyle := False;
            else
               styleIndex := styleIndex + 1;
            end if;
         end loop;
         if hasStyle and then
           Position >= styles (styleIndex).firstPosition and then
           Position <= styles (styleIndex).lastPosition
         then
            return styles (styleIndex).foreground;
         end if;
         return colors.text;
      end Foreground_At;

      function Underlined_At (Position : Positive) return Boolean is
        (hasStyle and then
         Position >= styles (styleIndex).firstPosition and then
         Position <= styles (styleIndex).lastPosition and then
         styles (styleIndex).decoration = Text_Underline);

      function Decoration_Color_At (Position : Positive) return Color is
        (if Underlined_At (Position) then
            styles (styleIndex).decorationColor
         else 0);

      procedure Draw_Carets (Position : Positive) is
      begin
         if not focused then return; end if;
         for State of cursors loop
            if Position = State.cursor and then
              textX + 1 < r.x + r.w and then textY < r.y + r.h
            then
               Fill_Rect
                 (textCanvas, (x => textX, y => textY + 1,
                    w => 1, h => Code_Text_Height), colors.accent);
            end if;
         end loop;
      end Draw_Carets;
   begin
      --  Reject the complete decoration set if it is not a valid ordered,
      --  non-overlapping view of this document.  Decorations are optional;
      --  malformed ones must never affect editor correctness or safety.
      if hasStyle then
         for Style of styles loop
            if Style.firstPosition > Style.lastPosition or else
              Style.lastPosition > text'Length or else
              Style.firstPosition <= previousStyleEnd
            then
               hasStyle := False;
               exit;
            end if;
            previousStyleEnd := Style.lastPosition;
         end loop;
      end if;
      if hot then face := Blend (colors.panel, colors.field, 60); end if;
      declare
         Dark : constant Boolean := Is_Dark_Theme (colors);
         B_Top : constant Color :=
           (if focused then colors.accent
            elsif Dark then colors.darkShadow else colors.shadow);
         B_Bot : constant Color :=
           (if focused then colors.accent
            elsif Dark then colors.edge else Blend (colors.shadow, colors.panel, 110));
         In_Top : constant Color :=
           (if focused then Blend (colors.accent, face, (if Dark then 85 else 55))
            else Blend (colors.shadow, face, (if Dark then 85 else 38)));
      begin
         Draw_Machined_Box
           (c, r, face, face, B_Top, B_Bot,
            innerTop => In_Top, hasInnerTop => True,
            radius => 3);
      end;

      for index in text'Range loop
         if line >= firstLine and then line <= lastVisible and then
           column >= firstColumn
         then
            textY := r.y + Multiline_Text_Top + (line - firstLine) * lineHeight;
            if text (index) /= ASCII.LF then
               if Selected (absolutePosition) then
                  fg := colors.selectionText;
                  bg := colors.selection;
               else
                  fg := Foreground_At (absolutePosition);
                  bg := face;
               end if;
               Draw_Code_Text
                 (textCanvas, textX, textY, text (index .. index), fg, bg);
               charW := Code_Text_Width (text (index .. index));
               if not Selected (absolutePosition) and then
                 Underlined_At (absolutePosition)
               then
                  Fill_Rect
                    (textCanvas,
                     (x => textX, y => textY + Code_Text_Height - 1,
                      w => charW, h => 1),
                     Decoration_Color_At (absolutePosition));
               end if;
            end if;
            Draw_Carets (absolutePosition);
            if text (index) /= ASCII.LF then
               textX := textX + charW;
            end if;
         end if;
         if text (index) = ASCII.LF then
            line := line + 1;
            column := 1;
            textX := r.x + Multiline_Text_Left;
         else
            column := column + 1;
         end if;
         absolutePosition := absolutePosition + 1;
      end loop;

      if line >= firstLine and then line <= lastVisible and then
        column >= firstColumn
      then
         textY := r.y + Multiline_Text_Top + (line - firstLine) * lineHeight;
         Draw_Carets (absolutePosition);
      end if;
   end Draw_Multiline_Text_Edit_Multiple_Styled;

   procedure Draw_Checkbox
      (c : Canvas; r : Rect; colors : Theme;
       checked : Boolean; hot : Boolean; active : Boolean;
       enabled : Boolean := True;
       label : String := "")
   is
      pc : constant Canvas := With_Clip (c, r);
      Dark : constant Boolean := Is_Dark_Theme (colors);
      boxSide : constant Natural :=
        (if label'Length = 0 then Natural'Min (r.w, r.h)
         else Natural'Min (CuBit.UI_Metrics.Default_Checkbox_Size, Natural'Min (r.w, r.h)));
      box : constant Rect :=
        (if label'Length = 0 then r
         else (r.x, r.y + (r.h - boxSide) / 2, boxSide, boxSide));
      mark : constant Color := (if enabled then colors.selectionText else colors.muted);
      textGap : constant := 6;
      textLeft : constant Natural := box.x + box.w + textGap;
      textRoom : constant Natural :=
        (if r.x + r.w > textLeft then (r.x + r.w) - textLeft else 0);
      textColor : constant Color := (if enabled then colors.text else colors.muted);
   begin
      if Is_Empty (r) then return; end if;
      if not enabled then
         Draw_Machined_Box
           (pc, box, colors.face, colors.face, colors.edge, colors.edge,
            innerTop => colors.face, hasInnerTop => False, radius => 2);
      elsif checked then
         Draw_Machined_Box
           (pc, box, colors.selection, colors.selection,
            Scale_Color (colors.selection, 68, 100), Scale_Color (colors.selection, 68, 100),
            innerTop => Blend (colors.highlight, colors.selection, 65), hasInnerTop => True,
            radius => 2);
      else
         Draw_Machined_Box
           (pc, box, colors.field, colors.field,
            (if hot or else active then colors.accent
             elsif Dark then colors.darkShadow else colors.shadow),
            (if hot or else active then colors.accent
             elsif Dark then colors.edge else Blend (colors.shadow, colors.panel, 110)),
            innerTop => Blend (colors.shadow, colors.field, (if Dark then 85 else 38)),
            hasInnerTop => True,
            radius => 2);
      end if;
      if checked and then box.w >= 10 and then box.h >= 10 then
         Draw_Checkmark_Glyph (pc, box, mark);
      end if;
      if label'Length > 0 and then textRoom > 0 then
         Draw_UI_Text_Transparent
           (With_Clip (pc, (textLeft, r.y, textRoom, r.h)),
            textLeft, Center_Text_Y (r), Fit_UI_Text (label, textRoom), textColor);
      end if;
   end Draw_Checkbox;

   procedure Draw_Segment
      (c : Canvas; r : Rect; colors : Theme;
       label : String; selected : Boolean; hot : Boolean; active : Boolean;
       isFirst : Boolean := False; isLast : Boolean := False;
       enabled : Boolean := True)
   is
      pc : constant Canvas := With_Clip (c, r);
      topCol, botCol, fg : Color;
      inner : constant Rect := Content_Rect (r, 2, 2);
      textW : Natural;
      tx : Natural;
   begin
      if Is_Empty (r) then return; end if;
      if not enabled then
         Fill_Rect (pc, r, colors.face);
         fg := colors.muted;
      elsif selected or else active then
         topCol := Blend (colors.accent, colors.darkShadow, 210);
         botCol := Blend (colors.accent, colors.highlight, 225);
         Fill_Vertical_Gradient (pc, r, topCol, botCol);
         fg := colors.selectionText;
      elsif hot then
         topCol := Blend (colors.highlight, colors.face, 140);
         botCol := Blend (colors.face, colors.accent, 220);
         Fill_Vertical_Gradient (pc, r, topCol, botCol);
         fg := colors.text;
      else
         topCol := Blend (colors.highlight, colors.face, 90);
         botCol := Blend (colors.shadow, colors.face, 30);
         Fill_Vertical_Gradient (pc, r, topCol, botCol);
         fg := colors.text;
      end if;

      --  3D beveled frame: sunken when selected/pressed, raised otherwise.
      if selected or else active then
         Stroke_Rect (pc, r, Blend (colors.darkShadow, colors.accent, 140),
                      Blend (colors.highlight, colors.accent, 120));
      else
         Stroke_Rect (pc, r, colors.highlight, Control_Edge (colors));
         if not isFirst and then r.w > 1 then
            Fill_Rect (pc, (r.x, r.y + 1, 1, Natural'Max (0, r.h - 2)), colors.shadow);
         end if;
         if not isLast and then r.w > 1 then
            Fill_Rect (pc, (r.x + r.w - 1, r.y + 1, 1, Natural'Max (0, r.h - 2)), colors.shadow);
         end if;
      end if;

      if not Is_Empty (inner) and then label'Length > 0 then
         declare
            Fitted : constant String := Fit_UI_Text (label, inner.w);
         begin
            textW := UI_Text_Width (Fitted);
            tx := inner.x + (if inner.w > textW then (inner.w - textW) / 2 else 0);
            Draw_UI_Text_Transparent (With_Clip (pc, inner), tx, Center_Text_Y (r), Fitted, fg);
         end;
      end if;
   end Draw_Segment;

   -- Small circular coverage masks are prepared once, never during painting.
   -- Four-by-four coverage keeps the 14px radio round without floating point.
   type Radio_Coverage_Table is
     array (Natural range 0 .. 14, Natural range 0 .. 13,
            Natural range 0 .. 13) of Unsigned_8;
   function Build_Radio_Coverage return Radio_Coverage_Table is
      Result : Radio_Coverage_Table := [others => [others => [others => 0]]];
      Count : Natural;
      DX, DY : Integer;
   begin
      for Size in 1 .. 14 loop
         for Y in 0 .. Size - 1 loop
            for X in 0 .. Size - 1 loop
               Count := 0;
               for SY in 0 .. 3 loop
                  DY := 8 * Y + 2 * SY + 1 - 4 * Size;
                  for SX in 0 .. 3 loop
                     DX := 8 * X + 2 * SX + 1 - 4 * Size;
                     if DX * DX + DY * DY <= 16 * Size * Size then
                        Count := Count + 1;
                     end if;
                  end loop;
               end loop;
               Result (Size, Y, X) := Unsigned_8 ((Count * 255 + 8) / 16);
            end loop;
         end loop;
      end loop;
      return Result;
   end Build_Radio_Coverage;
   Radio_Coverage : constant Radio_Coverage_Table := Build_Radio_Coverage;

   procedure Draw_Radio_Button
      (c : Canvas; r : Rect; colors : Theme;
       selected : Boolean; hot : Boolean; active : Boolean; label : String;
       enabled : Boolean := True)
   is
      pc : constant Canvas := With_Clip (c, r);
      size : constant Natural := Natural'Min (14, Natural'Min (r.w, r.h));
      box : constant Rect := (r.x, r.y + (r.h - size) / 2, size, size);
      edge : constant Color :=
        (if not enabled then colors.muted
         elsif selected or else hot or else active then colors.accent
         else Control_Edge (colors));
      innerFill : constant Color := (if enabled then colors.field else colors.face);
      dotColor  : constant Color := (if enabled then colors.accent else colors.muted);
      textColor : constant Color := (if enabled then colors.text else colors.muted);
      procedure Disc (B : Rect; Fill, Background : Color) is
         X, Last : Natural;
         Coverage : Unsigned_8;
      begin
         if Is_Empty (B) then return; end if;
         for Y in 0 .. B.h - 1 loop
            X := 0;
            while X < B.w loop
               Coverage := Radio_Coverage (B.w, Y, X);
               Last := X + 1;
               while Last < B.w and then
                 Radio_Coverage (B.w, Y, Last) = Coverage
               loop
                  Last := Last + 1;
               end loop;
               if Coverage > 0 then
                  Fill_Rect (pc, (B.x + X, B.y + Y, Last - X, 1),
                    Blend (Fill, Background, Coverage));
               end if;
               X := Last;
            end loop;
         end loop;
      end Disc;
   begin
      if Is_Empty (r) then return; end if;
      Disc (box, edge, colors.panel);
      Disc (Content_Rect (box, 1, 1), innerFill, edge);
      if selected then
         Disc (Content_Rect (box, 4, 4), dotColor, innerFill);
      end if;
      Draw_UI_Text_Transparent
        (With_Clip (pc, (r.x + Natural'Min (22, r.w), r.y,
           r.w - Natural'Min (22, r.w), r.h)),
         r.x + 22, Center_Text_Y (r),
         Fit_UI_Text (label, (if r.w > 22 then r.w - 22 else 0)), textColor);
   end Draw_Radio_Button;

   procedure Draw_List_Item
      (c : Canvas; r : Rect; colors : Theme;
       selected : Boolean; hot : Boolean; label : String)
   is
      bg : Color := colors.field;
      fg : Color := colors.text;
   begin
      if Is_Empty (r) then return; end if;
      if selected then
         bg := colors.selection;
         fg := colors.selectionText;
         Fill_Vertical_Gradient
           (c, r,
            Scale_Color (colors.selection, 112, 100),
            Scale_Color (colors.selection, 92, 100));
         Draw_Emphasis_Text_Transparent
           (With_Clip (c, Content_Rect (r, 8, 2)), r.x + 8, Center_Text_Y (r),
            Fit_UI_Text (label, (if r.w > 16 then r.w - 16 else 0)), fg);
      else
         if hot then
            bg := Blend (colors.panel, colors.field, 155);
         end if;
         Fill_Rect (c, r, bg);
         Draw_UI_Text_Transparent
           (With_Clip (c, Content_Rect (r, 8, 2)), r.x + 8, Center_Text_Y (r),
            Fit_UI_Text (label, (if r.w > 16 then r.w - 16 else 0)), fg);
      end if;
   end Draw_List_Item;

   procedure Draw_Menu_Item
      (c : Canvas; r : Rect; colors : Theme;
       hot : Boolean; active : Boolean; enabled : Boolean;
       label : String)
   is
      bg : Color := colors.panel;
      fg : Color := colors.text;
      icon : constant Rect := (x => r.x + 5, y => r.y + 4, w => 14, h => 14);
   begin
      if not enabled then
         fg := colors.muted;
      elsif active then
         bg := colors.accent;
         fg := colors.edge;
      elsif hot then
         bg := colors.face;
      end if;

      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, bg);
      if enabled then
         Fill_Rect (With_Clip (c, r), icon, colors.face);
         Stroke_Rect (With_Clip (c, r), icon, Control_Edge (colors), Control_Edge (colors));
      else
         Stroke_Rect (With_Clip (c, r), icon, Control_Edge (colors), Control_Edge (colors));
      end if;
      Draw_UI_Text_Fitted (c, Content_Rect (r, 6, 2), r.x + 30, Center_Text_Y (r), label, fg, bg);
   end Draw_Menu_Item;

   function Layout_Horizontal_Slider
      (r : Rect;
       minValue, maxValue, value : Natural) return Horizontal_Slider_Layout
   is
      result : Horizontal_Slider_Layout;
      thumbWidth : constant Natural := Natural'Min (14, r.w);
      thumbHeight : constant Natural :=
        (if r.h > 6 then Natural'Min (20, r.h - 4) else r.h);
      inset : constant Natural :=
        (if r.w > thumbWidth + 2 then 1 else 0);
      span : Natural := 1;
      pos  : Natural := 0;
      travel : Natural := 0;
      trackH : constant Natural := Natural'Min (5, r.h);
      trackY : Natural := r.y;
   begin
      result.minimumThumbX := r.x + inset;
      result.maximumThumbX := result.minimumThumbX;
      if r.w >= thumbWidth + inset then
         result.maximumThumbX := r.x + r.w - thumbWidth - inset;
      end if;
      travel := result.maximumThumbX - result.minimumThumbX;
      if maxValue > minValue then
         span := maxValue - minValue;
      end if;
      if value > minValue then
         pos := Natural'Min (value - minValue, span);
      end if;
      result.thumb :=
        (x => result.minimumThumbX + (pos * travel) / span,
         y => r.y + (if r.h > thumbHeight then (r.h - thumbHeight) / 2 else 0),
         w => thumbWidth,
         h => thumbHeight);
      if r.h >= trackH then
         trackY := r.y + (r.h - trackH) / 2;
      end if;
      if thumbWidth > 0 then
         result.track :=
           (x => result.minimumThumbX + thumbWidth / 2,
            y => trackY,
            w => travel + 1,
            h => trackH);
      end if;
      return result;
   end Layout_Horizontal_Slider;

   procedure Draw_Horizontal_Slider
      (c : Canvas; r : Rect; colors : Theme;
       minValue, maxValue, value : Natural;
       hot : Boolean; active : Boolean)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      layout : constant Horizontal_Slider_Layout :=
        Layout_Horizontal_Slider (r, minValue, maxValue, value);
      fillColor : constant Color := (if active then colors.good else colors.accent);
      Track_Bg : constant Color := Blend (colors.shadow, colors.panel, (if Dark then 95 else 42));
      Thumb_Top : constant Color :=
        (if active then Blend (colors.shadow, colors.face, 45)
         elsif hot then colors.highlight
         else Blend (colors.highlight, colors.face, (if Dark then 70 else 155)));
      Thumb_Bot : constant Color :=
        (if active then colors.face
         else Blend (colors.shadow, colors.face, (if Dark then 55 else 42)));
      Thumb_Border : constant Color :=
        (if hot or else active then colors.accent
         elsif Dark then colors.darkShadow else colors.shadow);
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, colors.panel);
      if not Is_Empty (layout.track) then
         Draw_Machined_Box
           (c, layout.track, Track_Bg, Track_Bg,
            (if Dark then colors.darkShadow else colors.shadow),
            (if Dark then colors.edge else Blend (colors.shadow, colors.panel, 110)),
            innerTop => Track_Bg, hasInnerTop => False,
            radius => 2);
         declare
            Fill_W : constant Natural :=
              (if layout.thumb.x + layout.thumb.w / 2 > layout.track.x
               then layout.thumb.x + layout.thumb.w / 2 - layout.track.x else 0);
         begin
            if Fill_W > 1 and then layout.track.h > 2 then
               Fill_Rect
                 (c, (x => layout.track.x + 1, y => layout.track.y + 1,
                      w => Natural'Min (Fill_W, (if layout.track.w > 2 then layout.track.w - 2 else 0)),
                      h => layout.track.h - 2),
                  fillColor);
            elsif Fill_W > 0 then
               Fill_Rect
                 (c, (x => layout.track.x, y => layout.track.y,
                      w => Natural'Min (Fill_W, layout.track.w),
                      h => layout.track.h),
                  fillColor);
            end if;
         end;
      end if;
      if not Is_Empty (layout.thumb) then
         Draw_Machined_Box
           (c, layout.thumb, Thumb_Top, Thumb_Bot,
            Thumb_Border, colors.darkShadow,
            innerTop => colors.highlight, hasInnerTop => not active,
            radius => 2);
         --  Machined center precision indicator pip.
         if layout.thumb.w >= 8 and then layout.thumb.h >= 10 then
            Fill_Rect
              (c, (x => layout.thumb.x + layout.thumb.w / 2 - 1,
                   y => layout.thumb.y + 4,
                   w => 2,
                   h => layout.thumb.h - 8),
               fillColor);
         end if;
      end if;
   end Draw_Horizontal_Slider;

   function Layout_Vertical_Slider
      (r : Rect;
       minValue, maxValue, value : Natural) return Vertical_Slider_Layout
   is
      result : Vertical_Slider_Layout;
      trackW : Natural;
      thumbW : Natural;
      thumbH : Natural;
      clamped : Natural;
      span : Natural := 1;
      travel : Natural := 0;
   begin
      if Is_Empty (r) then
         return result;
      end if;
      trackW := Natural'Min (r.w, 6);
      thumbW := Natural'Min (r.w, 16);
      thumbH := Natural'Min (r.h, 12);
      result.track :=
        (x => r.x + (r.w - trackW) / 2,
         y => r.y + thumbH / 2,
         w => trackW,
         h => (if r.h > thumbH then r.h - thumbH else r.h));
      result.minimumThumbY := r.y;
      result.maximumThumbY := r.y + (if r.h > thumbH then r.h - thumbH else 0);
      clamped := Natural'Max (minValue, Natural'Min (maxValue, value));
      if maxValue > minValue then
         span := maxValue - minValue;
      end if;
      travel := result.maximumThumbY - result.minimumThumbY;
      --  Vertical slider: maxValue at top (minimumThumbY), minValue at bottom (maximumThumbY).
      result.thumb :=
        (x => r.x + (r.w - thumbW) / 2,
         y => (if maxValue > minValue
               then result.maximumThumbY - ((clamped - minValue) * travel) / span
               else result.maximumThumbY),
         w => thumbW,
         h => thumbH);
      return result;
   end Layout_Vertical_Slider;

   procedure Draw_Vertical_Slider
      (c : Canvas; r : Rect; colors : Theme;
       minValue, maxValue, value : Natural;
       hot : Boolean; active : Boolean;
       transparentBg : Boolean := False)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      layout : constant Vertical_Slider_Layout :=
        Layout_Vertical_Slider (r, minValue, maxValue, value);
      fillColor : constant Color := (if active then colors.good else colors.accent);
      Track_Bg : constant Color :=
        (if transparentBg then Color (16#0C1218#)
         else Blend (colors.shadow, colors.panel, (if Dark then 95 else 42)));
      Thumb_Top : constant Color :=
        (if active then Blend (colors.shadow, colors.face, 45)
         elsif hot then colors.highlight
         else Blend (colors.highlight, colors.face, (if Dark then 70 else 155)));
      Thumb_Bot : constant Color :=
        (if active then colors.face
         else Blend (colors.shadow, colors.face, (if Dark then 55 else 42)));
      Thumb_Border : constant Color :=
        (if hot or else active then colors.accent
         elsif Dark then colors.darkShadow else colors.shadow);
   begin
      if Is_Empty (r) then return; end if;
      if not transparentBg then
         Fill_Rect (c, r, colors.panel);
      end if;
      if not Is_Empty (layout.track) then
         Draw_Machined_Box
           (c, layout.track, Track_Bg, Track_Bg,
            (if Dark or else transparentBg then colors.darkShadow else colors.shadow),
            (if Dark or else transparentBg then colors.edge else Blend (colors.shadow, colors.panel, 110)),
            innerTop => Track_Bg, hasInnerTop => False,
            radius => 2);
         declare
            Thumb_Mid_Y : constant Natural := layout.thumb.y + layout.thumb.h / 2;
            Track_Bot_Y : constant Natural := layout.track.y + layout.track.h;
            Fill_H : constant Natural :=
              (if Track_Bot_Y > Thumb_Mid_Y then Track_Bot_Y - Thumb_Mid_Y else 0);
         begin
            if Fill_H > 1 and then layout.track.w > 2 then
               Fill_Rect
                 (c, (x => layout.track.x + 1,
                      y => Natural'Max (layout.track.y + 1, Thumb_Mid_Y),
                      w => layout.track.w - 2,
                      h => Natural'Min (Fill_H, (if Track_Bot_Y > Thumb_Mid_Y + 1 then Track_Bot_Y - Thumb_Mid_Y - 1 else 0))),
                  fillColor);
            end if;
         end;
      end if;
      if not Is_Empty (layout.thumb) then
         Draw_Machined_Box
           (c, layout.thumb, Thumb_Top, Thumb_Bot,
            Thumb_Border, colors.darkShadow,
            innerTop => colors.highlight, hasInnerTop => not active,
            radius => 2);
         --  Machined horizontal center precision pip.
         if layout.thumb.w >= 10 and then layout.thumb.h >= 8 then
            Fill_Rect
              (c, (x => layout.thumb.x + 3,
                   y => layout.thumb.y + layout.thumb.h / 2 - 1,
                   w => layout.thumb.w - 6,
                   h => 2),
               fillColor);
         end if;
      end if;
   end Draw_Vertical_Slider;

   function Layout_Vertical_Scrollbar
      (r : Rect;
       minValue, maxValue, value : Natural;
       pageSize : Positive := 1) return Vertical_Scrollbar_Layout
   is
      buttonExtent : constant Natural := Natural'Min (r.w, r.h / 2);
      result : Vertical_Scrollbar_Layout;
      total : constant Natural :=
        (if maxValue >= minValue then maxValue - minValue + 1 else 1);
      shown : constant Natural := Natural'Min (pageSize, total);
      span : Natural := 1;
      pos : Natural := 0;
      thumbHeight : Natural := 0;
      travel : Natural := 0;
   begin
      result.decrementButton :=
        (x => r.x, y => r.y, w => r.w, h => buttonExtent);
      result.incrementButton :=
        (x => r.x, y => r.y + r.h - buttonExtent,
         w => r.w, h => buttonExtent);
      result.trackFrame :=
        (x => r.x, y => r.y + buttonExtent, w => r.w,
         h => (if r.h > buttonExtent * 2
               then r.h - buttonExtent * 2 else 0));
      result.track := result.trackFrame;
      result.maximumValue :=
        (if shown >= total then minValue else maxValue - shown + 1);

      if result.maximumValue > minValue then
         span := result.maximumValue - minValue;
      end if;
      if value > minValue then
         pos := Natural'Min (value - minValue, span);
      end if;
      if not Is_Empty (result.track) and then shown < total then
         thumbHeight := Natural'Max (12, result.track.h * shown / total);
         thumbHeight := Natural'Min (thumbHeight, result.track.h);
         travel := result.track.h - thumbHeight;
         result.thumb :=
           (x => result.track.x,
            y => result.track.y + (pos * travel) / span,
            w => result.track.w, h => thumbHeight);
      end if;
      return result;
   end Layout_Vertical_Scrollbar;

   function Layout_Horizontal_Scrollbar
      (r : Rect;
       minValue, maxValue, value : Natural;
       pageSize : Positive := 1) return Horizontal_Scrollbar_Layout
   is
      buttonExtent : constant Natural := Natural'Min (r.h, r.w / 2);
      result : Horizontal_Scrollbar_Layout;
      total : constant Natural :=
        (if maxValue >= minValue then maxValue - minValue + 1 else 1);
      shown : constant Natural := Natural'Min (pageSize, total);
      span : Natural := 1;
      pos : Natural := 0;
      thumbWidth : Natural := 0;
      travel : Natural := 0;
   begin
      result.decrementButton :=
        (x => r.x, y => r.y, w => buttonExtent, h => r.h);
      result.incrementButton :=
        (x => r.x + r.w - buttonExtent, y => r.y,
         w => buttonExtent, h => r.h);
      result.trackFrame :=
        (x => r.x + buttonExtent, y => r.y,
         w => (if r.w > buttonExtent * 2
               then r.w - buttonExtent * 2 else 0),
         h => r.h);
      result.track := result.trackFrame;
      result.maximumValue :=
        (if shown >= total then minValue else maxValue - shown + 1);

      if result.maximumValue > minValue then
         span := result.maximumValue - minValue;
      end if;
      if value > minValue then
         pos := Natural'Min (value - minValue, span);
      end if;
      if not Is_Empty (result.track) and then shown < total then
         thumbWidth := Natural'Max (12, result.track.w * shown / total);
         thumbWidth := Natural'Min (thumbWidth, result.track.w);
         travel := result.track.w - thumbWidth;
         result.thumb :=
           (x => result.track.x + (pos * travel) / span,
            y => result.track.y,
            w => thumbWidth, h => result.track.h);
      end if;
      return result;
   end Layout_Horizontal_Scrollbar;

   procedure Apply_Wheel_Scroll
      (value : in out Natural;
       minValue, maxValue : Natural;
       wheelDelta : Integer;
       step : Positive := 3)
   is
   begin
      if maxValue <= minValue then
         value := minValue;
      elsif value < minValue then
         value := minValue;
      elsif value > maxValue then
         value := maxValue;
      elsif wheelDelta > 0 then
         value :=
           (if value - minValue > step then value - step else minValue);
      elsif wheelDelta < 0 then
         value :=
           (if maxValue - value > step then value + step else maxValue);
      end if;
   end Apply_Wheel_Scroll;

   procedure Draw_Arrow_Button
      (c : Canvas; r : Rect; colors : Theme; style : Button_Style;
       direction : Arrow_Direction)
   is
      package LUT renames CuBit.UI.Machined_LUTs;
      pc : constant Canvas := With_Clip (c, r);
      --  Machined Alloy buttons depress straight down (+1px Y) without kicking
      --  the arrow horizontally off the scrollbar midline.
      press_y : constant Integer := (if style = Button_Pressed then 1 else 0);
      ink : constant Color := (if style = Button_Disabled then colors.muted else colors.text);
      Use_Even : constant Boolean :=
        (case direction is
            when Arrow_Up | Arrow_Down     => r.w mod 2 = 0,
            when Arrow_Left | Arrow_Right  => r.h mod 2 = 0);
      G : constant LUT.Micro_Glyph :=
        (if Use_Even then
           (case direction is
               when Arrow_Up    => LUT.Glyph_Chevron_Up_Even,
               when Arrow_Down  => LUT.Glyph_Chevron_Down_Even,
               when Arrow_Left  => LUT.Glyph_Chevron_Left_Even,
               when Arrow_Right => LUT.Glyph_Chevron_Right_Even)
         else
           (case direction is
               when Arrow_Up    => LUT.Glyph_Chevron_Up,
               when Arrow_Down  => LUT.Glyph_Chevron_Down,
               when Arrow_Left  => LUT.Glyph_Chevron_Left,
               when Arrow_Right => LUT.Glyph_Chevron_Right));
   begin
      if Is_Empty (r) then return; end if;
      Draw_Button_Frame (pc, r, colors, style);
      if r.w < 7 or else r.h < 7 then return; end if;
      Draw_Micro_Glyph (pc, r, G, ink, dx => 0, dy => press_y, Even_Center => Use_Even);
   end Draw_Arrow_Button;

   procedure Draw_Vertical_Scrollbar
      (c : Canvas; r : Rect; colors : Theme;
       minValue, maxValue, value : Natural;
       hot : Boolean; active : Boolean; pageSize : Positive := 1;
       pressedPart : Scrollbar_Part := Scrollbar_Thumb)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      layout : constant Vertical_Scrollbar_Layout :=
        Layout_Vertical_Scrollbar
          (r, minValue, maxValue, value, pageSize);
      total : constant Natural :=
        (if maxValue >= minValue then maxValue - minValue + 1 else 1);
      shown : constant Natural := Natural'Min (pageSize, total);
      Track_Bg : constant Color := Blend (colors.shadow, colors.panel, (if Dark then 92 else 36));
      canDecrement : constant Boolean :=
        shown < total and then value > minValue;
      canIncrement : constant Boolean :=
        shown < total and then value < layout.maximumValue;
      Thumb_Top : constant Color :=
        (if active then Blend (colors.shadow, colors.face, 40)
         elsif hot then Blend (colors.highlight, colors.face, (if Dark then 105 else 190))
         else Blend (colors.highlight, colors.face, (if Dark then 55 else 115)));
      Thumb_Bot : constant Color :=
        (if active then colors.face
         elsif hot then Blend (colors.accent, colors.face, 24)
         else Blend (colors.shadow, colors.face, (if Dark then 55 else 42)));
      Thumb_Border : constant Color :=
        (if hot or else active then colors.accent
         elsif Dark then colors.darkShadow else colors.shadow);
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, Track_Bg);
      Fill_Rect (c, (r.x, r.y, 1, r.h), colors.edge);
      Draw_Arrow_Button
        (c, layout.decrementButton, colors,
         (if not canDecrement then Button_Disabled
          elsif active and then pressedPart = Scrollbar_Decrement then Button_Pressed
          else Button_Normal), Arrow_Up);
      Draw_Arrow_Button
        (c, layout.incrementButton, colors,
         (if not canIncrement then Button_Disabled
          elsif active and then pressedPart = Scrollbar_Increment then Button_Pressed
          else Button_Normal), Arrow_Down);

      if not Is_Empty (layout.thumb) then
         declare
            T : constant Rect :=
              (if layout.thumb.w > 4 then (layout.thumb.x + 2, layout.thumb.y, layout.thumb.w - 4, layout.thumb.h)
               else layout.thumb);
         begin
            Draw_Machined_Box
              (c, T, Thumb_Top, Thumb_Bot,
               Thumb_Border, colors.darkShadow,
               innerTop => colors.highlight, hasInnerTop => True,
               radius => 2);
            --  Subtle 3-line machined grip at thumb center.
            if T.w >= 8 and then T.h >= 20 then
               declare
                  GY : constant Natural := T.y + T.h / 2 - 3;
               begin
                  for I in 0 .. 2 loop
                     Fill_Rect (c, (T.x + 3, GY + I * 3, T.w - 6, 1), colors.shadow);
                  end loop;
               end;
            end if;
         end;
      end if;
   end Draw_Vertical_Scrollbar;

   procedure Draw_Horizontal_Scrollbar
      (c : Canvas; r : Rect; colors : Theme;
       minValue, maxValue, value : Natural;
       hot : Boolean; active : Boolean; pageSize : Positive := 1;
       pressedPart : Scrollbar_Part := Scrollbar_Thumb)
   is
      Dark : constant Boolean := Is_Dark_Theme (colors);
      layout : constant Horizontal_Scrollbar_Layout :=
        Layout_Horizontal_Scrollbar
          (r, minValue, maxValue, value, pageSize);
      total : constant Natural :=
        (if maxValue >= minValue then maxValue - minValue + 1 else 1);
      shown : constant Natural := Natural'Min (pageSize, total);
      Track_Bg : constant Color := Blend (colors.shadow, colors.panel, (if Dark then 92 else 36));
      canDecrement : constant Boolean :=
        shown < total and then value > minValue;
      canIncrement : constant Boolean :=
        shown < total and then value < layout.maximumValue;
      Thumb_Top : constant Color :=
        (if active then Blend (colors.shadow, colors.face, 40)
         elsif hot then Blend (colors.highlight, colors.face, (if Dark then 105 else 190))
         else Blend (colors.highlight, colors.face, (if Dark then 55 else 115)));
      Thumb_Bot : constant Color :=
        (if active then colors.face
         elsif hot then Blend (colors.accent, colors.face, 24)
         else Blend (colors.shadow, colors.face, (if Dark then 55 else 42)));
      Thumb_Border : constant Color :=
        (if hot or else active then colors.accent
         elsif Dark then colors.darkShadow else colors.shadow);
   begin
      if Is_Empty (r) then return; end if;
      Fill_Rect (c, r, Track_Bg);
      Fill_Rect (c, (r.x, r.y, r.w, 1), colors.edge);
      Draw_Arrow_Button
        (c, layout.decrementButton, colors,
         (if not canDecrement then Button_Disabled
          elsif active and then pressedPart = Scrollbar_Decrement then Button_Pressed
          else Button_Normal), Arrow_Left);
      Draw_Arrow_Button
        (c, layout.incrementButton, colors,
         (if not canIncrement then Button_Disabled
          elsif active and then pressedPart = Scrollbar_Increment then Button_Pressed
          else Button_Normal), Arrow_Right);

      if not Is_Empty (layout.thumb) then
         declare
            T : constant Rect :=
              (if layout.thumb.h > 4 then (layout.thumb.x, layout.thumb.y + 2, layout.thumb.w, layout.thumb.h - 4)
               else layout.thumb);
         begin
            Draw_Machined_Box
              (c, T, Thumb_Top, Thumb_Bot,
               Thumb_Border, colors.darkShadow,
               innerTop => colors.highlight, hasInnerTop => True,
               radius => 2);
            if T.h >= 8 and then T.w >= 20 then
               declare
                  GX : constant Natural := T.x + T.w / 2 - 3;
               begin
                  for I in 0 .. 2 loop
                     Fill_Rect (c, (GX + I * 3, T.y + 3, 1, T.h - 6), colors.shadow);
                  end loop;
               end;
            end if;
         end;
      end if;
   end Draw_Horizontal_Scrollbar;

   function Button
      (bounds : Rect; pointer : Pointer_State) return Widget_Result
   is
      hot : constant Boolean :=
         pointer.enabled and then Point_In_Rect (pointer.x, pointer.y, bounds);
   begin
      return
        (hot       => hot,
         active    => hot and then pointer.down,
         activated => hot and then pointer.released);
   end Button;
   procedure Draw_Focus_Ring (c : Canvas; r : Rect; colors : Theme) is
   begin
      if r.w > 2 * Focus_Ring_Inset and then r.h > 2 * Focus_Ring_Inset then
         Stroke_Rect (c, (r.x + Focus_Ring_Inset, r.y + Focus_Ring_Inset,
                          r.w - 2 * Focus_Ring_Inset, r.h - 2 * Focus_Ring_Inset),
                      colors.selection, colors.selection);
      end if;
   end Draw_Focus_Ring;
end CuBit.UI;
