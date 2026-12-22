------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with Interfaces; use Interfaces;
with CuBit.CVIF.Codec;
with CuBit.Fonts;
with CuBit.UI.Icon_Badges;
with CuBit.UI_Metrics;
with Desktop_Icons;
with Desktop_Icon_Types;
with Glyph_Pen;
with UI_Rect_Geometry;

package body Desktop_Icon_Renderer is
   package IB renames CuBit.UI.Icon_Badges;
   package IE renames CuBit.UI.Icon_Effects;
   package M  renames CuBit.UI_Metrics;
   package RG renames UI_Rect_Geometry;

   use type IC.Icon_Ref;
   use type G.Desktop_Item_Kind, G.Drag_Kind;
   use type CuBit.CVIF.Codec.Decode_Status;

   function To_Rect (B : RG.Box) return CuBit.UI.Rect is
     ((x => B.X, y => B.Y, w => B.W, h => B.H));

   function Item_Icon_Ref (Item : G.Desktop_Item) return IC.Icon_Ref is
   begin
      case Item.Kind is
         when G.Item_Pinned_App =>
            if Item.Icon_Token <= Desktop_Icons.Icon_ID'Pos (Desktop_Icons.Icon_ID'Last) then
               return Desktop_Icon_Types.Stock_Ref_For_App
                 (Desktop_Icons.Icon_ID'Val (Item.Icon_Token), G.Target_Text (Item.Target));
            end if;
            return Desktop_Icon_Types.Stock_Ref_For_App (Desktop_Icons.Files);
         when G.Item_Desktop_Folder =>
            return Desktop_Icon_Types.Stock_Ref_For_File (G.Label_Text (Item.Label), Is_Folder => True);
         when G.Item_Desktop_File =>
            return Desktop_Icon_Types.Stock_Ref_For_File (G.Label_Text (Item.Label), Is_Folder => False);
         when G.Item_Mounted_Volume =>
            return Desktop_Icon_Types.Stock_Ref_For_Volume (G.Target_Text (Item.Target));
      end case;
   end Item_Icon_Ref;

   procedure Acquire_Slot
     (R    : in out Renderer_State;
      Ref  : IC.Icon_Ref;
      Edge : CuBit.UI.Icons.Cache_Edge;
      Idx  : out Natural)
   is
      Status : CuBit.CVIF.Codec.Decode_Status;
   begin
      Idx := 0;
      for I in R.Slots'Range loop
         if R.Slots (I).Used and then R.Slots (I).Ref = Ref and then R.Slots (I).Edge = Edge then
            R.Hits := R.Hits + 1;
            Idx := I;
            return;
         end if;
      end loop;

      R.Misses := R.Misses + 1;
      Idx := R.Next;
      R.Next := (if R.Next = Cache_Capacity then 1 else R.Next + 1);
      R.Slots (Idx).Used := False;
      IC.Load (R.Catalog, Ref, R.Slots (Idx).Obj, Status);
      if Status = CuBit.CVIF.Codec.OK and then R.Slots (Idx).Obj.Loaded then
         CuBit.UI.Icons.Prepare (R.Slots (Idx).Obj, Edge, Use_Tint => False);
         IE.Prepare (R.Slots (Idx).Mask, R.Slots (Idx).Obj);
         R.Slots (Idx).Ref := Ref;
         R.Slots (Idx).Edge := Edge;
         R.Slots (Idx).Used := True;
      else
         Idx := 0;
      end if;
   end Acquire_Slot;

   --  Exact straight-alpha Porter-Duff Src OVER Dst pixel composite.
   procedure Composite_Straight_Pixel
     (Dst     : in out Unsigned_32;
      Src_RGB : Unsigned_32;
      Src_A   : Unsigned_8)
   is
      SA   : constant Unsigned_32 := Unsigned_32 (Src_A);
      DstA : constant Unsigned_32 := Shift_Right (Dst, 24);
   begin
      if SA = 0 then
         return;
      elsif SA = 255 or else DstA = 0 then
         Dst := Shift_Left (SA, 24) or (Src_RGB and 16#00FF_FFFF#);
         return;
      end if;
      declare
         InvA  : constant Unsigned_32 := 255 - SA;
         W_Dst : constant Unsigned_32 := (DstA * InvA + 127) / 255;
         OutA  : constant Unsigned_32 := SA + W_Dst;
         SR    : constant Unsigned_32 := Shift_Right (Src_RGB, 16) and 16#FF#;
         SG    : constant Unsigned_32 := Shift_Right (Src_RGB, 8) and 16#FF#;
         SB    : constant Unsigned_32 := Src_RGB and 16#FF#;
         DR    : constant Unsigned_32 := Shift_Right (Dst, 16) and 16#FF#;
         DG    : constant Unsigned_32 := Shift_Right (Dst, 8) and 16#FF#;
         DB    : constant Unsigned_32 := Dst and 16#FF#;
         OR_C  : constant Unsigned_32 := (SR * SA + DR * W_Dst + OutA / 2) / OutA;
         OG_C  : constant Unsigned_32 := (SG * SA + DG * W_Dst + OutA / 2) / OutA;
         OB_C  : constant Unsigned_32 := (SB * SA + DB * W_Dst + OutA / 2) / OutA;
      begin
         Dst := Shift_Left (Unsigned_32'Min (255, OutA), 24)
            or Shift_Left (Unsigned_32'Min (255, OR_C), 16)
            or Shift_Left (Unsigned_32'Min (255, OG_C), 8)
            or Unsigned_32'Min (255, OB_C);
      end;
   end Composite_Straight_Pixel;

   procedure Put_Alpha_Logical_Pixel
     (C       : CuBit.UI.Canvas;
      LX, LY  : Integer;
      Src_RGB : Unsigned_32;
      Src_A   : Unsigned_8)
   is
      Clip : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, (0, 0, C.width, C.height));
   begin
      if Src_A = 0 or else C.addr = System.Null_Address or else C.pitch mod 4 /= 0
        or else LX < Clip.x or else LX >= Clip.x + Clip.w
        or else LY < Clip.y or else LY >= Clip.y + Clip.h
      then
         return;
      end if;
      declare
         Num : constant Positive := C.densityNumerator;
         Den : constant Positive := C.densityDenominator;
         PX0 : constant Natural := Natural (LX) * Num / Den;
         PY0 : constant Natural := Natural (LY) * Num / Den;
         PX1 : constant Natural := Natural'Max (PX0 + 1, (Natural (LX) + 1) * Num / Den);
         PY1 : constant Natural := Natural'Max (PY0 + 1, (Natural (LY) + 1) * Num / Den);
         Pitch_Px : constant Natural := C.pitch / 4;
      begin
         for Y_Phys in PY0 .. PY1 - 1 loop
            for X_Phys in PX0 .. Natural'Min (Pitch_Px, PX1) - 1 loop
               declare
                  Dst : Unsigned_32
                    with Import, Address => C.addr + Storage_Offset (Y_Phys * C.pitch + X_Phys * 4);
               begin
                  Composite_Straight_Pixel (Dst, Src_RGB, Src_A);
               end;
            end loop;
         end loop;
      end;
   end Put_Alpha_Logical_Pixel;

   --  Straight-alpha translucent fill helper for Alpha_Straight desktop layer.
   procedure Fill_Alpha_Rect
     (C     : CuBit.UI.Canvas;
      Box   : CuBit.UI.Rect;
      Fill  : CuBit.UI.Color;
      Alpha : Unsigned_8)
   is
      Cl : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, Box);
   begin
      if CuBit.UI.Is_Empty (Cl) or else C.addr = System.Null_Address or else C.pitch mod 4 /= 0 then
         return;
      end if;
      declare
         Phys : constant CuBit.UI.Rect :=
           (x => Cl.x * C.densityNumerator / C.densityDenominator,
            y => Cl.y * C.densityNumerator / C.densityDenominator,
            w => Natural'Max (1, Cl.w * C.densityNumerator / C.densityDenominator),
            h => Natural'Max (1, Cl.h * C.densityNumerator / C.densityDenominator));
         Pitch_Px : constant Natural := C.pitch / 4;
      begin
         for Y in Phys.y .. Phys.y + Phys.h - 1 loop
            for X in Phys.x .. Natural'Min (Pitch_Px, Phys.x + Phys.w) - 1 loop
               declare
                  Px : Unsigned_32
                    with Import, Address => C.addr + Storage_Offset (Y * C.pitch + X * 4);
               begin
                  Composite_Straight_Pixel (Px, Unsigned_32 (Fill), Alpha);
               end;
            end loop;
         end loop;
      end;
   end Fill_Alpha_Rect;

   --  Paint a prepared CVIF Icon_Object directly in straight alpha, preserving
   --  true anti-aliased edges and dark/black interior pixels without fringes.
   procedure Draw_Alpha_Icon
     (C     : CuBit.UI.Canvas;
      X, Y  : Natural;
      Obj   : CuBit.UI.Icons.Icon_Object;
      Scale : Unsigned_8 := 255)
   is
      N : constant Natural := Obj.Cached_Edge;
   begin
      if not Obj.Loaded or else N = 0 then
         return;
      end if;
      for Row in 1 .. N loop
         for Col in 1 .. N loop
            declare
               Px : constant Unsigned_32 := Unsigned_32 (Obj.Cache (Row, Col));
               A0 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Px, 24));
               A  : constant Unsigned_8 :=
                 (if Scale = 255 then A0 else Unsigned_8 ((Natural (A0) * Natural (Scale) + 127) / 255));
            begin
               if A > 0 then
                  Put_Alpha_Logical_Pixel (C, Integer (X) + Col - 1, Integer (Y) + Row - 1, Px, A);
               end if;
            end;
         end loop;
      end loop;
   end Draw_Alpha_Icon;

   --  Paint anti-aliased UTF-8 text directly in straight alpha using CuBit.Fonts
   --  glyph coverage masks, eliminating opaque gray fringes on transparent layers.
   procedure Draw_Alpha_Text
     (C         : CuBit.UI.Canvas;
      X, Y      : Natural;
      Text      : String;
      Ink       : CuBit.UI.Color;
      Max_Alpha : Unsigned_8 := 255)
   is
      procedure Visit (Index : Positive; Code : Unsigned_32; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (Index);
         G  : constant CuBit.Fonts.Glyph_Access :=
           CuBit.Fonts.Get_Code (CuBit.Fonts.Sans, Code, CuBit.Fonts.Normal, Glyph_Pen.Phase_Of (Pen));
         GX : constant Integer := Integer (Glyph_Pen.Pixel_Of (Pen)) - Integer (G.Origin);
      begin
         if G.Ink_Width = 0 or else G.Ink_Height = 0 then
            return;
         end if;
         for Row in Natural (G.Ink_Top) .. Natural (G.Ink_Top + G.Ink_Height) - 1 loop
            for Col in Natural (G.Ink_Left) .. Natural (G.Ink_Left + G.Ink_Width) - 1 loop
               declare
                  Cov : constant Unsigned_8 := G.Alpha (Row, Col);
                  A   : constant Unsigned_8 :=
                    (if Max_Alpha = 255 then Cov
                     else Unsigned_8 ((Natural (Cov) * Natural (Max_Alpha) + 127) / 255));
               begin
                  if A > 0 then
                     Put_Alpha_Logical_Pixel (C, GX + Col, Integer (Y) + Row, Unsigned_32 (Ink), A);
                  end if;
               end;
            end loop;
         end loop;
      end Visit;
      procedure Each is new CuBit.Fonts.Lay_Out_UTF8 (Visit);
   begin
      if Text'Length = 0 or else Max_Alpha = 0 or else X > Glyph_Pen.Last_Pixel then
         return;
      end if;
      Each (CuBit.Fonts.Sans, Text, Glyph_Pen.Pixel (X), CuBit.Fonts.Normal);
   end Draw_Alpha_Text;

   procedure Draw_Alpha_Badge_Dot
     (C     : CuBit.UI.Canvas;
      IconR : CuBit.UI.Rect;
      Fill  : CuBit.UI.Color;
      Ring  : CuBit.UI.Color;
      Scale : Unsigned_8 := 255)
   is
      R  : constant Integer := Integer'Max (4, Integer (IconR.w) / 8);
      CX : constant Integer := Integer (IconR.x + IconR.w) - R - 1;
      CY : constant Integer := Integer (IconR.y + IconR.h) - R - 1;
      R2_Out : constant Integer := (R + 1) * (R + 1);
      R2_In  : constant Integer := (R - 1) * (R - 1);
   begin
      for DY in -(R + 1) .. (R + 1) loop
         for DX in -(R + 1) .. (R + 1) loop
            declare
               D2 : constant Integer := DX * DX + DY * DY;
            begin
               if D2 <= R2_In then
                  Put_Alpha_Logical_Pixel (C, CX + DX, CY + DY, Unsigned_32 (Fill), Scale);
               elsif D2 <= R2_Out then
                  Put_Alpha_Logical_Pixel (C, CX + DX, CY + DY, Unsigned_32 (Ring), Scale);
               end if;
            end;
         end loop;
      end loop;
   end Draw_Alpha_Badge_Dot;

   --  CuBit.UI drawing primitives write 0x00RRGGBB (zero top byte). Promote any
   --  non-zero pixel inside Box whose alpha byte is still 0 so Alpha_Straight
   --  compositing renders borders and focus rings crisply.
   procedure Promote_Alpha
     (C     : CuBit.UI.Canvas;
      Box   : CuBit.UI.Rect;
      Alpha : Unsigned_8 := 255)
   is
      Cl : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, Box);
      A_Mask : constant Unsigned_32 := Shift_Left (Unsigned_32 (Alpha), 24);
   begin
      if CuBit.UI.Is_Empty (Cl) or else C.addr = System.Null_Address or else C.pitch mod 4 /= 0 then
         return;
      end if;
      declare
         Phys : constant CuBit.UI.Rect :=
           (x => Cl.x * C.densityNumerator / C.densityDenominator,
            y => Cl.y * C.densityNumerator / C.densityDenominator,
            w => Natural'Max (1, Cl.w * C.densityNumerator / C.densityDenominator),
            h => Natural'Max (1, Cl.h * C.densityNumerator / C.densityDenominator));
         Pitch_Px : constant Natural := C.pitch / 4;
      begin
         for Y in Phys.y .. Phys.y + Phys.h - 1 loop
            for X in Phys.x .. Natural'Min (Pitch_Px, Phys.x + Phys.w) - 1 loop
               declare
                  Px : Unsigned_32
                    with Import, Address => C.addr + Storage_Offset (Y * C.pitch + X * 4);
               begin
                  if (Px and 16#00FF_FFFF#) /= 0 and then Shift_Right (Px, 24) = 0 then
                     Px := Px or A_Mask;
                  end if;
               end;
            end loop;
         end loop;
      end;
   end Promote_Alpha;

   procedure Draw_Icon_Label
     (C        : CuBit.UI.Canvas;
      Box      : CuBit.UI.Rect;
      Text     : String;
      Selected : Boolean;
      Ghost    : Boolean;
      Colors   : CuBit.UI.Theme)
   is
      pragma Unreferenced (Colors);
      LH   : constant Natural := Natural'Max (14, M.Line_Height - 3);
      Clip : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (C, Box);
      Ink  : constant CuBit.UI.Color :=
        (if Selected then 16#00FF_FFFF# else 16#00F0_F4F8#);
      Shd  : constant CuBit.UI.Color := 16#0006_090E#;
      A_Fg : constant Unsigned_8 := (if Ghost then 165 else 255);
      A_Sh : constant Unsigned_8 := (if Ghost then 95 else (if Selected then 220 else 185));

      procedure Draw_Centered_Line (Y : Natural; Line : String) is
         Fit : constant String := CuBit.UI.Fit_UI_Text (Line, Box.w);
         W   : constant Natural := CuBit.UI.UI_Text_Width (Fit);
         X   : constant Natural := Box.x + CuBit.UI.Saturating_Sub (Box.w, W) / 2;
      begin
         if Fit'Length = 0 then
            return;
         end if;
         --  Soft 1 px straight-alpha drop shadow behind floating desktop caption.
         Draw_Alpha_Text (Clip, X + 1, Y + 1, Fit, Shd, A_Sh);
         Draw_Alpha_Text (Clip, X, Y, Fit, Ink, A_Fg);
      end Draw_Centered_Line;
   begin
      if CuBit.UI.Is_Empty (Box) or else Text'Length = 0 then
         return;
      end if;

      if CuBit.UI.UI_Text_Width (Text) <= Box.w or else Box.h < LH * 2 then
         Draw_Centered_Line (Box.y, Text);
      else
         --  Split cleanly onto at most 2 centered lines (word boundary if available).
         declare
            Split : Natural := Text'First;
            Spc   : Natural := 0;
         begin
            for I in Text'Range loop
               exit when CuBit.UI.UI_Text_Width (Text (Text'First .. I)) > Box.w
                 and then I > Text'First;
               Split := I;
               if Text (I) = ' ' then
                  Spc := I;
               end if;
            end loop;
            if Spc > Text'First then
               Draw_Centered_Line (Box.y, Text (Text'First .. Spc - 1));
               if Spc < Text'Last then
                  Draw_Centered_Line (Box.y + LH, Text (Spc + 1 .. Text'Last));
               end if;
            else
               Draw_Centered_Line (Box.y, Text (Text'First .. Split));
               if Split < Text'Last then
                  Draw_Centered_Line (Box.y + LH, Text (Split + 1 .. Text'Last));
               end if;
            end if;
         end;
      end if;
   end Draw_Icon_Label;

   procedure Draw_One_Item
     (R        : in out Renderer_State;
      C        : CuBit.UI.Canvas;
      Item     : G.Desktop_Item;
      Cell_R   : CuBit.UI.Rect;
      Icon_R   : CuBit.UI.Rect;
      Label_R  : CuBit.UI.Rect;
      Edge     : CuBit.UI.Icons.Cache_Edge;
      Selected : Boolean;
      Hovered  : Boolean;
      Focused  : Boolean;
      Ghost    : Boolean;
      Colors   : CuBit.UI.Theme)
   is
      pragma Unreferenced (Cell_R);
      Ref      : constant IC.Icon_Ref := Item_Icon_Ref (Item);
      Slot_Idx : Natural := 0;
      Effect   : IE.Style := IE.No_Effect;
      Rim_Fx   : IE.Style := IE.No_Effect;
      Badge    : IB.Badge := IB.No_Badge;
   begin
      --  1. Silhouette Icon_Effects only (no solid cell highlight box):
      --     rich Aura + crisp Outline rim on select, soft Aura on hover/focus,
      --     subtle Shadow at rest.
      if Ghost then
         Effect := (Mode => IE.Aura, Ink => Colors.accent, Opacity => 175);
      elsif Selected then
         Effect := (Mode => IE.Aura, Ink => Colors.accent, Opacity => 255);
         Rim_Fx := (Mode => IE.Outline, Ink => Colors.accent, Opacity => 210);
      elsif Hovered then
         Effect := (Mode => IE.Aura, Ink => Colors.accent, Opacity => 155);
      elsif Focused then
         Effect := (Mode => IE.Aura, Ink => Colors.accent, Opacity => 130);
      else
         Effect := (Mode => IE.Shadow, Ink => 16#0008_0C12#, Opacity => 155);
      end if;

      --  2. Optional badge (removable volume or non-default Trust Zone tint)
      if Item.Kind = G.Item_Mounted_Volume and then Item.Ejectable then
         Badge := (Form => IB.Dot, Position => IB.Bottom_Right, Fill => Colors.good, others => <>);
      elsif Item.Zone_Accent /= 0 then
         Badge := (Form => IB.Dot, Position => IB.Bottom_Right, Fill => Item.Zone_Accent, others => <>);
      end if;

      --  3. Warm CVIF icon + straight-alpha Icon_Effects paint
      declare
         Alpha_Scale : constant Unsigned_8 := (if Ghost then 160 else 255);
         use type IB.Kind, IE.Kind;
      begin
         Acquire_Slot (R, Ref, Edge, Slot_Idx);
         if Slot_Idx /= 0 then
            IE.Draw_Straight_Alpha (C, Icon_R.x, Icon_R.y, R.Slots (Slot_Idx).Mask, Effect, Alpha_Scale);
            if Rim_Fx.Mode /= IE.None then
               IE.Draw_Straight_Alpha (C, Icon_R.x, Icon_R.y, R.Slots (Slot_Idx).Mask, Rim_Fx, Alpha_Scale);
            end if;
            Draw_Alpha_Icon (C, Icon_R.x, Icon_R.y, R.Slots (Slot_Idx).Obj, Alpha_Scale);
            if Badge.Form = IB.Dot then
               Draw_Alpha_Badge_Dot (C, Icon_R, Badge.Fill, Colors.face, Alpha_Scale);
            end if;
         else
            CuBit.UI.Draw_Raised_Box (C, Icon_R, Colors);
            Promote_Alpha (C, Icon_R, Alpha => Alpha_Scale);
         end if;
      end;

      --  4. Centered 1-2 line caption (true straight-alpha anti-aliased text)
      Draw_Icon_Label (C, Label_R, G.Label_Text (Item.Label), Selected, Ghost, Colors);
   end Draw_One_Item;

   procedure Render
     (R       : in out Renderer_State;
      C       : CuBit.UI.Canvas;
      Grid    : G.Grid_State;
      Colors  : CuBit.UI.Theme;
      Focused : Boolean)
   is
      Edge : constant CuBit.UI.Icons.Cache_Edge :=
        CuBit.UI.Icons.Cache_Edge (Grid.Metrics.Icon_Edge);
   begin
      if not Grid.Visible then
         return;
      end if;

      --  1. Paint all desktop items at their snapped grid cells.
      for I in 1 .. Grid.Count loop
         declare
            It : G.Desktop_Item renames Grid.Items (I);
            CB : constant CuBit.UI.Rect := To_Rect (G.Cell_Box (Grid.Metrics, It.Col, It.Row));
            IB_R : constant CuBit.UI.Rect := To_Rect (G.Icon_Box (Grid.Metrics, It.Col, It.Row));
            LB : constant CuBit.UI.Rect := To_Rect (G.Label_Box (Grid.Metrics, It.Col, It.Row));
         begin
            Draw_One_Item
              (R        => R,
               C        => C,
               Item     => It,
               Cell_R   => CB,
               Icon_R   => IB_R,
               Label_R  => LB,
               Edge     => Edge,
               Selected => It.Selected,
               Hovered  => Grid.Hover_Index = I,
               Focused  => Focused and then Grid.Focus_Index = I,
               Ghost    => False,
               Colors   => Colors);
         end;
      end loop;

      --  2. Marquee selection box during wallpaper drag-select.
      if Grid.Drag = G.Drag_Marquee and then Grid.Drag_Moved then
         declare
            MB : constant CuBit.UI.Rect := To_Rect (G.Marquee_Box (Grid));
         begin
            if not CuBit.UI.Is_Empty (MB) then
               Fill_Alpha_Rect (C, MB, Colors.accent, 56);
               CuBit.UI.Stroke_Rect (C, MB, Colors.accent, Colors.selection);
               Promote_Alpha (C, MB, 220);
            end if;
         end;
      end if;

      --  3. Drag ghost preview + magnetic target snap cell indicator.
      if Grid.Drag = G.Drag_Icons and then Grid.Drag_Moved and then Grid.Drag_Lead in 1 .. Grid.Count then
         declare
            DX : constant Integer := Integer (Grid.Drag_Cur_X) - Integer (Grid.Drag_Start_X);
            DY : constant Integer := Integer (Grid.Drag_Cur_Y) - Integer (Grid.Drag_Start_Y);
            Snap_C : G.Grid_Col;
            Snap_R : G.Grid_Row;
         begin
            G.Pixel_To_Cell (Grid.Metrics, Grid.Drag_Cur_X, Grid.Drag_Cur_Y, Snap_C, Snap_R);
            declare
               Snap_Box : constant CuBit.UI.Rect :=
                 To_Rect (G.Cell_Box (Grid.Metrics, Snap_C, Snap_R));
            begin
               Fill_Alpha_Rect (C, Snap_Box, Colors.accent, 32);
               CuBit.UI.Stroke_Rect (C, Snap_Box, Colors.accent, Colors.accent);
               Promote_Alpha (C, Snap_Box, 200);
            end;

            for I in 1 .. Grid.Count loop
               if Grid.Items (I).Selected then
                  declare
                     It : G.Desktop_Item renames Grid.Items (I);
                     CB : constant RG.Box := G.Cell_Box (Grid.Metrics, It.Col, It.Row);
                     IB_B : constant RG.Box := G.Icon_Box (Grid.Metrics, It.Col, It.Row);
                     LB : constant RG.Box := G.Label_Box (Grid.Metrics, It.Col, It.Row);
                     function Shift_Box (B : RG.Box) return CuBit.UI.Rect is
                       ((x => Natural (Integer'Max (0, Integer (B.X) + DX)),
                         y => Natural (Integer'Max (0, Integer (B.Y) + DY)),
                         w => B.W,
                         h => B.H));
                  begin
                     Draw_One_Item
                       (R        => R,
                        C        => C,
                        Item     => It,
                        Cell_R   => Shift_Box (CB),
                        Icon_R   => Shift_Box (IB_B),
                        Label_R  => Shift_Box (LB),
                        Edge     => Edge,
                        Selected => True,
                        Hovered  => False,
                        Focused  => False,
                        Ghost    => True,
                        Colors   => Colors);
                  end;
               end if;
            end loop;
         end;
      end if;
   end Render;

   function Silhouette_Hit
     (R    : in out Renderer_State;
      Grid : G.Grid_State;
      X, Y : Natural) return G.Item_Count
   is
      Edge : constant CuBit.UI.Icons.Cache_Edge :=
        CuBit.UI.Icons.Cache_Edge (Grid.Metrics.Icon_Edge);
   begin
      if not Grid.Visible then
         return 0;
      end if;
      for I in reverse 1 .. Grid.Count loop
         declare
            It   : G.Desktop_Item renames Grid.Items (I);
            LB   : constant CuBit.UI.Rect := To_Rect (G.Label_Box (Grid.Metrics, It.Col, It.Row));
            IB_R : constant CuBit.UI.Rect := To_Rect (G.Icon_Box (Grid.Metrics, It.Col, It.Row));
         begin
            if CuBit.UI.Point_In_Rect (X, Y, LB) then
               return I;
            elsif CuBit.UI.Point_In_Rect (X, Y, IB_R) then
               declare
                  Slot_Idx : Natural := 0;
               begin
                  Acquire_Slot (R, Item_Icon_Ref (It), Edge, Slot_Idx);
                  if Slot_Idx = 0 then
                     return I;
                  elsif IE.Hit (R.Slots (Slot_Idx).Obj, Integer (X) - Integer (IB_R.x),
                                Integer (Y) - Integer (IB_R.y))
                  then
                     return I;
                  end if;
               end;
            end if;
         end;
      end loop;
      return 0;
   end Silhouette_Hit;

   function Cache_Hits (R : Renderer_State) return Natural is (R.Hits);
   function Cache_Misses (R : Renderer_State) return Natural is (R.Misses);
end Desktop_Icon_Renderer;
