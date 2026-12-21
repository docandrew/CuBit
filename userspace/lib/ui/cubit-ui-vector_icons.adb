------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Targets;

package body CuBit.UI.Vector_Icons is

   procedure Rasterize
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Ink      : Color := Default_Ink)
   is
      --  Both views are contiguous, row-major Unsigned_32 pixels.
      Grid : CuBit.CVIF.Pixel_Grid (0 .. Edge - 1, 0 .. Edge - 1)
        with Import, Address => Pixels'Address;
   begin
      CuBit.CVIF.Rasterize_Commands_Grid (Commands, Edge, Grid, Ink => Ink);
   end Rasterize;

   procedure Rasterize
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
   is
      Flat : CuBit.CVIF.Flat_Pixels (0 .. Edge * Edge - 1)
        with Import, Address => Pixels'Address;
   begin
      CuBit.CVIF.Rasterize_Flat (Program, Edge, Flat, Use_Tint => Use_Tint, Tint => Tint);
   end Rasterize;

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Commands : Command_Array;
      Enabled  : Boolean := True;
      Ink      : Color := Default_Ink)
   is
      T : constant Icon_Targets.Target := Icon_Targets.Resolve (C, R, Icon_Badges.No_Badge);
      Edge : constant Natural := T.Square.w;
   begin
      if Edge = 0 then
         return;
      end if;
      declare
         Img : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
      begin
         Rasterize (Commands, Edge, Img, Ink);
         Draw_Bitmap (T.Surface, T.Square.x, T.Square.y, Img, enabled => Enabled);
      end;
   end Draw_Icon;

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Program  : Icon_Program;
      Enabled  : Boolean := True;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
   is
      T : constant Icon_Targets.Target := Icon_Targets.Resolve (C, R, Icon_Badges.No_Badge);
      Edge : constant Natural := T.Square.w;
   begin
      if Edge = 0 then
         return;
      end if;
      declare
         Img : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
      begin
         Rasterize (Program, Edge, Img, Use_Tint => Use_Tint, Tint => Tint);
         Draw_Bitmap (T.Surface, T.Square.x, T.Square.y, Img, enabled => Enabled);
      end;
   end Draw_Icon;

   procedure Invalidate (Store : in out Raster_Cache) is
   begin
      Store.Edge := 0;
   end Invalidate;

   procedure Draw_Cached
     (C : Canvas; R : Rect; Store : in out Raster_Cache; Hinted_Edge : Hinted_Size := 0)
   is
      T : constant Icon_Targets.Target := Icon_Targets.Resolve (C, R, Icon_Badges.No_Badge);
      N : constant Natural := (if Hinted_Edge = 0 then T.Square.w else Hinted_Edge);
      procedure Blit (Image : ARGB_Bitmap) is
      begin
         if Hinted_Edge = 0 then
            Draw_Bitmap (T.Surface, T.Square.x, T.Square.y, Image);
         else
            Draw_Bitmap_Native (C, R, Image);
         end if;
      end Blit;
   begin
      if N = 0 or else Is_Empty (T.Square)
        or else (Hinted_Edge = 0 and then Is_Empty (Clamp_Rect (T.Surface, T.Square)))
      then
         return;
      end if;
      if N <= Store.Capacity then
         declare
            Image : ARGB_Bitmap (0 .. N - 1, 0 .. N - 1)
              with Import, Address => Store.Pixels'Address;
         begin
            if Store.Edge /= N then
               Render (N, Image);
               Store.Edge := N;
            end if;
            Blit (Image);
         end;
      else
         declare
            Image : ARGB_Bitmap (0 .. N - 1, 0 .. N - 1);
         begin
            Render (N, Image);
            Blit (Image);
         end;
      end if;
   end Draw_Cached;
end CuBit.UI.Vector_Icons;
