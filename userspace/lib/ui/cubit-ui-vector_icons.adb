------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.UI.Vector_Icons is

   procedure Rasterize
     (Commands : Command_Array;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Ink      : Color := Default_Ink)
   is
      Grid : CuBit.CVIF.Pixel_Grid (0 .. Edge - 1, 0 .. Edge - 1);
   begin
      CuBit.CVIF.Rasterize_Commands_Grid (Commands, Edge, Grid, Ink => Ink);
      for Y in 0 .. Edge - 1 loop
         for X in 0 .. Edge - 1 loop
            Pixels (Y, X) := Grid (Y, X);
         end loop;
      end loop;
   end Rasterize;

   procedure Rasterize
     (Program  : Icon_Program;
      Edge     : Positive;
      Pixels   : out ARGB_Bitmap;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0)
   is
      Grid : CuBit.CVIF.Pixel_Grid (0 .. Edge - 1, 0 .. Edge - 1);
   begin
      CuBit.CVIF.Rasterize_Grid (Program, Edge, Grid, Use_Tint => Use_Tint, Tint => Tint);
      for Y in 0 .. Edge - 1 loop
         for X in 0 .. Edge - 1 loop
            Pixels (Y, X) := Grid (Y, X);
         end loop;
      end loop;
   end Rasterize;

   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Commands : Command_Array;
      Enabled  : Boolean := True;
      Ink      : Color := Default_Ink)
   is
      Edge : constant Natural := Natural'Min (Max_Render_Edge, Natural'Min (R.w, R.h));
   begin
      if Edge = 0 then
         return;
      end if;
      declare
         Img : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
      begin
         Rasterize (Commands, Edge, Img, Ink);
         Draw_Bitmap
           (C,
            R.x + (R.w - Edge) / 2,
            R.y + (R.h - Edge) / 2,
            Img,
            enabled => Enabled);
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
      Edge : constant Natural := Natural'Min (Max_Render_Edge, Natural'Min (R.w, R.h));
   begin
      if Edge = 0 then
         return;
      end if;
      declare
         Img : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1);
      begin
         Rasterize (Program, Edge, Img, Use_Tint => Use_Tint, Tint => Tint);
         Draw_Bitmap
           (C,
            R.x + (R.w - Edge) / 2,
            R.y + (R.h - Edge) / 2,
            Img,
            enabled => Enabled);
      end;
   end Draw_Icon;
end CuBit.UI.Vector_Icons;
