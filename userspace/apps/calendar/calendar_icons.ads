------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Cached CVIF native vector weather icons (16x16 cell icons + 36x36 sidebar
--  card icons) for calendar.app's live com.cubit-os.weather.forecast integration.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI;
with Calendar_Model;

package Calendar_Icons is
   Cell_Edge : constant Positive := 16;
   Card_Edge : constant Positive := 36;

   subtype Cell_Bitmap is CuBit.UI.ARGB_Bitmap (0 .. Cell_Edge - 1, 0 .. Cell_Edge - 1);
   subtype Card_Bitmap is CuBit.UI.ARGB_Bitmap (0 .. Card_Edge - 1, 0 .. Card_Edge - 1);

   type Ready_Array is array (Calendar_Model.Weather_Icon_Kind) of Boolean;
   type Cell_Cache_Array is array (Calendar_Model.Weather_Icon_Kind) of Cell_Bitmap;
   type Card_Cache_Array is array (Calendar_Model.Weather_Icon_Kind) of Card_Bitmap;

   type Icon_Cache is record
      Cell_Ready : Ready_Array := [others => False];
      Cell_Pix   : Cell_Cache_Array := [others => [others => [others => 0]]];
      Card_Ready : Ready_Array := [others => False];
      Card_Pix   : Card_Cache_Array := [others => [others => [others => 0]]];
   end record;

   procedure Draw_Cell_Icon
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Kind  : Calendar_Model.Weather_Icon_Kind);

   procedure Draw_Card_Icon
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Kind  : Calendar_Model.Weather_Icon_Kind);
end Calendar_Icons;
