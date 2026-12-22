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
with CuBit.UI.Vector_Icons;
with Calendar_Model;

package Calendar_Icons is
   Cell_Edge : constant Positive := 16;
   Card_Edge : constant Positive := 36;

   package VI renames CuBit.UI.Vector_Icons;
   type Cell_Cache_Array is array (Calendar_Model.Weather_Icon_Kind) of
     VI.Raster_Cache (VI.Cache_Size (Cell_Edge));
   type Card_Cache_Array is array (Calendar_Model.Weather_Icon_Kind) of
     VI.Raster_Cache (VI.Cache_Size (Card_Edge));

   type Icon_Cache is record
      Cells : Cell_Cache_Array;
      Cards : Card_Cache_Array;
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
