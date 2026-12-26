------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Non-blocking startup asset loader running on Desktop_Async_Worker (Lane 1).
--  Moves on-disk QOI wallpaper decoding (Desktop_Wallpaper_Assets.Prepare)
--  and 60-icon x 5-edge CVIF rasterization (Desktop_Icon_Assets.Load) off
--  the Frame-1 critical path while synchronizing publication through
--  Desktop_Async_Worker's Queue_Lock acquire/release barrier.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Appearance;

package Desktop_Startup_Assets is
   procedure Start
     (Wallpaper_Prefs : CuBit.Appearance.Preferences;
      Load_Wallpaper  : Boolean);

   function Wallpaper_Ready return Boolean;
   procedure Take_Wallpaper_Done (Done : out Boolean);

   function Icons_Ready return Boolean;
   procedure Take_Icons_Done (Done : out Boolean);

   procedure Stop;
end Desktop_Startup_Assets;
