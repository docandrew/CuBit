------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Desktop_Async_Worker;
with Desktop_Icon_Assets;
with Desktop_Wallpaper_Assets;

package body Desktop_Startup_Assets is
   type Asset_Phase is (Phase_Idle, Phase_Wallpaper, Phase_Icons, Phase_Done);

   Phase              : Asset_Phase := Phase_Idle;
   Pending_Appearance : CuBit.Appearance.Preferences;
   Wallpaper_Done_Bit : Boolean := False;
   Icons_Done_Bit     : Boolean := False;

   procedure Refresh_Ready_Locked is
   begin
      Desktop_Async_Worker.Set_Ready_Locked
        (Desktop_Async_Worker.Job_Startup_Assets,
         Wallpaper_Done_Bit or else Icons_Done_Bit);
   end Refresh_Ready_Locked;

   procedure Step_Startup_Assets
     (More_Work   : out Boolean;
      Notify_Main : out Boolean)
   is
      Current_Phase : Asset_Phase;
      Prefs         : CuBit.Appearance.Preferences;
   begin
      More_Work := False;
      Notify_Main := False;

      Desktop_Async_Worker.Lock;
      Current_Phase := Phase;
      Prefs := Pending_Appearance;
      Desktop_Async_Worker.Unlock;

      case Current_Phase is
         when Phase_Wallpaper =>
            Desktop_Wallpaper_Assets.Prepare (Prefs);
            Desktop_Async_Worker.Lock;
            Wallpaper_Done_Bit := True;
            Phase := Phase_Icons;
            Refresh_Ready_Locked;
            Desktop_Async_Worker.Unlock;
            More_Work := True;
            Notify_Main := True;

         when Phase_Icons =>
            Desktop_Icon_Assets.Load;
            Desktop_Async_Worker.Lock;
            Icons_Done_Bit := True;
            Phase := Phase_Done;
            Refresh_Ready_Locked;
            Desktop_Async_Worker.Unlock;
            More_Work := False;
            Notify_Main := True;

         when Phase_Idle | Phase_Done =>
            null;
      end case;
   end Step_Startup_Assets;

   procedure Start
     (Wallpaper_Prefs : CuBit.Appearance.Preferences;
      Load_Wallpaper  : Boolean)
   is
   begin
      Desktop_Async_Worker.Lock;
      Pending_Appearance := Wallpaper_Prefs;
      Wallpaper_Done_Bit := False;
      Icons_Done_Bit := False;
      Phase := (if Load_Wallpaper then Phase_Wallpaper else Phase_Icons);
      Refresh_Ready_Locked;
      Desktop_Async_Worker.Register_Handler_Locked
        (Desktop_Async_Worker.Job_Startup_Assets, Step_Startup_Assets'Access);
      Desktop_Async_Worker.Set_Pending_Locked
        (Desktop_Async_Worker.Job_Startup_Assets, True);
      Desktop_Async_Worker.Unlock;
   end Start;

   function Wallpaper_Ready return Boolean is
      Result : Boolean;
   begin
      Desktop_Async_Worker.Lock;
      Result := Wallpaper_Done_Bit;
      Desktop_Async_Worker.Unlock;
      return Result;
   end Wallpaper_Ready;

   procedure Take_Wallpaper_Done (Done : out Boolean) is
   begin
      Desktop_Async_Worker.Lock;
      Done := Wallpaper_Done_Bit;
      Wallpaper_Done_Bit := False;
      Refresh_Ready_Locked;
      Desktop_Async_Worker.Unlock;
   end Take_Wallpaper_Done;

   function Icons_Ready return Boolean is
      Result : Boolean;
   begin
      Desktop_Async_Worker.Lock;
      Result := Icons_Done_Bit;
      Desktop_Async_Worker.Unlock;
      return Result;
   end Icons_Ready;

   procedure Take_Icons_Done (Done : out Boolean) is
   begin
      Desktop_Async_Worker.Lock;
      Done := Icons_Done_Bit;
      Icons_Done_Bit := False;
      Refresh_Ready_Locked;
      Desktop_Async_Worker.Unlock;
   end Take_Icons_Done;

   procedure Stop is
   begin
      Desktop_Async_Worker.Lock;
      Phase := Phase_Done;
      Wallpaper_Done_Bit := False;
      Icons_Done_Bit := False;
      Desktop_Async_Worker.Set_Pending_Locked
        (Desktop_Async_Worker.Job_Startup_Assets, False);
      Refresh_Ready_Locked;
      Desktop_Async_Worker.Unlock;
   end Stop;
end Desktop_Startup_Assets;
