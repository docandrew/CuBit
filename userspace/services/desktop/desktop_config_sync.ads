------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Non-blocking background Config sync for desktop.svc running on
--  Desktop_Async_Worker Lane 2 (Job_Config_Sync). Periodically polls
--  desktop.appearance.v2, desktop.input.*, and desktop.display.scale off the
--  compositor main thread so edits saved by standalone settings.app apply
--  live without blocking frame presentation.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Appearance;
with CuBit.Display_Scenes;
with CuBit.Screen_Power;
with Desktop_Display_Scale_Settings;
with Desktop_Settings;

package Desktop_Config_Sync is
   type Snapshot is record
      Has_Appearance    : Boolean := False;
      Appearance        : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
      Has_Input         : Boolean := False;
      Input             : Desktop_Settings.Input_Preferences := (others => <>);
      Has_Scale         : Boolean := False;
      Scale             : Desktop_Display_Scale_Settings.Preference :=
        Desktop_Display_Scale_Settings.Default;
      Has_Screen_Power  : Boolean := False;
      Screen_Power      : CuBit.Screen_Power.Policy := CuBit.Screen_Power.Default_Policy;
      Has_Power_Trigger : Boolean := False;
      Power_Trigger     : CuBit.Screen_Power.Trigger_Request := (others => <>);
      Has_Display_Scene : Boolean := False;
      Display_Scene_Key : CuBit.Display_Scenes.Scene_Key := CuBit.Display_Scenes.Empty_Scene_Key;
      Display_Scene     : CuBit.Display_Scenes.Scene := (others => <>);
   end record;

   procedure Start;
   procedure Stop;
   procedure Set_Active_Scene_Key (Key : CuBit.Display_Scenes.Scene_Key);
   procedure Request_Poll;
   function Has_Ready return Boolean;
   procedure Take (Data : out Snapshot; Ready : out Boolean);
end Desktop_Config_Sync;
