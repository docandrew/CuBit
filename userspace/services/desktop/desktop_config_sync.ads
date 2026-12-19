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
with Desktop_Display_Scale_Settings;
with Desktop_Settings;

package Desktop_Config_Sync is
   type Snapshot is record
      Has_Appearance : Boolean := False;
      Appearance     : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
      Has_Input      : Boolean := False;
      Input          : Desktop_Settings.Input_Preferences := (others => <>);
      Has_Scale      : Boolean := False;
      Scale          : Desktop_Display_Scale_Settings.Preference :=
        Desktop_Display_Scale_Settings.Default;
   end record;

   procedure Start;
   procedure Stop;
   procedure Request_Poll;
   function Has_Ready return Boolean;
   procedure Take (Data : out Snapshot; Ready : out Boolean);
end Desktop_Config_Sync;
