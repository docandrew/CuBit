------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Themed 3D-beveled CuBit.UI view for the standalone System Settings
--  application (settings.app). Built strictly with CuBit.UI.Widgets,
--  CuBit.UI.Status_Lines, and CuBit.UI.Keycaps.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.State;
with Settings_Model;

package Settings_View is
   type Host_Action is
     (Action_None,
      Action_Apply_Page,
      Action_Detect_GeoIP,
      Action_Refresh_Power,
      Action_Refresh_Snapshots,
      Action_Snapshot_Record,
      Action_Snapshot_Star,
      Action_Snapshot_GC,
      Action_Init_Builder_Key,
      Action_Refresh_Interfaces,
      Action_Rescan_Interfaces,
      Action_Set_Default_Provider,
      Action_Refresh_Scenes,
      Action_Toggle_Scene_Topology,
      Action_Forget_Scene,
      Action_Close);

   type Text_Focus_Kind is (Focus_None, Focus_Location_Query, Focus_Zone_Filter);

   type View_State is record
      Model      : Settings_Model.Model_State;
      Text_Focus : Text_Focus_Kind := Focus_None;
   end record;

   procedure Initialize (V : in out View_State);

   procedure Render
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean);
end Settings_View;
