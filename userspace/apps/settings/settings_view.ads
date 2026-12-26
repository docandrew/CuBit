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
with Interfaces;
with CuBit.Display_Layouts;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Color_Wheel;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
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
      Action_Save_Guest_Clipboard,
      Action_Refresh_Interfaces,
      Action_Rescan_Interfaces,
      Action_Set_Default_Provider,
      Action_Refresh_Scenes,
      Action_Toggle_Scene_Topology,
      Action_Forget_Scene,
      Action_Refresh_Modes,
      Action_Apply_Mode,
      Action_Keep_Mode,
      Action_Revert_Mode,
      Action_Preview_Screensaver,
      Action_Blank_Now,
      Action_Retrain_Displays,
      Action_BT_Refresh,
      Action_BT_Toggle_Power,
      Action_BT_Toggle_Scan,
      Action_BT_Pair,
      Action_BT_Connect,
      Action_BT_Disconnect,
      Action_BT_Forget,
      Action_Close);

   type Text_Focus_Kind is (Focus_None, Focus_Location_Query, Focus_Zone_Filter);

   type Stage_Transform is record
      X, Y                 : Integer  := 0;
      Logical_X, Logical_Y : Integer  := 0;
      Divisor              : Positive := 1;
   end record;

   type Action_Icon_Kind is
     (Icon_Refresh,
      Icon_Backup,
      Icon_Prune,
      Icon_Reconnect,
      Icon_Preview_Saver,
      Icon_Blank_Screen,
      Icon_GeoIP,
      Icon_Online,
      Icon_Offline,
      Icon_Metrics,
      Icon_Star_On,
      Icon_Star_Off,
      Icon_BT_On,
      Icon_BT_Connected,
      Icon_BT_Off);

   type Page_Icon_Array is array (Settings_Model.Page_Kind) of aliased CuBit.UI.Icons.Icon_Object (32);
   type Action_Icon_Array is array (Action_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (24);
   type Page_Scroll_Array is array (Settings_Model.Page_Kind) of Natural;

   type View_State is limited record
      Model            : Settings_Model.Model_State;
      Layout_Tree      : CuBit.UI.Boxes.Tree (Capacity => 256, Text_Capacity => 8_192);
      Page_Scroll      : Page_Scroll_Array := [others => 0];
      Text_Focus       : Text_Focus_Kind := Focus_None;
      Dragging_Display : Boolean := False;
      Drag_Original    : CuBit.Display_Layouts.Layout;
      Drag_Transform   : Stage_Transform;
      Drag_Start_X     : Integer := 0;
      Drag_Start_Y     : Integer := 0;
      --  Color wheel state for Solid Color & 2-Color Gradient backdrops
      Editing_Stop     : Positive range 1 .. 2 := 1;
      Wheel_Part       : CuBit.UI.Color_Wheel.Picker_Part := CuBit.UI.Color_Wheel.Part_None;
      Wheel_H          : CuBit.UI.Color_Wheel.Hue_Degree := 206;
      Wheel_S          : CuBit.UI.Color_Wheel.Byte_Level := 162;
      Wheel_V          : CuBit.UI.Color_Wheel.Byte_Level := 88;
      Wheel_Synced_RGB : CuBit.UI.Color := 16#204058#;
      --  Cached full-color CuBit Isometric CVIF artwork (decoded once in Initialize)
      Icons_Loaded     : Boolean := False;
      Settings_Icon    : aliased CuBit.UI.Icons.Icon_Object (24);
      Page_Icons       : Page_Icon_Array;
      Action_Icons     : Action_Icon_Array;
      Empty_Snap_Icon  : aliased CuBit.UI.Icons.Icon_Object (32);
      Empty_If_Icon    : aliased CuBit.UI.Icons.Icon_Object (32);
      Empty_BT_Icon    : aliased CuBit.UI.Icons.Icon_Object (32);
      --  Bluetooth table column layout (draggable dividers via CuBit.UI.Tables)
      BT_Cols          : CuBit.UI.Tables.Column_Layout;
      BT_Hovered_Row   : Natural := 0;
      BT_Visible_Rows  : Positive := 8;
      --  Shared contextual help artwork, tooltips, and modal dialog
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog            : aliased CuBit.UI.Message_Dialogs.Dialog;
      Pending_Forget_Confirm : Boolean := False;
      Confirmed_Action       : Host_Action := Action_None;
      Activate_Help_ID       : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      Last_Pointer_X   : Natural := 0;
      Last_Pointer_Y   : Natural := 0;
   end record;

   procedure Initialize (V : in out View_State);

   function Is_Help_Control (ID : CuBit.UI.Controls.Control_ID) return Boolean;

   function Dialog_Open (V : View_State) return Boolean;

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64;

   procedure Tick_Tooltips
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Handle_Pointer_Move
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Handle_Pointer_Button
     (V       : in out View_State;
      Pressed : Boolean;
      X, Y    : Natural;
      Handled : out Boolean;
      Damage  : out CuBit.UI.Rect);

   procedure Handle_Focus_Change
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      ID     : CuBit.UI.Controls.Control_ID;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Dismiss_Tooltips
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect);

   procedure Request_Help_Activate
     (V  : in out View_State;
      ID : CuBit.UI.Controls.Control_ID);

   procedure Render
     (V      : aliased in out View_State;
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
