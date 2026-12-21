------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI.Boxes Machined Alloy HIG-compliant View for screenshot.app
--  (APP-010.5): declarative responsive toolbar with cached CuBit Isometric
--  icons, compact markup tool rail, dark-slate checkerboard preview & markup
--  canvas, scrollable Precision Form inspector, contextual help bubbles, and
--  quiet status bar with raised shortcut keycaps.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with Screenshot_Model;

package Screenshot_View is
   type View_Action is
     (Action_None,
      Action_Capture,
      Action_Copy_Clipboard,
      Action_Save_QOI,
      Action_Publish_Outlet,
      Action_Close);

   type Toolbar_Icon_Kind is
     (Icon_Capture,
      Icon_Copy,
      Icon_Save,
      Icon_Undo,
      Icon_Cutout,
      Icon_Timer,
      Icon_Crop,
      Icon_Annot_Arrow,
      Icon_Redact,
      Icon_Trash);
   type Toolbar_Icon_Array is
     array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Hero_Icon_Kind is
     (Icon_Hero_Photo, Icon_Hero_Capture, Icon_Hero_Shield, Icon_Hero_Warning);
   type Hero_Icon_Array is
     array (Hero_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (48);

   type View_State is record
      Model            : Screenshot_Model.Model_State;
      Layout           : CuBit.UI.Boxes.Tree (Capacity => 160, Text_Capacity => 4_096);

      --  Widget & container state
      Menu_State       : CuBit.UI.Menus.Menu_State;
      Split_Pos        : Natural := 0;
      Split_Sized      : Boolean := False;
      Inspector_Scroll : Natural := 0;
      Hist_Cols        : CuBit.UI.Tables.Column_Layout;
      Hovered_Row      : Natural := 0;

      --  Canvas pointer geometry & interactive drag state
      Canvas_Rect      : CuBit.UI.Rect := (0, 0, 0, 0);
      Img_Draw_Rect    : CuBit.UI.Rect := (0, 0, 0, 0);
      Dragging         : Boolean := False;
      Drag_Start_X     : Natural := 0;
      Drag_Start_Y     : Natural := 0;
      Drag_Cur_X       : Natural := 0;
      Drag_Cur_Y       : Natural := 0;
      Pointer_X        : Natural := 0;
      Pointer_Y        : Natural := 0;

      --  Exception / transient states (drive HIG exception badges only)
      Delay_Armed      : Boolean := False;
      Capture_Denied   : Boolean := False;
      Capture_Error    : Boolean := False;

      --  Transient feedback message (quiet at rest)
      Status_Text      : String (1 .. 96) := [others => ' '];
      Status_Len       : Natural := 0;

      --  Cached CuBit Isometric CVIF artwork & contextual help
      Toolbar_Icons    : Toolbar_Icon_Array;
      Hero_Icons       : Hero_Icon_Array;
      Icons_Loaded     : Boolean := False;
      Tips             : aliased CuBit.UI.Tooltips.Tip_Table;
      Tip              : CuBit.UI.Tooltips.Tooltip;
      Help_Dialog      : aliased CuBit.UI.Message_Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True);

   function All_Icons_Loaded (V : View_State) return Boolean;

   procedure Set_Status (V : in out View_State; Msg : String);
   procedure Clear_Status (V : in out View_State);

   procedure Render
     (V      : aliased in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out View_Action);

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      Handled : out Boolean;
      Action  : out View_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out View_Action);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean);

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect);

   procedure Pointer_Move_Tooltip
     (V      : in out View_State;
      Map    : CuBit.UI.Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect);
end Screenshot_View;
