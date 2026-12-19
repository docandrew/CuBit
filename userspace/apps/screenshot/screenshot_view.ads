------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for screenshot.app (APP-010.5):
--  Capture toolbar + Markup toolbar + Dark-slate checkerboard Preview & Markup
--  Canvas + Capture Details & Recent Captures Inspector + Status Line.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.State;
with CuBit.UI.Controls;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Menus;
with CuBit.UI.Tables;
with Screenshot_Model;

package Screenshot_View is
   type View_Action is
     (Action_None,
      Action_Capture,
      Action_Copy_Clipboard,
      Action_Save_QOI,
      Action_Publish_Outlet,
      Action_Close);

   type View_State is record
      Model         : Screenshot_Model.Model_State;

      --  Widget state
      Menu_State    : CuBit.UI.Menus.Menu_State;
      Split_Pos     : Natural := 0;
      Split_Sized   : Boolean := False;
      Delay_State   : CuBit.UI.Combo_Boxes.Combo_State;
      Ink_State     : CuBit.UI.Combo_Boxes.Combo_State;
      Hist_Cols     : CuBit.UI.Tables.Column_Layout;
      Hovered_Row   : Natural := 0;

      --  Canvas pointer geometry & interactive drag state
      Canvas_Rect   : CuBit.UI.Rect := (0, 0, 0, 0);
      Img_Draw_Rect : CuBit.UI.Rect := (0, 0, 0, 0);
      Dragging      : Boolean := False;
      Drag_Start_X  : Natural := 0;
      Drag_Start_Y  : Natural := 0;
      Drag_Cur_X    : Natural := 0;
      Drag_Cur_Y    : Natural := 0;

      --  Status banner message (e.g. "Background removed (44% transparent)")
      Status_Text   : String (1 .. 96) := [others => ' '];
      Status_Len    : Natural := 0;
   end record;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := True);

   procedure Set_Status (V : in out View_State; Msg : String);

   procedure Render
     (V      : in out View_State;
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
end Screenshot_View;
