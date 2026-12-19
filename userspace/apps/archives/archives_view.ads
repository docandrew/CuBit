------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for Archive Manager (archives.app, APP-010.8).
--  Strictly uses 3D-beveled CuBit.UI widgets (Toolbar, Button + Keycaps,
--  Combo_Boxes, Line_Edits, Busy_Bars, Draw_Progress_Bar, Split_Pane,
--  Group_Box, Badge, Tree_Tables.Rows, Key_Value, Checkbox, Status_Lines).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tree_Tables;
with Archives_Model;

package Archives_View is
   type Host_Action is
     (Action_None,
      Action_Progress_Changed,
      Action_Open_Cycle,
      Action_New_Archive,
      Action_Add_File,
      Action_Extract_All,
      Action_Test_Integrity,
      Action_Close);

   package Filter_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   type View_State is record
      Model        : Archives_Model.Studio_Archive;
      Menu_State   : CuBit.UI.Menus.Menu_State;
      Split_Pos    : Natural := 0;
      Split_Sized  : Boolean := False;
      Format_Combo : CuBit.UI.Combo_Boxes.Combo_State;
      Filter_Edit  : Filter_Edits.Edit_State;
      Filter_Focus : Boolean := False;
      Tree_View    : CuBit.UI.Tree_Tables.View;
      Tree_Area    : CuBit.UI.Rect := (0, 0, 0, 0);
      Demo_Cycle   : Natural := 0; -- Cycles demo formats on Open click in hosted/demo mode
      Now_Ms       : Interfaces.Unsigned_64 := 0;
   end record;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True);

   procedure Render
     (V      : in out View_State;
      C      : CuBit.UI.Canvas;
      UI_St  : in out CuBit.UI.State.UI_State;
      Map    : in out CuBit.UI.Controls.Control_Map;
      Full   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Action : out Host_Action);

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out CuBit.UI.Controls.Control_Map;
      Target  : CuBit.UI.Controls.Control_ID;
      PAction : CuBit.UI.Controls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean;
      Action  : out Host_Action);
end Archives_View;
