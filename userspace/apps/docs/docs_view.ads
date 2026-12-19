------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View for Document & PDF Viewer (docs.app, APP-010.13).
--  Strictly uses 3D-beveled CuBit.UI widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tree_Tables;
with Docs_Model;

package Docs_View is
   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 64);

   type Host_Action is
     (Action_None,
      Action_Open_File,
      Action_Reading_Changed,
      Action_Close);

   type View_State is record
      Model         : Docs_Model.Reader_State;
      Menu_State    : CuBit.UI.Menus.Menu_State;
      Split_Pos     : Natural := 0;
      Split_Sized   : Boolean := False;
      Zoom_Combo    : CuBit.UI.Combo_Boxes.Combo_State;
      Search_Edit   : Search_Edits.Edit_State;
      Search_Focus  : Boolean := False;
      Outline_Tree  : CuBit.UI.Tree_Tables.View;
      Outline_Area  : CuBit.UI.Rect := (0, 0, 0, 0);
      Bookmark_Area : CuBit.UI.Rect := (0, 0, 0, 0);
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
end Docs_View;
