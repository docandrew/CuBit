------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure CuBit.UI calm 2-pane direct-edit view for Notes (notes.app,
--  APP-010.2). Uses strictly standard 3D-beveled CuBit.UI widgets with
--  inline clickable To-Do checkboxes, @due(...) badges, and in-place editing.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tables;
with Notes_Model;

package Notes_View is
   package M renames Notes_Model;
   package UI renames CuBit.UI;
   package Controls renames CuBit.UI.Controls;
   package State renames CuBit.UI.State;
   package Tables renames CuBit.UI.Tables;
   package Combo renames CuBit.UI.Combo_Boxes;
   package Menus renames CuBit.UI.Menus;
   package Dialogs renames CuBit.UI.Message_Dialogs;

   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => M.Max_Filter_Len);
   package Block_Edits  is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => M.Max_Line_Len);

   type Focus_Target is (Focus_None, Focus_Search, Focus_Block);

   type Host_Action is
     (Action_None,
      Action_Save_Notes,
      Action_Copy_Note,
      Action_Publish_Todos,
      Action_Close);

   type Block_Rect_Array is array (M.Block_Index) of UI.Rect;

   type View_State is record
      Model           : M.Model_State;
      Focus           : Focus_Target := Focus_Block;
      Search_Edit     : Search_Edits.Edit_State;
      Block_Edit      : Block_Edits.Edit_State;
      Block_Editing   : Boolean := False;

      Split_Pos       : Natural := 300;
      Split_Sized     : Boolean := False;
      Note_Columns    : Tables.Column_Layout;
      Todo_Columns    : Tables.Column_Layout;
      Sidebar_Rows    : UI.Rect := (others => 0);
      Hovered_Row     : Natural := 0;

      --  Cached block hit rectangles from last render.
      Block_Rects     : Block_Rect_Array := [others => (others => 0)];
      Block_Rect_Num  : M.Block_Count := 0;
      Doc_Scroll      : Natural := 0;
      Doc_Content_H   : Natural := 0;
      Doc_View_H      : Natural := 0;
      Doc_Viewport    : UI.Rect := (others => 0);
      Scroll_To_Active : Boolean := False;

      Notebook_Combo  : Combo.Combo_State;
      Template_Combo  : Combo.Combo_State;
      Due_Combo       : Combo.Combo_State;
      Menu_State      : Menus.Menu_State;
      Confirm_Delete  : Dialogs.Dialog;
      Pointer_X       : Natural := 0;
      Pointer_Y       : Natural := 0;

      Notice_Buf      : String (1 .. 128) := [others => ' '];
      Notice_Len      : Natural range 0 .. 128 := 0;
      Last_Bounds     : UI.Rect := (others => 0);
   end record;

   procedure Initialize (V : out View_State; Seed_Examples : Boolean := True);
   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   --  Load active block's text into the inline Block_Edit buffer.
   procedure Sync_Block_Editor (V : in out View_State);

   procedure Render
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Action  : out Host_Action);

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action);

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action);

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean);

end Notes_View;
