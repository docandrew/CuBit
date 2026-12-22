------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant 2-pane direct-edit view for Notes (notes.app,
--  APP-010.2). Built on CuBit.UI.Boxes + Boxes.Render with cached CuBit
--  Isometric CVIF icons, contextual help, inline clickable To-Do checkboxes,
--  aligned @due(...) readouts, and in-place Markdown block editing.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Combo_Boxes;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Line_Edits;
with CuBit.UI.Menus;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Notes_Model;

package Notes_View is
   package M        renames Notes_Model;
   package UI       renames CuBit.UI;
   package B        renames CuBit.UI.Boxes;
   package Controls renames CuBit.UI.Controls;
   package State    renames CuBit.UI.State;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Menus    renames CuBit.UI.Menus;
   package Dialogs  renames CuBit.UI.Message_Dialogs;
   package Tooltips renames CuBit.UI.Tooltips;

   package Search_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => M.Max_Filter_Len);
   package Block_Edits  is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => M.Max_Line_Len);

   type Focus_Target is (Focus_None, Focus_Search, Focus_Block);

   type Host_Action is
     (Action_None,
      Action_Save_Notes,
      Action_Copy_Note,
      Action_Summarize_Note,
      Action_Publish_Todos,
      Action_Close);

   type Block_Rect_Array is array (M.Block_Index) of UI.Rect;
   Max_Sidebar_Rows : constant := M.Max_Todos;
   type Sidebar_Rect_Array is array (1 .. Max_Sidebar_Rows) of UI.Rect;

   --  Cached CuBit Isometric CVIF icons (decoded once in Initialize).
   type Toolbar_Icon_Kind is (Icon_New, Icon_Todo, Icon_Save, Icon_Delete);
   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (16);

   type Notebook_Icon_Kind is (NB_Icon_Personal, NB_Icon_Work, NB_Icon_Ideas, NB_Icon_Vault);
   type Notebook_Icon_Array is array (Notebook_Icon_Kind) of aliased CuBit.UI.Icons.Icon_Object (24);

   type View_State is limited record
      Model            : M.Model_State;
      Focus            : Focus_Target := Focus_Block;
      Search_Edit      : Search_Edits.Edit_State;
      Block_Edit       : Block_Edits.Edit_State;
      Block_Editing    : Boolean := False;

      --  Declarative Boxes layout tree (audited by CuBit.UI.Test_Audit.Audit_Layout).
      Layout           : B.Tree (Capacity => 256, Text_Capacity => 4_096);

      Split_Pos        : Natural := 300;
      Split_Sized      : Boolean := False;
      Sidebar_Rows     : UI.Rect := (others => 0);
      Sidebar_Rects    : Sidebar_Rect_Array := [others => (others => 0)];
      Sidebar_Rect_Num : Natural range 0 .. Max_Sidebar_Rows := 0;
      Sidebar_Scroll   : Natural := 0;
      Sidebar_Content_H : Natural := 0;
      Sidebar_View_H   : Natural := 0;
      Hovered_Row      : Natural := 0;

      --  Cached block hit rectangles from last render.
      Block_Rects      : Block_Rect_Array := [others => (others => 0)];
      Block_Rect_Num   : M.Block_Count := 0;
      Doc_Scroll       : Natural := 0;
      Doc_Content_H    : Natural := 0;
      Doc_View_H       : Natural := 0;
      Doc_Viewport     : UI.Rect := (others => 0);
      Scroll_To_Active : Boolean := False;

      --  Cached CuBit Isometric CVIF artwork.
      Toolbar_Icons    : Toolbar_Icon_Array;
      Notebook_Icons   : Notebook_Icon_Array;
      Empty_Icon       : aliased CuBit.UI.Icons.Icon_Object (48);
      Icons_Loaded     : Boolean := False;

      --  Combo boxes, menu bar, contextual help, and modals.
      Notebook_Combo   : Combo.Combo_State;
      Template_Combo   : Combo.Combo_State;
      Due_Combo        : Combo.Combo_State;
      Menu_State       : Menus.Menu_State;
      Confirm_Delete   : Dialogs.Dialog;
      Tips             : aliased Tooltips.Tip_Table;
      Tip              : Tooltips.Tooltip;
      Help_Dialog      : aliased Dialogs.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : Controls.Control_ID := Controls.NO_CONTROL;

      Pointer_X        : Natural := 0;
      Pointer_Y        : Natural := 0;

      Notice_Buf       : String (1 .. 128) := [others => ' '];
      Notice_Len       : Natural range 0 .. 128 := 0;
      Last_Bounds      : UI.Rect := (others => 0);
   end record;

   procedure Initialize (V : in out View_State; Seed_Examples : Boolean := True);
   procedure Set_Notice (V : in out View_State; Text : String);
   procedure Clear_Notice (V : in out View_State);

   function Modal_Open (V : View_State) return Boolean is
     (Dialogs.Is_Open (V.Confirm_Delete) or else Dialogs.Is_Open (V.Help_Dialog));

   function All_Icons_Loaded (V : View_State) return Boolean;

   --  Load active block's text into the inline Block_Edit buffer.
   procedure Sync_Block_Editor (V : in out View_State);

   procedure Render
     (V       : aliased in out View_State;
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

   --  Tooltip lifecycle hooks (for native event loop).
   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect);

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64;

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect);

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect);

end Notes_View;
