------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Multi-sheet tabbed workspace, toolkit menubar, modal file dialogs, and
--  cross-sheet node clipboard shell for CCL Console.
--
--  @description
--  Wraps up to Maximum_Sheets independent CCL_Console_View sessions inside
--  first-class CuBit 3D beveled toolkit chrome:
--    - CuBit.UI.Menus menubar (File, Edit, View, Graph) with right-aligned
--      CuBit.UI.Keycaps shortcuts and keyboard mnemonics;
--    - CuBit.UI.Tab_Strips sheet tabs with close boxes, dirty markers, and
--      "+" new-sheet button;
--    - CuBit.UI.File_Dialogs modal Open/Save Sheet dialogs backed by
--      CCL_Workspace;
--    - Shared cross-sheet Node_Clipboard supporting Copy, Copy Downstream
--      Pipeline, Paste (internal edge remapping), and Paste & Wire to Selected
--      (type-checked neighbor rewiring).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CCL.Catalog;
with CCL.Language;
with CCL.Sessions;
with CCL_Console_View;
with CuBit.File_Selection;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.File_Dialogs;
with CuBit.UI.Menus;
with CuBit.UI.Tab_Strips;
with CuBit.UI_Metrics;

package CCL_Console_Shell is
   Maximum_Sheets : constant := 8;
   subtype Sheet_Count is Natural range 0 .. Maximum_Sheets;
   subtype Sheet_Index is Positive range 1 .. Maximum_Sheets;

   Menu_Bar_Height : constant := CuBit.UI_Metrics.Menu_Bar_Height;
   Tab_Bar_Height  : constant := CuBit.UI.Tab_Strips.ROW_HEIGHT;
   Chrome_Height   : constant := Menu_Bar_Height + Tab_Bar_Height;

   type Menu_Command is
     (Cmd_None,
      --  File
      Cmd_New_Sheet,
      Cmd_Open_Sheet,
      Cmd_Save_Sheet,
      Cmd_Save_Sheet_As,
      Cmd_Close_Sheet,
      --  Edit
      Cmd_Undo,
      Cmd_Copy_Nodes,
      Cmd_Copy_Pipeline,
      Cmd_Paste_Nodes,
      Cmd_Paste_And_Wire,
      Cmd_Select_Upstream,
      Cmd_Select_Downstream,
      Cmd_Select_All,
      Cmd_Delete_Selected,
      --  View
      Cmd_Toggle_Graph,
      Cmd_Zoom_In,
      Cmd_Zoom_Out,
      Cmd_Zoom_Reset,
      Cmd_Fit_Graph,
      Cmd_Toggle_Theme,
      Cmd_Toggle_Notation,
      --  Graph
      Cmd_Add_Input,
      Cmd_Tidy_Graph,
      Cmd_Run_Selected);

   type Shell_State is limited private;

   procedure Initialize
     (Shell   : out Shell_State;
      Catalog : CCL.Catalog.Interface_Catalog);

   procedure Replace_Catalog
     (Shell   : in out Shell_State;
      Catalog : CCL.Catalog.Interface_Catalog);

   function Sheet_Total (Shell : Shell_State) return Sheet_Count;
   function Active_Sheet_Index (Shell : Shell_State) return Sheet_Index;
   function Sheet_Label (Shell : Shell_State; Index : Sheet_Index) return String;
   function Sheet_Dirty (Shell : Shell_State; Index : Sheet_Index) return Boolean;
   function Active_View (Shell : Shell_State) return access CCL_Console_View.View_State;

   procedure New_Sheet (Shell : in out Shell_State; Switch_To : Boolean := True);
   procedure Switch_Sheet (Shell : in out Shell_State; Index : Sheet_Index);
   procedure Close_Sheet (Shell : in out Shell_State; Index : Sheet_Index);
   procedure Mark_Active_Dirty (Shell : in out Shell_State);

   function Menu_Open (Shell : Shell_State) return Boolean;
   function Dialog_Open (Shell : Shell_State) return Boolean;
   function Pointer_Style (Shell : Shell_State) return CuBit.UI.Pointer_Cursor_Style;

   --  Programmatic menu / modal / clipboard access (used by tests & shortcuts).
   procedure Open_Menu_By_Index (Shell : in out Shell_State; Menu_Idx : Positive);
   procedure Show_Save_Dialog
     (Shell    : in out Shell_State;
      Files    : CuBit.File_Selection.File_List;
      Location : String);
   procedure Show_Open_Dialog
     (Shell    : in out Shell_State;
      Files    : CuBit.File_Selection.File_List;
      Location : String);
   procedure Close_Dialog (Shell : in out Shell_State);
   function Clipboard_Node_Count (Shell : Shell_State) return Natural;

   --  Smart partial damage across menubar, tab strip, active sheet, and modals.
   function Take_Damage
     (Shell : in out Shell_State; Bounds : CuBit.UI.Rect) return CuBit.UI.Rect;
   procedure Invalidate_All (Shell : in out Shell_State);

   --  Execute a menu command directly (including file dialog triggers).
   generic
      with procedure Execute
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result);
      with function Now_Ms return Interfaces.Unsigned_64;
      with procedure List_Workspace_Files
        (Files : out CuBit.File_Selection.File_List; Location : out String; Loc_Len : out Natural);
      with procedure Save_Workspace_File
        (Name, Text : String; OK : out Boolean; Err : out String; Err_Len : out Natural);
   procedure Run_Command
     (Shell     : in out Shell_State;
      Cmd       : Menu_Command;
      Submitted : out Boolean;
      Redraw    : out Boolean);

   --  Route one UI event through modal File Dialog -> Menubar -> Tab Strip ->
   --  keyboard shortcuts -> active CCL_Console_View.
   generic
      with procedure Execute
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result);
      with function Now_Ms return Interfaces.Unsigned_64;
      with procedure List_Workspace_Files
        (Files : out CuBit.File_Selection.File_List; Location : out String; Loc_Len : out Natural);
      with procedure Load_Workspace_File
        (Name : String; Text : out String; Len : out Natural; OK : out Boolean; Err : out String; Err_Len : out Natural);
      with procedure Save_Workspace_File
        (Name, Text : String; OK : out Boolean; Err : out String; Err_Len : out Natural);
   procedure Handle_Event
     (Shell     : in out Shell_State;
      Event     : CCL_Console_View.View_Event;
      Bounds    : CuBit.UI.Rect;
      Submitted : out Boolean;
      Redraw    : out Boolean);

   procedure Draw
     (Shell  : in out Shell_State;
      Canvas : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect);

   --  Menu bar & tab geometry helpers (for tests & automation).
   function Menu_Bar_Rect (Bounds : CuBit.UI.Rect) return CuBit.UI.Rect;
   function Tab_Bar_Rect (Bounds : CuBit.UI.Rect) return CuBit.UI.Rect;
   function Body_Rect (Bounds : CuBit.UI.Rect) return CuBit.UI.Rect;

private
   type View_Access is access CCL_Console_View.View_State;

   type Sheet_Slot is record
      View      : View_Access := null;
      Title     : String (1 .. 64) := [others => ' '];
      Title_Len : Natural range 0 .. 64 := 0;
      File_Name : String (1 .. 64) := [others => ' '];
      File_Len  : Natural range 0 .. 64 := 0;
      Dirty     : Boolean := False;
   end record;
   type Sheet_Array is array (Sheet_Index) of Sheet_Slot;

   Menu_Control_Base : constant CuBit.UI.Menus.ID_Base := 10;

   type Shell_State is limited record
      Catalog        : CCL.Catalog.Interface_Catalog;
      Sheets         : Sheet_Array;
      Count          : Sheet_Count := 0;
      Active         : Sheet_Index := 1;
      Next_Sheet_Num : Positive := 1;
      --  Shared cross-sheet node/subgraph clipboard!
      Node_Clip      : CCL_Console_View.Node_Clipboard;
      --  CuBit toolkit menubar & file dialog state.
      Menu_State     : CuBit.UI.Menus.Menu_State;
      Menu_Controls  : CuBit.UI.Controls.Control_Map;
      File_Dialog    : CuBit.UI.File_Dialogs.Dialog_State;
      --  Tab strip hover / press state.
      Hot_Tab        : CuBit.UI.Tab_Strips.Tab_Count := 0;
      Hot_Close      : Boolean := False;
      Hot_New_Tab    : Boolean := False;
      --  Shell-level damage tracking.
      Last_Bounds    : CuBit.UI.Rect := (others => 0);
      Last_Popup     : CuBit.UI.Rect := (others => 0);
      Pending_Damage : CuBit.UI.Rect := (others => 0);
      Full_Dirty     : Boolean := True;
   end record;
end CCL_Console_Shell;
