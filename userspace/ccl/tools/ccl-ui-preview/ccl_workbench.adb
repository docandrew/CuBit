with CuBit.UI.Context_Help;
with CuBit.UI.Message_Dialogs;
with CCL.UI_Help;
with CCL.Evaluation;
with CuBit.UI.Keycaps;
with CCL_Log_IO;
with Interfaces; use Interfaces;
with System;
with CCL.Catalog;
with CCL_Host_Environment;
with CCL.Interfaces.Workbench_UI;
with CCL.UI_Labels;
with CCL.UI_Icons;
with CCL_Icon_View;
with CCL.UI_Buttons;
with CCL.UI_Outputs;
with CCL.Callbacks;
with CCL.Language;
with CCL.Diagnostics;
with CCL.Compiler;
with CCL.Language.Views;
with CCL.Host_Values;
with CCL.Debug_Maps;
with CCL.Ownership;
with CCL.VM;
with CCL_Execution;
with CCL_Desktop_Platform;
with CCL_Window;
with CCL_Workspace;
with CCL.Sessions;
with CCL.Periodic_Programs;
with CCL_REPL_View;
with CCL_REPL_Commands;
with CCL_Result_Copy;
with CCL_Field_Clipboard;
with CuBit.File_Selection;
with CuBit.UI.File_Dialogs;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.Keys;
with CuBit.UI.Editor;
with CuBit.UI.Editor.Cursors;
with CuBit.UI.Editor.Documents;
with CuBit.UI.Editor_History;
with CuBit.UI.Editor.Search;
with CuBit.UI.Editor.Transactions;
with CuBit.UI.Editor.Viewports;
with CuBit.UI.Layout;
with CuBit.UI.Menus;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

--  Shared CCL Workbench. Rendering uses the CuBit UI canvas; the selected
--  platform adapter is the only presentation, input, and host-service edge.
package body CCL_Workbench is
   package Platform renames CCL_Desktop_Platform;
   use type Platform.Window_Event;
   use type System.Address;
   use type CCL.Language.Interpretation_Status;
   use type CCL.Callbacks.Events.Enqueue_Result;
   use type CCL.Periodic_Programs.Lifecycle;
   use type CCL.Periodic_Programs.Load_Result;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Catalog.Grant_Result;
   use type CCL.Catalog.Link_Result;
   use type CCL.Language.Analysis_Status;
   use type CCL.Compiler.Compilation_Status;
   use type CCL.Language.Views.Surface;
   use type CCL.Language.Views.Conversion_Status;
   use type CCL.Debug_Maps.Validation_Error;
   use type CCL.VM.Validation_Error;
   use type CCL.VM.Execution_Status;
   use type CCL.VM.Instruction_Index;
   use type CCL.VM.Program_Length;
   use type CCL.VM.Stack_Depth;
   use type CCL.VM.Value_Kind;
   use type CCL.VM.Op_Code;
   use type CuBit.UI.Editor.Documents.Edit_Result;
   use type CuBit.UI.Editor.Cursors.Toggle_Result;
   use type CuBit.UI.Editor.Cursors.Add_Result;
   use type CuBit.UI.Editor.Search.Search_Status;
   use type CuBit.UI.Scrollbar_Part;
   use type CCL_Workspace.Storage_Result;
   use type CuBit.UI.File_Dialogs.Dialog_Mode;
   use type CuBit.UI.File_Dialogs.Dialog_Action;

   --  Compact native canvas: never downscale the toolkit's UI font.
   --  The hosted adapter scales this canvas upward when space permits.
   --  Sizes below derive from the UI em (CuBit.UI_Metrics).
   package M renames CuBit.UI_Metrics;
   WIDTH  : constant Natural := 960;
   HEIGHT : constant Natural := 540;
   MAXIMUM_WIDTH  : constant Natural := 1_280;
   MAXIMUM_HEIGHT : constant Natural := 720;
   SOURCE_CAPACITY : constant := CCL_Workspace.Maximum_Source_Bytes;
   MAX_SOURCE_STYLE_SPANS : constant Positive := SOURCE_CAPACITY;
   BYTECODE_ROW_HEIGHT : constant Positive := CuBit.UI.Code_Text_Height + 3;
   WORKSPACE_MARGIN : constant Natural := 8;

   CLIENT_TITLE_HEIGHT : constant Natural :=
     (if CCL_Window.Has_System_Chrome /= 0 then 0 else 22);
   --  The menu bar, then the toolbar: icon buttons a control high, TOOL_GAP
   --  apart, groups TOOL_GROUP_GAP apart (a separator between them).
   MENU_BAR_HEIGHT : constant := M.Menu_Bar_Height;
   TOOL_SIZE : constant Natural := M.Control_Height;
   TOOL_GAP : constant Natural := M.Space_XS;
   TOOL_STEP : constant Natural := TOOL_SIZE + TOOL_GAP;
   TOOL_GROUP_GAP : constant Natural := M.Space_M + M.Space_XS;
   TOOL_MARGIN : constant Natural := 3;
   SEPARATOR_WIDTH : constant Natural := M.Space_M;
   TOOLBAR_HEIGHT : constant Natural := TOOL_SIZE + 2 * TOOL_MARGIN + 1;
   TOOL_TOP : constant Natural := CLIENT_TITLE_HEIGHT + MENU_BAR_HEIGHT + TOOL_MARGIN;
   OPEN_X : constant Natural := 5;
   SAVE_X : constant Natural := OPEN_X + TOOL_STEP;
   FILE_SEPARATOR_X : constant Natural := OPEN_X + 2 * TOOL_STEP;
   RUN_X : constant Natural := FILE_SEPARATOR_X + TOOL_GROUP_GAP;
   COMPILE_X : constant Natural := RUN_X + TOOL_STEP;
   VM_RUN_X : constant Natural := RUN_X + 2 * TOOL_STEP;
   PAUSE_X : constant Natural := RUN_X + 3 * TOOL_STEP;
   STOP_X : constant Natural := RUN_X + 4 * TOOL_STEP;
   RUN_SEPARATOR_X : constant Natural := RUN_X + 5 * TOOL_STEP;
   STEP_INTO_X : constant Natural := RUN_SEPARATOR_X + TOOL_GROUP_GAP;
   STEP_OVER_X : constant Natural := STEP_INTO_X + TOOL_STEP;
   WATCH_X : constant Natural := STEP_OVER_X + TOOL_STEP + TOOL_GROUP_GAP;
   WATCH_WIDTH : constant Natural := 5 * M.Base_Em;
   HANDLER_X : constant Natural := WATCH_X + WATCH_WIDTH + M.Space_M;
   HANDLER_WIDTH : constant Natural := 8 * M.Base_Em;
   LIVE_X : constant Natural := HANDLER_X + HANDLER_WIDTH + M.Space_S + M.Space_XS;
   LIVE_RIGHT_MARGIN : constant Natural := M.Space_M;
   STATUS_HEIGHT : constant Natural := M.Control_Height;
   --  The source pane's header row (file name, syntax and REPL toggles).
   HEADER_ROW : constant Natural := M.Compact_Row_Height;
   HEADER_GAP : constant Natural := M.Space_S + 1;
   TOGGLE_WIDTH : constant Natural := 6 * M.Base_Em + M.Space_M;
   FIND_LABEL_WIDTH : constant Natural := 3 * M.Base_Em;
   SCROLLBAR_ROOM : constant Natural := 21;
   --  The disassembly pane: the verifier line under the table, and the
   --  empty table's note below its header.
   VERIFIER_ROW : constant Natural := M.Line_Height + 5;
   NOTE_TOP : constant Natural := M.Header_Height + M.Space_M + M.Space_XS;
   WORKSPACE_TOP : constant Natural := CLIENT_TITLE_HEIGHT + MENU_BAR_HEIGHT + TOOLBAR_HEIGHT + M.Space_S;
   WORKSPACE_BOTTOM : constant Natural := STATUS_HEIGHT + M.Space_L;
   MINIMUM_INSPECTOR_WIDTH : constant Natural := 11 * M.Base_Em;
   MINIMUM_SOURCE_WIDTH : constant Natural := 20 * M.Base_Em;
   MINIMUM_DISASSEMBLY_WIDTH : constant Natural := 13 * M.Base_Em;
   SPLITTER_WIDTH : constant Natural := 8;
   MINIMUM_TABLE_COLUMN_WIDTH : constant Natural := 30;
   MINIMUM_INSTRUCTION_COLUMN_WIDTH : constant Natural := 80;
   MINIMUM_OWNERSHIP_COLUMN_WIDTH : constant Natural := 60;
   Bytecode_Columns : CuBit.UI.Table_Column_Layout :=
     (First_Width => 3 * M.Base_Em, Second_Width => 3 * M.Base_Em + M.Space_M, Cell_Padding => 5);
   Locals_Columns : CuBit.UI.Table_Column_Layout :=
     (First_Width => 4 * M.Base_Em, Second_Width => 3 * M.Base_Em, Cell_Padding => 2);

   --  Runtime-local bindings, deliberately outside the language/compiler.
   --  Native clock uses its endpoint. UI bindings control host-owned widgets.
   UI_BINDINGS : constant array (CCL.UI_Labels.Operation) of Unsigned_32 :=
     [CCL.UI_Labels.Set_Value => 16#0002_0001#,
      CCL.UI_Labels.Set_Visible => 16#0002_0002#,
      CCL.UI_Labels.Set_Text => 16#0002_0003#];
   BUTTON_BINDINGS : constant array (CCL.UI_Buttons.Operation) of Unsigned_32 :=
     [CCL.UI_Buttons.On_Click => 16#0002_0004#,
      CCL.UI_Buttons.Set_Text => 16#0002_0005#,
      CCL.UI_Buttons.Close_Button => 16#0002_0006#];
   Live_Button : CCL.UI_Buttons.Model;
   OUTPUT_BINDINGS : constant array (CCL.UI_Outputs.Operation) of Unsigned_32 :=
     [CCL.UI_Outputs.Append_Line => 16#0002_0007#,
      CCL.UI_Outputs.Clear_Output => 16#0002_0008#];
   Output_Area, Icon_Bounds, Output_Bounds : CuBit.UI.Rect := (others => 0);
   Output_UI : CuBit.UI.State.UI_State;
   Output_Controls : CuBit.UI.Controls.Control_Map;
   OUTPUT_CLEAR : constant CuBit.UI.Controls.Control_ID := 1;
   OUTPUT_VERTICAL : constant CuBit.UI.Controls.Control_ID := 2;
   OUTPUT_HORIZONTAL : constant CuBit.UI.Controls.Control_ID := 3;
   Output_Line, Output_Column, Output_Max_Line : Natural := 1;
   Output_Pointer_Down, Output_Focused : Boolean := False;
   Canvas : CuBit.UI.Canvas :=
     (addr => System.Null_Address, width => WIDTH, height => HEIGHT,
      pitch => 0, clipEnabled => False, clip => (others => 0), others => <>);
   function Colors return CuBit.UI.Theme is (CuBit.UI.Current_Theme);
   Visible_Interfaces : CCL.Catalog.Interface_Catalog;
   Granted_Interfaces : CCL.Catalog.Granted_Bindings;

   Result_Text : String (1 .. 96) := [others => ' '];
   Result_Last : Natural := 5;
   Last_Outcome : CCL.Language.Interpretation_Result;
   Live_Program : CCL.Periodic_Programs.Program;
   REPL : CCL_REPL_View.View_State;
   REPL_Visible : Boolean := False;
   REPL_Bounds : CuBit.UI.Rect;
   REPL_Toggle : CuBit.UI.Rect;
   REPL_Toggle_Pressed : Boolean := False;
   Has_Run : Boolean := False;
   Compiled_Artifact : CCL.Compiler.Compilation_Result;
   Verified_Artifact : CCL.VM.Validated_Program;
   Has_Compiled : Boolean := False;
   Has_Verified : Boolean := False;
   Last_VM_Outcome : CCL.VM.Execution_Result;
   VM_Has_Run : Boolean := False;
   VM_Has_State : Boolean := False;
   VM_Continuous : Boolean := False;
   VM_Snapshot : CCL.VM.Machine_Snapshot;
   VM_Inspection : CCL.VM.Inspection_Snapshot;
   Has_VM_Inspection : Boolean := False;
   Debug_Map_Valid : Boolean := False;
   Active_Debug_Entry : CCL.Debug_Maps.Debug_Entry;
   Has_Active_Debug_Entry : Boolean := False;
   --  One per instruction of the workbench's (default-room) program.
   type Breakpoint_Array is
     array (CCL.VM.Instruction_Index range 0 .. CCL.VM.DEFAULT_LAST_INSTRUCTION) of Boolean;
   Breakpoints : Breakpoint_Array := [others => False];
   Breakpoint_Paused : Boolean := False;
   Ignore_Current_Breakpoint : Boolean := False;
   VM_Step_Over_Active : Boolean := False;
   Step_Over_End : CCL.VM.Program_Length := 0;
   Diagnostic_Line : Natural := 0;
   Diagnostic_Column : Natural := 0;
   Source : CuBit.UI.Editor.Documents.Document (SOURCE_CAPACITY);
   Source_Syntax : CCL.Language.Views.Surface := CCL.Language.Views.Lisp;
   Source_Nodes : CCL.Language.Views.Node_Spans := [others => (others => 0)];
   Syntax_Toggle : CuBit.UI.Rect := (others => 0);
   Syntax_Toggle_Pressed : Boolean := False;
   Debug_Source_First, Debug_Source_End : Natural := 0;
   Saved_Source : CCL_Workspace.Source_Buffer := [others => ' '];
   Saved_Length : CCL_Workspace.Source_Length := 0;
   File_Dialog : CuBit.UI.File_Dialogs.Dialog_State;
   Open_After_Save : Boolean := False;
   Dialog_Background_Dirty : Boolean := False;
   Current_Filename : CuBit.File_Selection.File_Name;
   Find_Query : CuBit.UI.Editor.Edit_State;
   Find_Active : Boolean := False;
   Source_Styles : CuBit.UI.Text_Style_Spans
     (1 .. MAX_SOURCE_STYLE_SPANS) :=
       [others => (firstPosition => 1, lastPosition => 1,
                   foreground => 0,
                   decoration => CuBit.UI.No_Text_Decoration,
                   decorationColor => 0)];
   Source_Style_Count : Natural range 0 .. MAX_SOURCE_STYLE_SPANS := 0;
   Source_Cursors : CuBit.UI.Editor.Cursors.Cursor_Set;
   package Source_Histories is new CuBit.UI.Editor_History
     (Capacity => SOURCE_CAPACITY, Depth => 32);
   Source_History : Source_Histories.History;
   Source_View : CuBit.UI.Editor.Viewports.Viewport;
   Source_Bounds : CuBit.UI.Rect := (others => 0);
   Source_Scrollbar : CuBit.UI.Rect := (others => 0);
   Source_Horizontal_Scrollbar : CuBit.UI.Rect := (others => 0);
   Workbench_UI : CuBit.UI.State.UI_State;
   Workbench_Controls : CuBit.UI.Controls.Control_Map;
   CONTROL_SOURCE_VERTICAL_SCROLLBAR : constant
     CuBit.UI.Controls.Control_ID := 1;
   CONTROL_SOURCE_HORIZONTAL_SCROLLBAR : constant
     CuBit.UI.Controls.Control_ID := 2;
   Bytecode_Content : CuBit.UI.Rect := (others => 0);
   Bytecode_Table : CuBit.UI.Table_Regions :=
     (Header => (others => 0), Rows => (others => 0));
   Locals_Table : CuBit.UI.Rect := (others => 0);
   Locals_Table_Regions : CuBit.UI.Table_Regions :=
     (Header => (others => 0), Rows => (others => 0));
   Inspector_Splitter : CuBit.UI.Rect := (others => 0);
   Disassembly_Splitter : CuBit.UI.Rect := (others => 0);
   First_Column_Divider : CuBit.UI.Rect := (others => 0);
   Second_Column_Divider : CuBit.UI.Rect := (others => 0);
   First_Local_Column_Divider : CuBit.UI.Rect := (others => 0);
   Second_Local_Column_Divider : CuBit.UI.Rect := (others => 0);
   Inspector_Width : Natural := 15 * M.Base_Em;
   Disassembly_Width : Natural := 16 * M.Base_Em;
   type Resize_Target is
     (No_Resize, Inspector_Pane, Disassembly_Pane,
      First_Table_Column, Second_Table_Column,
      First_Local_Table_Column, Second_Local_Table_Column);
   Active_Resize : Resize_Target := No_Resize;
   Open_Button_Bounds : constant CuBit.UI.Rect :=
     (x => OPEN_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Save_Button_Bounds : constant CuBit.UI.Rect :=
     (x => SAVE_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Compile_Button_Bounds : constant CuBit.UI.Rect :=
     (x => COMPILE_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   VM_Run_Button_Bounds : constant CuBit.UI.Rect :=
     (x => VM_RUN_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Pause_Button_Bounds : constant CuBit.UI.Rect :=
     (x => PAUSE_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Stop_Button_Bounds : constant CuBit.UI.Rect :=
     (x => STOP_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Step_Into_Button_Bounds : constant CuBit.UI.Rect :=
     (x => STEP_INTO_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Step_Over_Button_Bounds : constant CuBit.UI.Rect :=
     (x => STEP_OVER_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
   Run_Button_Bounds : CuBit.UI.Rect := (others => 0);
   Run_Button_Pressed : Boolean := False;
   Open_Button_Pressed : Boolean := False;
   Save_Button_Pressed : Boolean := False;
   Compile_Button_Pressed : Boolean := False;
   VM_Run_Button_Pressed : Boolean := False;
   Pause_Button_Pressed : Boolean := False;
   Stop_Button_Pressed : Boolean := False;
   Step_Into_Button_Pressed : Boolean := False;
   Step_Over_Button_Pressed : Boolean := False;
   Watch_Button_Bounds : constant CuBit.UI.Rect :=
     (x => WATCH_X, y => TOOL_TOP, w => WATCH_WIDTH, h => TOOL_SIZE);
   Watch_Button_Pressed : Boolean := False;
   Handler_Button_Bounds : constant CuBit.UI.Rect :=
     (x => HANDLER_X, y => TOOL_TOP, w => HANDLER_WIDTH, h => TOOL_SIZE);
   Handler_Button_Pressed : Boolean := False;

   --  Tooltips on the icon-only toolbar buttons (CuBit.UI.Tooltips): set
   --  as regions each paint; the toolbar has no control map of its own.
   package Tooltips renames CuBit.UI.Tooltips;
   Tips : Tooltips.Tip_Table;
   Tip : Tooltips.Tooltip;
   package Help renames CCL.UI_Help;
   package Messages renames CuBit.UI.Message_Dialogs;
   Live_Help : Help.Model;
   Help_Art : CuBit.UI.Context_Help.Cache;
   Help_Dialog : Messages.Dialog;
   Help_ID : constant CuBit.UI.Controls.Control_ID := 3;
   Activate_Help : Boolean := False;
   use type CuBit.UI.State.Widget_ID;

   function Help_Focused return Boolean is
     (Workbench_UI.keyboardItem = CuBit.UI.State.Widget_ID (Help_ID));

   function Help_Bounds return CuBit.UI.Rect is
     (if Help.Visible (Live_Help) then
        (Canvas.width - LIVE_RIGHT_MARGIN - TOOL_SIZE, TOOL_TOP, TOOL_SIZE, TOOL_SIZE)
      else (others => 0));

   --  The menu bar (CuBit.UI.Menus, as in CuBit Text): every Workbench
   --  action, with the shortcut that also runs it. A chosen command runs
   --  as the event its shortcut sends (Menu_Event), or as its toolbar
   --  button does.
   package Menus renames CuBit.UI.Menus;
   package Keys renames CuBit.Keys;
   package K renames CuBit.Keys;
   use type Keys.Modifier, Keys.Key, Keys.Chord;
   type Menu_Name is (File_Menu, Edit_Menu, View_Menu, Run_Menu, Help_Menu);
   type Menu_Command is
     (No_Menu_Command,
      Open_File, Save_File, Close_Window,
      Undo_Edit, Redo_Edit, Select_All_Text, Add_Next_Match, Find_Text, Find_Next_Match, Matching_Paren,
      Show_REPL, Basic_Syntax, Format_Source,
      Run_Source_Command, Watch_Live, Compile_Program, Compile_And_Run, Run_Bytecode, Pause_Program,
      Stop_Program, Step_Into, Step_Over,
      Show_Shortcuts, About_Workbench);
   subtype Real_Menu_Command is Menu_Command range Menu_Command'Succ (No_Menu_Command) .. Menu_Command'Last;
   type Menu_Entry is record
      Parent    : Menu_Name;
      Caption   : Menus.Text;
      Hint      : Keys.Chord;
      Mnemonic  : Character;
      Separated : Boolean;          --  a rule above it
   end record;

   function T (Item : String) return Menus.Text is (new String'(Item));
   MENU_TITLES : constant array (Menu_Name) of Menus.Text :=
     [File_Menu => T ("File"), Edit_Menu => T ("Edit"), View_Menu => T ("View"),
      Run_Menu => T ("Run"), Help_Menu => T ("Help")];
   MENU_MNEMONICS : constant array (Menu_Name) of Character :=
     [File_Menu => 'f', Edit_Menu => 'e', View_Menu => 'v', Run_Menu => 'r', Help_Menu => 'h'];
   NO_SHORTCUT : constant Keys.Chord := Keys.No_Chord;
   MENU_ENTRIES : constant array (Real_Menu_Command) of Menu_Entry :=
     [Open_File          => (File_Menu, T ("Open..."), (K.Ctrl + K.O), 'o', False),
      Save_File          => (File_Menu, T ("Save As..."), (K.Ctrl + K.S), 'a', False),
      Close_Window       => (File_Menu, T ("Close Window"), NO_SHORTCUT, 'c', True),
      Undo_Edit          => (Edit_Menu, T ("Undo"), (K.Ctrl + K.Z), 'u', False),
      Redo_Edit          => (Edit_Menu, T ("Redo"), (K.Ctrl + K.Y), 'r', False),
      Select_All_Text    => (Edit_Menu, T ("Select All"), (K.Ctrl + K.A), 'a', True),
      Add_Next_Match     => (Edit_Menu, T ("Add Next Occurrence"), (K.Ctrl + K.D), 'o', False),
      Find_Text          => (Edit_Menu, T ("Find..."), (K.Ctrl + K.F), 'f', True),
      Find_Next_Match    => (Edit_Menu, T ("Find Next"), (+K.F3), 'n', False),
      Matching_Paren     => (Edit_Menu, T ("Go to Matching Parenthesis"), (K.Ctrl + K.Right_Bracket), 'm', False),
      Show_REPL          => (View_Menu, T ("REPL"), (+K.F6), 'r', False),
      Basic_Syntax       => (View_Menu, T ("BASIC Syntax"), (+K.F8), 'b', True),
      Format_Source      => (View_Menu, T ("Format Source"), (K.Shift + K.F8), 'f', False),
      Run_Source_Command => (Run_Menu, T ("Run Source"), (+K.F5), 'r', False),
      Watch_Live         => (Run_Menu, T ("Watch Every Second"), (+K.F7), 'w', False),
      Compile_Program    => (Run_Menu, T ("Compile and Verify"), NO_SHORTCUT, 'c', True),
      Compile_And_Run    => (Run_Menu, T ("Compile and Run Bytecode"), (K.Ctrl + K.F5), 'b', False),
      Run_Bytecode       => (Run_Menu, T ("Run Verified Bytecode"), NO_SHORTCUT, 'v', False),
      Pause_Program      => (Run_Menu, T ("Pause"), NO_SHORTCUT, 'p', True),
      Stop_Program       => (Run_Menu, T ("Stop"), NO_SHORTCUT, 's', False),
      Step_Into          => (Run_Menu, T ("Step Into"), NO_SHORTCUT, 'i', True),
      Step_Over          => (Run_Menu, T ("Step Over"), NO_SHORTCUT, 'o', False),
      Show_Shortcuts     => (Help_Menu, T ("Keyboard Shortcuts"), NO_SHORTCUT, 'k', False),
      About_Workbench    => (Help_Menu, T ("About CCL Workbench"), NO_SHORTCUT, 'a', True)];
   MENU_BASE : constant Menus.ID_Base := 1;
   MENU_ROW_HEIGHT : constant := M.Row_Height;
   MENU_MINIMUM_WIDTH : constant := 14 * M.Base_Em;
   Menu : Menus.Menu_State;
   Menu_Controls : CuBit.UI.Controls.Control_Map;
   --  A press that closed the open menu: its release is the menu's too.
   Menu_Block_Release : Boolean := False;
   function Menu_Bar return CuBit.UI.Rect is
     (x => 0, y => CLIENT_TITLE_HEIGHT, w => Canvas.width, h => MENU_BAR_HEIGHT);

   procedure Set_Tooltips is
   begin
      Tooltips.Clear (Tips);
      Tooltips.Set_Region (Tips, Open_Button_Bounds, "Open a CCL file", (K.Ctrl + K.O));
      Tooltips.Set_Region (Tips, Save_Button_Bounds, "Save as a new file", (K.Ctrl + K.S));
      Tooltips.Set_Region (Tips, Compile_Button_Bounds, "Compile and verify");
      Tooltips.Set_Region (Tips, Run_Button_Bounds, "Run source", (+K.F5));
      Tooltips.Set_Region (Tips, VM_Run_Button_Bounds, "Run verified bytecode");
      Tooltips.Set_Region (Tips, Pause_Button_Bounds, "Pause");
      Tooltips.Set_Region (Tips, Stop_Button_Bounds, "Stop");
      Tooltips.Set_Region (Tips, Step_Into_Button_Bounds, "Step into");
      Tooltips.Set_Region (Tips, Step_Over_Button_Bounds, "Step over");
   end Set_Tooltips;

   function Watching return Boolean is
     (CCL.Periodic_Programs.State (Live_Program) in
        CCL.Periodic_Programs.Waiting | CCL.Periodic_Programs.Executing |
        CCL.Periodic_Programs.Stopping);

   function Live_Label_Bounds return CuBit.UI.Rect is
     (x => (if CCL.UI_Buttons.Visible (Live_Button) then LIVE_X else HANDLER_X), y => TOOL_TOP,
      w => Canvas.width - (if CCL.UI_Buttons.Visible (Live_Button) then LIVE_X else HANDLER_X)
        - LIVE_RIGHT_MARGIN - Help_Bounds.w,
      h => TOOL_SIZE);
   Pointer_X, Pointer_Y : Natural := 0;
   Pointer_Known : Boolean := False;

   --  Pointer motion only changes Workbench pixels when it crosses one of
   --  these semantic regions.  Keeping this state independent of raw pointer
   --  coordinates prevents an editor-sized repaint for every mouse report.
   type Hover_Target is
     (Hover_None, Hover_Open, Hover_Save, Hover_Compile, Hover_Run, Hover_Watch, Hover_Handler,
      Hover_VM_Run, Hover_Pause, Hover_Stop, Hover_Step_Into,
      Hover_Step_Over, Hover_Inspector_Splitter,
      Hover_Disassembly_Splitter, Hover_First_Column,
      Hover_Second_Column, Hover_First_Local_Column,
      Hover_Second_Local_Column, Hover_Bytecode, Hover_Source, Hover_Syntax);

   function Current_Hover_Target return Hover_Target is
   begin
      if not Pointer_Known then
         return Hover_None;
      elsif not REPL_Visible and then CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Syntax_Toggle)
      then
         return Hover_Syntax;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Open_Button_Bounds)
      then
         return Hover_Open;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Save_Button_Bounds)
      then
         return Hover_Save;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Watch_Button_Bounds)
      then
         return Hover_Watch;
      elsif CCL.UI_Buttons.Visible (Live_Button) and then
        CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Handler_Button_Bounds)
      then return Hover_Handler;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Compile_Button_Bounds)
      then
         return Hover_Compile;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Run_Button_Bounds)
      then
         return Hover_Run;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, VM_Run_Button_Bounds)
      then
         return Hover_VM_Run;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Pause_Button_Bounds)
      then
         return Hover_Pause;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Stop_Button_Bounds)
      then
         return Hover_Stop;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Step_Into_Button_Bounds)
      then
         return Hover_Step_Into;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Step_Over_Button_Bounds)
      then
         return Hover_Step_Over;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Inspector_Splitter)
      then
         return Hover_Inspector_Splitter;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Disassembly_Splitter)
      then
         return Hover_Disassembly_Splitter;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, First_Column_Divider)
      then
         return Hover_First_Column;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Second_Column_Divider)
      then
         return Hover_Second_Column;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, First_Local_Column_Divider)
      then
         return Hover_First_Local_Column;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Second_Local_Column_Divider)
      then
         return Hover_Second_Local_Column;
      elsif Has_Compiled and then CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Bytecode_Content)
      then
         return Hover_Bytecode;
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Source_Bounds)
      then
         return Hover_Source;
      else
         return Hover_None;
      end if;
   end Current_Hover_Target;

   function Toolbar_Hint return String is
   begin
      if not Pointer_Known then
         return "CCL Workbench";
      elsif not REPL_Visible and then CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Syntax_Toggle)
      then
         return "F8: switch Lisp / BASIC; Shift+F8: format current view; execution unchanged";
      elsif CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Watch_Button_Bounds) then
         return (if Watching then "Stop live label (F7); retain its last value"
                 else "Watch source every second (F7); edits do not change the snapshot. Save source with Ctrl+S.");
      elsif CCL.UI_Buttons.Visible (Live_Button) and then
        CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Handler_Button_Bounds)
      then return "Run the retained CCL handler; Stop closes this button. Editor edits do not replace its code.";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Open_Button_Bounds)
      then
         return (if CCL_Workspace.Supported then
                   "Open a CCL file in the authorized workspace (Ctrl+O)"
                 else "Open: native CuBit workspace only; Linux preview has no storage adapter");
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Save_Button_Bounds)
      then
         return (if CCL_Workspace.Supported then
                   "Save CCL source as a new file (Ctrl+S); never overwrite"
                 else "Save: native CuBit workspace only; Linux preview has no storage adapter");
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Compile_Button_Bounds)
      then
         return "Compile source to CCLB and verify the artifact";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Run_Button_Bounds)
      then
         return "Run source (F5 or Ctrl+Enter)";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, VM_Run_Button_Bounds)
      then
         return
           (if Has_Verified then "Run the verified CCLB artifact"
            else "Run verified CCLB - compile an artifact first");
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Pause_Button_Bounds)
      then
         return "Pause - available during resumable bytecode execution";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Stop_Button_Bounds)
      then
         return "Stop bytecode and close the registered CCL button";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Step_Into_Button_Bounds)
      then
         return "Step Into - execute one bytecode instruction";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Step_Over_Button_Bounds)
      then
         return "Step Over - run until the active source expression exits";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Inspector_Splitter)
      then
         return "Drag to resize the execution inspector";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Disassembly_Splitter)
      then
         return "Drag to resize the disassembly pane";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, First_Column_Divider) or else
        CuBit.UI.Point_In_Rect
          (Pointer_X, Pointer_Y, Second_Column_Divider)
      then
         return "Drag to resize the disassembly columns";
      elsif CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, First_Local_Column_Divider) or else
        CuBit.UI.Point_In_Rect
          (Pointer_X, Pointer_Y, Second_Local_Column_Divider)
      then
         return "Drag to resize the locals columns";
      elsif Has_Compiled and then CuBit.UI.Point_In_Rect
        (Pointer_X, Pointer_Y, Bytecode_Content)
      then
         return "Click a bytecode row to toggle a mapped breakpoint";
      else
         return "CCL Workbench";
      end if;
   end Toolbar_Hint;


   --  The window platform's monotonic clock, for clock.monotonic-ms.
   function Live_Clock (Available : out Boolean) return Unsigned_64 is
      Answered : aliased Integer_32 := 0;
      Milliseconds : constant Unsigned_64 := CCL_Window.Clock_Monotonic (Answered'Access);
   begin
      Available := Answered /= 0;
      return Milliseconds;
   end Live_Clock;
   --  Every system interface; the Workbench adds only its ui.* ones.
   package Host is new CCL_Host_Environment (Live_Clock);

   type Live_Context is record
      Label : CCL.UI_Labels.Model;
      Output : CCL.UI_Outputs.Model;
   end record;
   Live_Host : Live_Context;
   Live_Icon : CCL_Icon_View.Model;
   function Live_Now (Context : Live_Context) return Unsigned_64 is
      pragma Unreferenced (Context);
   begin
      return CCL_Window.Ticks;
   end Live_Now;

   procedure Invoke_Live
     (Context : in out Live_Context; Binding : Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
   is
   begin
      Reply.Value := CCL.Host_Values.Integer_Constant (0);
      Reply.Success := False;
      if Host.Handles (Binding) then
         Host.Invoke (Binding, Argument, Reply);
         return;
      end if;
      if Binding = Help.Binding then
         declare
            Accepted : Boolean;
         begin
            Help.Apply (Live_Help, Argument, Accepted);
            Reply.Value := CCL.Host_Values.Boolean_Constant (Accepted);
            Reply.Success := True;
            return;
         end;
      end if;
      for Op in CCL.UI_Icons.Operation loop
         if Binding = CCL.UI_Icons.Binding (Op) then
            declare
               Accepted : Boolean;
            begin
               CCL_Icon_View.Apply (Live_Icon, Op, Argument, Accepted);
               Reply.Value := CCL.Host_Values.Boolean_Constant (Accepted);
               Reply.Success := True;
            end;
            return;
         end if;
      end loop;
      for Op in CCL.UI_Outputs.Operation loop
         if Binding = OUTPUT_BINDINGS (Op) then
            declare
               Accepted : Boolean;
            begin
               CCL.UI_Outputs.Apply (Context.Output, Op, Argument, Accepted);
               Reply.Value := CCL.Host_Values.Boolean_Constant (Accepted);
               Reply.Success := True;
            end;
            return;
         end if;
      end loop;
      for Op in CCL.UI_Buttons.Operation loop
         if Binding = BUTTON_BINDINGS (Op) then
            declare Accepted : Boolean; begin
               CCL.UI_Buttons.Apply (Live_Button, Op, Argument, Visible_Interfaces, Granted_Interfaces, Accepted);
               Reply.Value := CCL.Host_Values.Boolean_Constant (Accepted);
               Reply.Success := True;
            end;
            return;
         end if;
      end loop;
      for Op in CCL.UI_Labels.Operation loop
         if Binding = UI_BINDINGS (Op) then
            CCL.UI_Labels.Apply_Value (Context.Label, Op, Argument, Reply.Success);
            Reply.Value := CCL.Host_Values.Boolean_Constant (Reply.Success);
            return;
         end if;
      end loop;
   end Invoke_Live;

   procedure Render_Output is
      Cleared : Boolean;
   begin
      if CCL.UI_Outputs.Changed (Live_Host.Output) then
         Output_Line := Natural'Last;
         if CCL.UI_Outputs.Length (Live_Host.Output) = 0 then
            Output_Column := 1;
         end if;
      end if;
      --  Clear updates the model, then redraw once with consumed input edges.
      for Pass in 1 .. 2 loop
         CuBit.UI.State.Begin_Frame (Output_UI);
         CuBit.UI.Controls.Clear (Output_Controls);
         CuBit.UI.Fill_Rect (Canvas, Output_Bounds, Colors.face);
         CuBit.UI.Widgets.Output_Box
           (Canvas, Output_UI, Output_Controls,
            OUTPUT_CLEAR, OUTPUT_VERTICAL, OUTPUT_HORIZONTAL,
            Output_Bounds, Colors, CCL.UI_Outputs.Content (Live_Host.Output),
            Output_Line, Output_Column, Output_Max_Line, Cleared);
         CuBit.UI.State.Finish_Frame (Output_UI);
         exit when not Cleared;
         CCL.UI_Outputs.Clear (Live_Host.Output);
         Output_Line := 1;
         Output_Column := 1;
      end loop;
      CCL.UI_Outputs.Painted (Live_Host.Output);
   end Render_Output;
   procedure Run_Live is new CCL.Evaluation.Evaluate_With_Values
     (Live_Context, Invoke_Live);
   procedure Submit_Live is new CCL.Sessions.Submit_With_Values (Live_Context, Invoke_Live);
   procedure Submit_Granted
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result;
      Shown : String := "");
   procedure Submit_Granted
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result;
      Shown : String := "") is
   begin
      Submit_Live (Item, Source, Fuel, Granted_Interfaces, Live_Host, Outcome, Shown);
   end Submit_Granted;
   procedure Submit_REPL is new CCL_REPL_Commands (Submit_Granted);
   procedure Handle_REPL_Event is new CCL_REPL_View.Handle_With_Executor (Submit_REPL);
   procedure Pump_Live is new CCL.Periodic_Programs.Evaluate_Values_Due
     (Live_Context, Live_Now, Invoke_Live);
   procedure Dispatch_Button is new CCL.UI_Buttons.Dispatch_One (Live_Context, Invoke_Live);

   procedure Set_Result (Text : String);
   function Prepare_Source (Result : out CCL.Language.Views.Conversion) return Boolean;

   procedure Toggle_Watch is
      Result : CCL.Periodic_Programs.Load_Result;
      View : CCL.Language.Views.Conversion;
   begin
      if Watching then
         CCL.Periodic_Programs.Stop (Live_Program);
         CCL_Desktop_Platform.Live_Label_Changed (CCL_Desktop_Platform.Stopped);
      else
         if not Prepare_Source (View) then return; end if;
         CCL.Periodic_Programs.Load
           (Live_Program, View.Canonical.Data (1 .. View.Canonical.Length), CCL_Window.Ticks,
            1_000, CCL.Periodic_Programs.Default_Fuel, Result);
         if Result /= CCL.Periodic_Programs.Loaded then
            Set_Result
              (case Result is
                  when CCL.Periodic_Programs.Source_Too_Long =>
                     "Watch: source exceeds" & Natural'Image (CCL.Language.DEFAULT_SOURCE_ROOM) & " bytes",
                  when CCL.Periodic_Programs.Identity_Exhausted => "Watch: instance identities exhausted",
                  when others => "Watch: previous invocation is still active");
            return;
         end if;
         CCL_Desktop_Platform.Live_Label_Changed (CCL_Desktop_Platform.Started);
      end if;
   end Toggle_Watch;

   procedure Render_Live_Label is
      State : constant CCL.Periodic_Programs.Lifecycle :=
        CCL.Periodic_Programs.State (Live_Program);
      Outcome : constant CCL.Language.Interpretation_Result :=
        CCL.Periodic_Programs.Last_Result (Live_Program);
      Bounds : constant CuBit.UI.Rect := Live_Label_Bounds;
      Clipped : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (Canvas, Bounds);
   begin
      CuBit.UI.Fill_Rect (Clipped, Bounds, Colors.face);
      CuBit.UI.Widgets.Label
        (Clipped, (Bounds.x + 4, Bounds.y + 2, Bounds.w - 8, Bounds.h - 4), Colors,
         (if CCL.UI_Labels.Visible (Live_Host.Label) then
             "CCL label:" & CCL.UI_Labels.Image (Live_Host.Label)
          elsif State = CCL.Periodic_Programs.Empty then "Live label: click Watch"
          elsif State = CCL.Periodic_Programs.Faulted then
             "Stopped: " & CCL.Sessions.Result_Image (Outcome)
          elsif CCL.Periodic_Programs.Completed_Runs (Live_Program) = 0 then "Waiting for sample"
          else (if Watching then "Live: " else "Stopped: ") &
            (if Outcome.Has_Text then Outcome.Result_Text.Data (1 .. Outcome.Result_Text.Length)
             else CCL.Sessions.Result_Image (Outcome))));
      CCL.UI_Labels.Painted (Live_Host.Label);
   end Render_Live_Label;

   procedure Render_Handler_Button is
      Clipped : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (Canvas, Handler_Button_Bounds);
   begin
      if CCL.UI_Buttons.Visible (Live_Button) then
         CuBit.UI.Draw_Button
           (Clipped, Handler_Button_Bounds, Colors,
            (if not CCL.UI_Buttons.Enabled (Live_Button) then CuBit.UI.Button_Disabled
             elsif Handler_Button_Pressed then CuBit.UI.Button_Pressed else CuBit.UI.Button_Normal),
            CCL.UI_Buttons.Caption (Live_Button));
      end if;
      CCL.UI_Buttons.Painted (Live_Button);
   end Render_Handler_Button;

   procedure Set_Result (Text : String) is
      Length : constant Natural := Natural'Min (Text'Length, Result_Text'Length);
   begin
      Result_Text := [others => ' '];
      if Length > 0 then
         Result_Text (1 .. Length) := Text (Text'First .. Text'First + Length - 1);
      end if;
      Result_Last := Length;
   end Set_Result;

   procedure Invalidate_Run_Result is
   begin
      Has_Run := False;
      VM_Has_Run := False;
      VM_Has_State := False;
      Has_VM_Inspection := False;
      VM_Continuous := False;
      Has_Compiled := False;
      Has_Verified := False;
      Debug_Map_Valid := False;
      Has_Active_Debug_Entry := False;
      Breakpoints := [others => False];
      Breakpoint_Paused := False;
      Ignore_Current_Breakpoint := False;
      VM_Step_Over_Active := False;
      Diagnostic_Line := 0;
      Diagnostic_Column := 0;
      Set_Result ("source changed");
   end Invalidate_Run_Result;

   procedure Reveal_Source_Cursor;

   procedure View_Error (View : CCL.Language.Views.Conversion) is
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Line, Column : Positive;
   begin
      if View.Status = CCL.Language.Views.Capacity_Exceeded then
         Set_Result ("Syntax view exceeds bounded source capacity; edits retained");
      else
         Set_Result ("Cannot convert source: " &
           CCL.Diagnostics.Message (View.Diagnostic) &
           " at" & Natural'Image (View.Position) & "; edits retained");
      end if;
      if View.Position > 0 then
         Position := CuBit.UI.Editor.Documents.Document_Position'Min
           (View.Position, CuBit.UI.Editor.Documents.Length (Source) + 1);
         CuBit.UI.Editor.Documents.Position_To_Line_Column (Source, Position, Line, Column);
         Diagnostic_Line := Line;
         Diagnostic_Column := Column;
      end if;
   end View_Error;

   function Prepare_Source (Result : out CCL.Language.Views.Conversion) return Boolean is
   begin
      CCL.Language.Views.Convert
        (CuBit.UI.Editor.Documents.Content (Source), Source_Syntax, Source_Syntax,
         Visible_Interfaces, Result);
      if Result.Status /= CCL.Language.Views.Converted then
         View_Error (Result);
         return False;
      end if;
      return True;
   end Prepare_Source;

   procedure Update_Active_Debug;

   procedure Toggle_Syntax (Format_Only : Boolean := False) is
      View : CCL.Language.Views.Conversion;
      Target : constant CCL.Language.Views.Surface :=
        (if Format_Only then Source_Syntax
         elsif Source_Syntax = CCL.Language.Views.Lisp then CCL.Language.Views.Basic
         else CCL.Language.Views.Lisp);
      Candidate : CuBit.UI.Editor.Documents.Document (SOURCE_CAPACITY);
      Edit : CuBit.UI.Editor.Documents.Edit_Result;
   begin
      if REPL_Visible then
         Set_Result ("F8 switches the source editor; the REPL reads Lisp or BASIC");
         return;
      end if;
      CCL.Language.Views.Convert
        (CuBit.UI.Editor.Documents.Content (Source), Source_Syntax, Target,
         Visible_Interfaces, View);
      if View.Status /= CCL.Language.Views.Converted then View_Error (View); return; end if;
      CuBit.UI.Editor.Documents.Initialize
        (Candidate, View.Rendered.Data (1 .. View.Rendered.Length), Edit);
      if Edit /= CuBit.UI.Editor.Documents.Applied then
         Set_Result ("Converted source does not fit; original edits retained");
         return;
      end if;
      Source_Histories.Save_Before_Edit (Source_History, Source, Source_Cursors);
      Source := Candidate;
      Source_Syntax := Target;
      Source_Nodes := View.Output_Nodes;
      CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, 1);
      Diagnostic_Line := 0;
      Diagnostic_Column := 0;
      Find_Active := False;
      --  No compile, VM initialization, host invocation, or watch reload.
      Update_Active_Debug;
      Reveal_Source_Cursor;
      Set_Result ((if Target = CCL.Language.Views.Basic then "BASIC" else "Lisp") &
        " source view; execution state unchanged");
   end Toggle_Syntax;

   procedure Show_Source_Dialog (Mode : CuBit.UI.File_Dialogs.Dialog_Mode) is
      Files : CuBit.File_Selection.File_List;
      Suggested : CuBit.File_Selection.File_Name;
      Result : CCL_Workspace.Storage_Result;
   begin
      if VM_Has_State and then not VM_Snapshot.Terminal then
         Set_Result ("stop the debugger before opening the workspace");
         return;
      end if;
      CCL_Workspace.List_Files (Files, Result);
      if Result /= CCL_Workspace.Succeeded then
         Set_Result ("workspace: " & CCL_Workspace.Storage_Result'Image (Result));
         return;
      end if;
      if Mode = CuBit.UI.File_Dialogs.Save_New_File then
         CCL_Workspace.Suggest_Name (Suggested, Result);
         --  Exhausted automatic numbering does not prohibit a user-chosen name.
         if Result /= CCL_Workspace.Succeeded then Suggested := (others => <>); end if;
      end if;
      CuBit.UI.File_Dialogs.Show
        (File_Dialog, Mode, Files, CCL_Workspace.Location, CuBit.File_Selection.Value (Suggested));
      Dialog_Background_Dirty := True;
   end Show_Source_Dialog;

   procedure Save_Source is
   begin
      Open_After_Save := False;
      Show_Source_Dialog (CuBit.UI.File_Dialogs.Save_New_File);
   end Save_Source;

   procedure Open_Source is
   begin
      Open_After_Save := False;
      if VM_Has_State and then not VM_Snapshot.Terminal then
         Set_Result ("stop the debugger before opening the workspace");
      elsif CuBit.UI.Editor.Documents.Content (Source) /= Saved_Source (1 .. Saved_Length) then
         CuBit.UI.File_Dialogs.Confirm_Unsaved
           (File_Dialog, CuBit.File_Selection.Value (Current_Filename));
         Dialog_Background_Dirty := True;
      else
         Show_Source_Dialog (CuBit.UI.File_Dialogs.Open_File);
      end if;
   end Open_Source;

   procedure Apply_File_Selection is
      Name : constant String := CuBit.UI.File_Dialogs.Filename (File_Dialog);
      Text : CCL_Workspace.Source_Buffer;
      Length : CCL_Workspace.Source_Length;
      Result : CCL_Workspace.Storage_Result;
      Edit : CuBit.UI.Editor.Documents.Edit_Result;
      Candidate : CuBit.UI.Editor.Documents.Document (SOURCE_CAPACITY);
      Accepted : Boolean;
   begin
      if CuBit.UI.File_Dialogs.Mode (File_Dialog) = CuBit.UI.File_Dialogs.Save_New_File then
         declare
            Content : constant String := CuBit.UI.Editor.Documents.Content (Source);
         begin
            CCL_Workspace.Save_New (Name, Content, Result);
            if Result = CCL_Workspace.Succeeded then
               Saved_Length := Content'Length;
               Saved_Source (1 .. Saved_Length) := Content;
            end if;
         end;
      else
         CCL_Workspace.Load (Name, Text, Length, Result);
         if Result = CCL_Workspace.Succeeded then
            CuBit.UI.Editor.Documents.Initialize (Candidate, Text (1 .. Length), Edit);
            if Edit /= CuBit.UI.Editor.Documents.Applied then
               Result := CCL_Workspace.Limit_Reached;
            else
               Source := Candidate;
               Source_Syntax := CCL.Language.Views.Detect (Text (1 .. Length));
               Saved_Source := Text;
               Saved_Length := Length;
               CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, 1);
               Source_Histories.Initialize (Source_History);
               Find_Active := False;
               Invalidate_Run_Result;
               Reveal_Source_Cursor;
            end if;
         end if;
      end if;
      if Result = CCL_Workspace.Succeeded then
         CuBit.File_Selection.Set (Current_Filename, Name, Accepted);
         REPL_Visible := False;
         Set_Result
           ((if CuBit.UI.File_Dialogs.Mode (File_Dialog) = CuBit.UI.File_Dialogs.Save_New_File
             then "saved " else "opened ") & Name & " in " & CCL_Workspace.Location);
         CuBit.UI.File_Dialogs.Close (File_Dialog);
         if Open_After_Save then
            Open_After_Save := False;
            Show_Source_Dialog (CuBit.UI.File_Dialogs.Open_File);
         end if;
      else
         CuBit.UI.File_Dialogs.Set_Error (File_Dialog,
           (case Result is
               when CCL_Workspace.Conflict => "Name already exists or has a pending save; choose another.",
               when CCL_Workspace.Invalid_Name => "Use a .ccl filename, at most 64 characters, with no path.",
               when CCL_Workspace.Not_Found => "File no longer exists. Cancel and reopen to refresh the list.",
               when others => CCL_Workspace.Storage_Result'Image (Result) & "; editor unchanged"));
      end if;
   end Apply_File_Selection;

   procedure Initialize_Visible_Interfaces is
      Resolved   : CCL.Catalog.Resolved_Operation;
      Error      : CCL.Catalog.Catalog_Error;
      Grant      : CCL.Catalog.Grant_Result;
      Found      : Boolean;
      Config_Installed : Boolean;
   begin
      CCL.Catalog.Initialize (Visible_Interfaces);
      CCL.Catalog.Initialize (Granted_Interfaces);
      Host.Install (Visible_Interfaces, Granted_Interfaces, Config_Installed);
      if not Config_Installed then raise Program_Error with "invalid CCL host environment"; end if;
      CCL.Interfaces.Workbench_UI.Publish (Visible_Interfaces, Error);
      if Error /= CCL.Catalog.Catalog_Valid then
         raise Program_Error with "invalid Workbench UI descriptor";
      end if;
      for Op in CCL.UI_Labels.Operation loop
         CCL.Catalog.Resolve (Visible_Interfaces, "ui." & CCL.UI_Labels.Name (Op), Resolved, Found);
         if not Found then raise Program_Error with "missing Workbench UI operation"; end if;
         CCL.Catalog.Install (Granted_Interfaces, Resolved, UI_BINDINGS (Op), Grant);
         if Grant /= CCL.Catalog.Grant_Added then
            raise Program_Error with "Workbench label binding not installed";
         end if;
      end loop;
      for Op in CCL.UI_Buttons.Operation loop
         CCL.Catalog.Resolve (Visible_Interfaces, "ui." & CCL.UI_Buttons.Name (Op), Resolved, Found);
         if not Found then raise Program_Error with "missing Workbench button operation"; end if;
         CCL.Catalog.Install (Granted_Interfaces, Resolved, BUTTON_BINDINGS (Op), Grant);
         if Grant /= CCL.Catalog.Grant_Added then raise Program_Error with "button binding not installed"; end if;
      end loop;
      for Op in CCL.UI_Outputs.Operation loop
         CCL.Catalog.Resolve (Visible_Interfaces,
           "ui." & CCL.UI_Outputs.Name (Op), Resolved, Found);
         if not Found then
            raise Program_Error with "missing Workbench output operation";
         end if;
         CCL.Catalog.Install
           (Granted_Interfaces, Resolved, OUTPUT_BINDINGS (Op), Grant);
         if Grant /= CCL.Catalog.Grant_Added then
            raise Program_Error with "output binding not installed";
         end if;
      end loop;
      for Op in CCL.UI_Icons.Operation loop
         CCL.Catalog.Resolve (Visible_Interfaces, "ui." & CCL.UI_Icons.Name (Op), Resolved, Found);
         if not Found then raise Program_Error with "missing Workbench icon operation"; end if;
         CCL.Catalog.Install (Granted_Interfaces, Resolved, CCL.UI_Icons.Binding (Op), Grant);
         if Grant /= CCL.Catalog.Grant_Added then raise Program_Error with "icon binding not installed"; end if;
      end loop;
      CCL.Catalog.Resolve (Visible_Interfaces, "ui." & Help.Name, Resolved, Found);
      if not Found then raise Program_Error with "missing Workbench help operation"; end if;
      CCL.Catalog.Install (Granted_Interfaces, Resolved, Help.Binding, Grant);
      if Grant /= CCL.Catalog.Grant_Added then raise Program_Error with "help binding not installed"; end if;
   end Initialize_Visible_Interfaces;

   procedure Run_Source is
      Outcome : CCL.Language.Interpretation_Result;
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Line, Column : Positive;
      View : CCL.Language.Views.Conversion;
   begin
      if not Prepare_Source (View) then return; end if;
      VM_Continuous := False;
      VM_Has_Run := False;
      REPL_Visible := False;
      Run_Live
        (View.Canonical.Data (1 .. View.Canonical.Length),
         CCL.Sessions.Default_Fuel, Visible_Interfaces,
         Granted_Interfaces, Live_Host, Outcome);
      Last_Outcome := Outcome;
      Has_Run := True;
      Diagnostic_Line := 0;
      Diagnostic_Column := 0;
      if Outcome.Status = CCL.Language.Succeeded then
         if not Outcome.Has_Value then
            Set_Result ("ok");
         elsif Outcome.Has_Text then
            if Outcome.Result_Text.Length = 0 then
               Set_Result ("");
            else
               Set_Result
                 (Outcome.Result_Text.Data (1 .. Outcome.Result_Text.Length));
            end if;
         elsif Outcome.Has_Character then
            Set_Result (String'(1 => Outcome.Result_Character));
         elsif not CCL.Language.Has_Scalar (Outcome) then
            Set_Result (CCL.Sessions.Result_Image (Outcome));
         elsif Outcome.Result_Value.Kind = CCL.VM.Integer_Value then
            Set_Result (Integer_64'Image (Outcome.Result_Value.Integer));
         else
            Set_Result
              ((if Outcome.Result_Value.Boolean then "true" else "false"));
         end if;
      elsif Outcome.Status = CCL.Language.Host_Import_Required then
         Set_Result ("host import requires compiled VM mode");
      elsif Outcome.Diagnostic_Position > 0 then
         Position := CuBit.UI.Editor.Documents.Document_Position'Min
           (Outcome.Diagnostic_Position,
            CuBit.UI.Editor.Documents.Length (Source) + 1);
         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, Position, Line, Column);
         Diagnostic_Line := Line;
         Diagnostic_Column := Column;
         Source_Histories.Break_Sequence (Source_History);
         CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, Position);
         Reveal_Source_Cursor;
         Set_Result (CCL.Sessions.Result_Image (Outcome));
      else
         Set_Result (CCL.Sessions.Result_Image (Outcome));
      end if;
   end Run_Source;

   procedure Update_VM_Inspection;

   procedure Compile_Source is
      Analysis : CCL.Language.Analysis_Result;
      Error    : CCL.VM.Validation_Error;
      Link_Error : CCL.Catalog.Link_Result;
      Debug_Error : CCL.Debug_Maps.Validation_Error;
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Line, Column : Positive;
      View : CCL.Language.Views.Conversion;
   begin
      CCL_Execution.Stop;
      if not CCL_Execution.Can_Replace then
         Set_Result ("Waiting for the previous run to drain; compile again when cleanup completes");
         return;
      end if;
      if not Prepare_Source (View) then return; end if;
      Source_Nodes := View.Input_Nodes;
      Has_Run := False;
      VM_Has_Run := False;
      VM_Has_State := False;
      Has_VM_Inspection := False;
      VM_Continuous := False;
      Has_Compiled := False;
      Has_Verified := False;
      Debug_Map_Valid := False;
      Has_Active_Debug_Entry := False;
      Breakpoints := [others => False];
      Breakpoint_Paused := False;
      Ignore_Current_Breakpoint := False;
      VM_Step_Over_Active := False;
      Diagnostic_Line := 0;
      Diagnostic_Column := 0;

      CCL.Language.Analyze
        (View.Canonical.Data (1 .. View.Canonical.Length), Visible_Interfaces, Analysis);
      if CCL.Language.Analysis_Status_Of (Analysis) /=
        CCL.Language.Analysis_Succeeded
      then
         if CCL.Language.Analysis_Diagnostic_Position (Analysis) > 0 then
            Position := CuBit.UI.Editor.Documents.Document_Position'Min
              (CCL.Language.Analysis_Diagnostic_Position (Analysis),
               CuBit.UI.Editor.Documents.Length (Source) + 1);
            CuBit.UI.Editor.Documents.Position_To_Line_Column
              (Source, Position, Line, Column);
            Diagnostic_Line := Line;
            Diagnostic_Column := Column;
            Source_Histories.Break_Sequence (Source_History);
            CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, Position);
            Reveal_Source_Cursor;
         end if;
         Set_Result
           ("analysis: " & CCL.Diagnostics.Message
              (CCL.Language.Analysis_Diagnostic (Analysis)));
         return;
      end if;

      CCL.Compiler.Compile (Analysis, Compiled_Artifact);
      Has_Compiled :=
        Compiled_Artifact.Status = CCL.Compiler.Compilation_Succeeded;
      if not Has_Compiled then
         if Compiled_Artifact.Source_Position > 0 then
            Position := CuBit.UI.Editor.Documents.Document_Position'Min
              ((if Compiled_Artifact.Diagnostic_Node /= CCL.Language.NO_NODE then
                   Source_Nodes (Compiled_Artifact.Diagnostic_Node).First
                else Compiled_Artifact.Source_Position),
               CuBit.UI.Editor.Documents.Length (Source) + 1);
            CuBit.UI.Editor.Documents.Position_To_Line_Column
              (Source, Position, Line, Column);
            Diagnostic_Line := Line;
            Diagnostic_Column := Column;
            Source_Histories.Break_Sequence (Source_History);
            CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, Position);
            Reveal_Source_Cursor;
         end if;
         Set_Result
           ("compile: " & CCL.Compiler.Compilation_Status'Image
              (Compiled_Artifact.Status));
         return;
      end if;

      CCL.Catalog.Link_Program
        (Granted_Interfaces, Compiled_Artifact.Linkage,
         Compiled_Artifact.Program, Link_Error, Schemas => Visible_Interfaces);
      if Link_Error /= CCL.Catalog.Link_Valid then
         Has_Compiled := False;
         Set_Result
           ("link: " & CCL.Catalog.Link_Result'Image (Link_Error));
         return;
      end if;

      CCL.VM.Verify
        (Compiled_Artifact.Program, Verified_Artifact, Error);
      Has_Verified := Error = CCL.VM.Valid;
      CCL.Debug_Maps.Validate
        (Compiled_Artifact.Debug, Compiled_Artifact.Program.Length,
         Debug_Error);
      Debug_Map_Valid := Debug_Error = CCL.Debug_Maps.Debug_Map_Valid;
      if Has_Verified then
         CCL_Execution.Load (Verified_Artifact, 4_096, VM_Has_State);
         if not VM_Has_State then Set_Result ("VM is still draining its previous run"); return; end if;
         VM_Snapshot := CCL_Execution.Snapshot;
         Update_Active_Debug;
         Update_VM_Inspection;
         if Debug_Map_Valid then
            Set_Result
              ("compiled and verified:" &
               CCL.VM.Program_Length'Image
                 (Compiled_Artifact.Program.Length) & " instructions");
         else
            Set_Result ("VM valid; debug map rejected");
         end if;
      else
         Set_Result
           ("verification: " & CCL.VM.Validation_Error'Image (Error));
      end if;
   end Compile_Source;

   procedure Update_Active_Debug is
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Line, Column : Positive;
   begin
      Has_Active_Debug_Entry := False;
      Debug_Source_First := 0;
      Debug_Source_End := 0;
      if not Debug_Map_Valid or else not VM_Has_State then
         return;
      end if;
      CCL.Debug_Maps.Find_Innermost
        (Compiled_Artifact.Debug, VM_Snapshot.Instruction,
         Active_Debug_Entry, Has_Active_Debug_Entry);
      if Has_Active_Debug_Entry and then Active_Debug_Entry.Node /= CCL.Language.NO_NODE then
         Debug_Source_First := Source_Nodes (Active_Debug_Entry.Node).First;
         Debug_Source_End := Source_Nodes (Active_Debug_Entry.Node).After_Last;
      end if;
      if Has_Active_Debug_Entry and then
        Debug_Source_First > 0
      then
         Position := CuBit.UI.Editor.Documents.Document_Position'Min
           (Debug_Source_First,
            CuBit.UI.Editor.Documents.Length (Source) + 1);
         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, Position, Line, Column);
         CuBit.UI.Editor.Viewports.Ensure_Visible
           (Source_View, Line,
            CuBit.UI.Editor.Documents.Line_Count (Source));
      end if;
   end Update_Active_Debug;

   procedure Update_VM_Inspection is
   begin
      if Has_Verified and then VM_Has_State then
         CCL_Execution.Inspect (VM_Inspection);
         Has_VM_Inspection := True;
      else
         Has_VM_Inspection := False;
      end if;
   end Update_VM_Inspection;

   procedure Update_VM_Result is
   begin
      VM_Has_Run := True;
      Has_Run := False;
      Diagnostic_Line := 0;
      Diagnostic_Column := 0;
      if Last_VM_Outcome.Status = CCL.VM.Completed and then
        Last_VM_Outcome.Has_Value
      then
         Set_Result (CCL.VM.Value_Image
           (Compiled_Artifact.Program.Data_Types, Last_VM_Outcome.Result_Value));
      elsif Last_VM_Outcome.Status = CCL.VM.Paused and then VM_Continuous then
         Set_Result ("VM running");
      else
         Set_Result
           ("VM: " & CCL.Diagnostics.Message
              (Last_VM_Outcome.Status));
      end if;
   end Update_VM_Result;

   procedure Advance_Bytecode (Instructions : Natural) is
   begin
      if not Has_Verified or else not VM_Has_State then
         return;
      end if;
      CCL_Execution.Advance (Instructions, Last_VM_Outcome);
      if Last_VM_Outcome.Status = CCL.VM.Waiting_For_Host and then
        not CCL_Execution.Waiting_For_IO
      then
         declare
            Value : CCL.VM.Value;
            Reply : CCL.Host_Values.Call_Result;
            Accepted : Boolean;
         begin
            -- Typed/resource calls require their approved service adapter;
            -- never reinterpret an object position as a scalar host argument.
            if Last_VM_Outcome.Request_Argument.Kind in CCL.VM.Scalar_Kind and then
              not Last_VM_Outcome.Request_Owned
            then
               Invoke_Live (Live_Host, Last_VM_Outcome.Requested_Binding,
                            CCL.Host_Values.From_Scalar (Last_VM_Outcome.Request_Argument), Reply);
            end if;
            Accepted := Reply.Success;
            if Accepted then
               CCL.Host_Values.To_Scalar (Reply.Value, Value, Accepted);
            else Value := CCL.VM.Integer_Constant (0);
            end if;
            CCL_Execution.Complete_Scalar (Value, Accepted);
         end;
         CCL_Execution.Advance (0, Last_VM_Outcome);
      end if;
      VM_Snapshot := CCL_Execution.Snapshot;
      Update_Active_Debug;
      Update_VM_Inspection;
      if VM_Snapshot.Terminal or else
        (VM_Snapshot.Waiting and not CCL_Execution.Waiting_For_IO)
      then
         VM_Continuous := False;
      end if;
      Update_VM_Result;
   end Advance_Bytecode;

   procedure Start_Bytecode is
   begin
      if not Has_Verified then
         Set_Result ("compile and verify before VM run");
         return;
      end if;

      if not VM_Has_State or else VM_Snapshot.Terminal then
         CCL_Execution.Load (Verified_Artifact, 4_096, VM_Has_State);
         if not VM_Has_State then Set_Result ("Waiting for cleanup before Run"); return; end if;
         VM_Snapshot := CCL_Execution.Snapshot;
         Update_Active_Debug;
         Update_VM_Inspection;
      end if;
      VM_Continuous := True;
      VM_Step_Over_Active := False;
      Breakpoint_Paused := False;
      Ignore_Current_Breakpoint := True;
      Set_Result ("VM running");
   end Start_Bytecode;

   procedure Pause_Bytecode is
   begin
      if VM_Has_State and then not VM_Snapshot.Terminal then
         VM_Continuous := False;
         VM_Step_Over_Active := False;
         Set_Result ("VM paused");
      end if;
   end Pause_Bytecode;

   procedure Stop_Bytecode is
   begin
      CCL.UI_Buttons.Close (Live_Button);
      Handler_Button_Pressed := False;
      if VM_Has_State and then not VM_Snapshot.Terminal then
         CCL_Execution.Stop;
         VM_Continuous := False;
         VM_Step_Over_Active := False;
         VM_Snapshot := CCL_Execution.Snapshot;
         Last_VM_Outcome :=
           (Status => VM_Snapshot.Status, Fuel_Remaining => VM_Snapshot.Fuel_Remaining,
            Steps => VM_Snapshot.Steps, others => <>);
         Update_Active_Debug;
         Update_VM_Inspection;
         Update_VM_Result;
      end if;
   end Stop_Bytecode;

   procedure Step_Bytecode is
   begin
      if not Has_Verified then
         Set_Result ("compile and verify before stepping");
         return;
      end if;
      if not VM_Has_State then
         CCL_Execution.Load (Verified_Artifact, 4_096, VM_Has_State);
         if not VM_Has_State then Set_Result ("Waiting for cleanup before Step"); return; end if;
         VM_Snapshot := CCL_Execution.Snapshot;
         Update_Active_Debug;
         Update_VM_Inspection;
      end if;
      if not VM_Snapshot.Terminal then
         VM_Continuous := False;
         VM_Step_Over_Active := False;
         Breakpoint_Paused := False;
         Advance_Bytecode (1);
      end if;
   end Step_Bytecode;

   procedure Step_Over_Bytecode is
      Position : CCL.VM.Program_Length;
   begin
      if not Has_Verified then
         Set_Result ("compile and verify before stepping");
         return;
      elsif not VM_Has_State or else VM_Snapshot.Terminal then
         Step_Bytecode;
         return;
      end if;

      Position := CCL.VM.Program_Length (VM_Snapshot.Instruction);
      if Has_Active_Debug_Entry and then
        Active_Debug_Entry.End_PC > Position + 1
      then
         Step_Over_End := Active_Debug_Entry.End_PC;
         VM_Step_Over_Active := True;
         VM_Continuous := True;
         Breakpoint_Paused := False;
         Ignore_Current_Breakpoint := True;
         Set_Result ("stepping over source expression");
      else
         Step_Bytecode;
      end if;
   end Step_Over_Bytecode;

   function Source_Cursor return CuBit.UI.Editor.Cursors.Cursor_State is
     (CuBit.UI.Editor.Cursors.Element
        (Source_Cursors,
         CuBit.UI.Editor.Cursors.Primary_Index (Source_Cursors)));

   procedure Store_Source_Cursor
     (Value : CuBit.UI.Editor.Cursors.Cursor_State)
   is
   begin
      CuBit.UI.Editor.Cursors.Set_Element
        (Source_Cursors,
         CuBit.UI.Editor.Cursors.Primary_Index (Source_Cursors), Value);
   end Store_Source_Cursor;

   procedure Collapse_Source_Cursors is
      Position : constant CuBit.UI.Editor.Documents.Document_Position :=
        Source_Cursor.Position;
   begin
      CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, Position);
   end Collapse_Source_Cursors;

   function Maximum_Source_Columns return Positive is
      Maximum : Positive := 1;
   begin
      for Line in 1 .. CuBit.UI.Editor.Documents.Line_Count (Source) loop
         Maximum := Positive'Max
           (Maximum,
            CuBit.UI.Editor.Documents.Line_Length (Source, Line) + 1);
      end loop;
      return Maximum;
   end Maximum_Source_Columns;

   procedure Reveal_Source_Cursor is
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Line, Column : Positive;
      First_Cursor_Line : Positive :=
        CuBit.UI.Editor.Documents.Line_Count (Source);
      Last_Cursor_Line : Positive := 1;
      First_Cursor_Column : Positive := Maximum_Source_Columns;
      Last_Cursor_Column : Positive := 1;
      First_Visible : constant Positive :=
        CuBit.UI.Editor.Viewports.First_Line (Source_View);
      Visible_Lines : constant Positive :=
        CuBit.UI.Editor.Viewports.Line_Capacity (Source_View);
      Last_Visible : constant Positive := Positive'Min
        (CuBit.UI.Editor.Documents.Line_Count (Source),
         First_Visible + Visible_Lines - 1);
      First_Visible_Column : constant Positive :=
        CuBit.UI.Editor.Viewports.First_Column (Source_View);
      Visible_Columns : constant Positive :=
        CuBit.UI.Editor.Viewports.Column_Capacity (Source_View);
      Last_Visible_Column : constant Positive :=
        First_Visible_Column + Visible_Columns - 1;
   begin
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, State.Position, Line, Column);
         First_Cursor_Line := Positive'Min (First_Cursor_Line, Line);
         Last_Cursor_Line := Positive'Max (Last_Cursor_Line, Line);
         First_Cursor_Column := Positive'Min (First_Cursor_Column, Column);
         Last_Cursor_Column := Positive'Max (Last_Cursor_Column, Column);
      end loop;
      if First_Cursor_Line < First_Visible then
         CuBit.UI.Editor.Viewports.Scroll_Lines
           (Source_View,
            Integer (First_Cursor_Line) - Integer (First_Visible),
            CuBit.UI.Editor.Documents.Line_Count (Source));
      elsif Last_Cursor_Line > Last_Visible then
         CuBit.UI.Editor.Viewports.Ensure_Visible
           (Source_View, Last_Cursor_Line,
            CuBit.UI.Editor.Documents.Line_Count (Source));
      end if;
      if First_Cursor_Column < First_Visible_Column then
         CuBit.UI.Editor.Viewports.Scroll_Columns
           (Source_View,
            Integer (First_Cursor_Column) - Integer (First_Visible_Column),
            Maximum_Source_Columns);
      elsif Last_Cursor_Column > Last_Visible_Column then
         CuBit.UI.Editor.Viewports.Ensure_Column_Visible
           (Source_View, Last_Cursor_Column, Maximum_Source_Columns);
      end if;
   end Reveal_Source_Cursor;

   procedure Place_Source_Cursor
     (Position : CuBit.UI.Editor.Documents.Document_Position;
      Extend_Selection : Boolean; Preserve_Column : Boolean := False)
   is
      State : CuBit.UI.Editor.Cursors.Cursor_State := Source_Cursor;
      Line, Column : Positive;
   begin
      Source_Histories.Break_Sequence (Source_History);
      State.Position := Position;
      if not Extend_Selection then State.Anchor := Position; end if;
      if not Preserve_Column then
         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, Position, Line, Column);
         State.Preferred_Column := Column;
      end if;
      Store_Source_Cursor (State);
      Reveal_Source_Cursor;
   end Place_Source_Cursor;

   procedure Insert_Source
     (Text : String; Changed : out Boolean;
      Operation : Source_Histories.Operation_Kind :=
        Source_Histories.Insert_Characters)
   is
      Result : CuBit.UI.Editor.Documents.Edit_Result;
      Plan : CuBit.UI.Editor.Transactions.Edit_Plan;
      Document_Length : constant Natural :=
        CuBit.UI.Editor.Documents.Length (Source);
   begin
      CuBit.UI.Editor.Transactions.Build
        (Source_Cursors, Document_Length, Plan);
      if Text'Length = 0 or else not CuBit.UI.Editor.Transactions.Final_Length_Fits
        (Plan, Document_Length, Text'Length, SOURCE_CAPACITY)
      then
         Changed := False;
         return;
      end if;
      Source_Histories.Save_Before_Edit
        (Source_History, Source, Source_Cursors, Operation);
      CuBit.UI.Editor.Transactions.Replace_All
        (Source, Source_Cursors, Text, Result);
      Changed := Result = CuBit.UI.Editor.Documents.Applied and then
        Text'Length > 0;
      if Changed then
         Invalidate_Run_Result;
         Reveal_Source_Cursor;
      end if;
   end Insert_Source;

   procedure Backspace_Source (Changed : out Boolean) is
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Result : CuBit.UI.Editor.Documents.Edit_Result;
      Has_Deletion : Boolean := False;
   begin
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         if State.Position /= State.Anchor or else State.Position > 1 then
            Has_Deletion := True;
         end if;
      end loop;
      if not Has_Deletion then
         Changed := False;
         return;
      end if;
      Source_Histories.Save_Before_Edit
        (Source_History, Source, Source_Cursors,
         Source_Histories.Delete_Backward);
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         if State.Position = State.Anchor and then State.Position > 1 then
            State.Anchor := State.Position - 1;
            CuBit.UI.Editor.Cursors.Set_Element
              (Source_Cursors, Index, State);
         end if;
      end loop;
      CuBit.UI.Editor.Transactions.Replace_All
        (Source, Source_Cursors, "", Result);
      Changed := Has_Deletion and then
        Result = CuBit.UI.Editor.Documents.Applied;
      if Changed then
         Invalidate_Run_Result;
         Reveal_Source_Cursor;
      end if;
   end Backspace_Source;

   procedure Delete_Source_Forward (Changed : out Boolean) is
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Result : CuBit.UI.Editor.Documents.Edit_Result;
      Has_Deletion : Boolean := False;
   begin
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         if State.Position /= State.Anchor or else
           State.Position <= CuBit.UI.Editor.Documents.Length (Source)
         then
            Has_Deletion := True;
         end if;
      end loop;
      if not Has_Deletion then
         Changed := False;
         return;
      end if;
      Source_Histories.Save_Before_Edit
        (Source_History, Source, Source_Cursors,
         Source_Histories.Delete_Forward);
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         if State.Position = State.Anchor and then
           State.Position <= CuBit.UI.Editor.Documents.Length (Source)
         then
            State.Anchor := State.Position + 1;
            CuBit.UI.Editor.Cursors.Set_Element
              (Source_Cursors, Index, State);
         end if;
      end loop;
      CuBit.UI.Editor.Transactions.Replace_All
        (Source, Source_Cursors, "", Result);
      Changed := Has_Deletion and then
        Result = CuBit.UI.Editor.Documents.Applied;
      if Changed then
         Invalidate_Run_Result;
         Reveal_Source_Cursor;
      end if;
   end Delete_Source_Forward;

   procedure Move_Source_Horizontal
     (Right, By_Word, Extend_Selection : Boolean)
   is
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Text : constant String := CuBit.UI.Editor.Documents.Content (Source);
      Line, Column : Positive;

      function Is_Word_Character (Value : Character) return Boolean is
        ((Value >= 'a' and then Value <= 'z') or else
         (Value >= 'A' and then Value <= 'Z') or else
         (Value >= '0' and then Value <= '9') or else Value = '_');

      function Is_Whitespace (Value : Character) return Boolean is
        (Value = ' ' or else Value = ASCII.HT or else
         Value = ASCII.LF or else Value = ASCII.CR);
   begin
      Source_Histories.Break_Sequence (Source_History);
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         Position := State.Position;
         if not Extend_Selection and then State.Position /= State.Anchor then
            Position :=
              (if Right then
                 CuBit.UI.Editor.Documents.Document_Position'Max
                   (State.Position, State.Anchor)
               else
                 CuBit.UI.Editor.Documents.Document_Position'Min
                   (State.Position, State.Anchor));
         elsif By_Word and then Right then
            if Position <= Text'Length and then
              Is_Word_Character (Text (Position))
            then
               while Position <= Text'Length and then
                 Is_Word_Character (Text (Position))
               loop
                  Position := Position + 1;
               end loop;
               while Position <= Text'Length and then
                 Is_Whitespace (Text (Position))
               loop
                  Position := Position + 1;
               end loop;
            elsif Position <= Text'Length and then
              Is_Whitespace (Text (Position))
            then
               while Position <= Text'Length and then
                 Is_Whitespace (Text (Position))
               loop
                  Position := Position + 1;
               end loop;
            elsif Position <= Text'Length then
               Position := Position + 1;
            end if;
         elsif By_Word then
            if Position > 1 and then
              Is_Whitespace (Text (Position - 1))
            then
               while Position > 1 and then
                 Is_Whitespace (Text (Position - 1))
               loop
                  Position := Position - 1;
               end loop;
            end if;
            if Position > 1 and then
              Is_Word_Character (Text (Position - 1))
            then
               while Position > 1 and then
                 Is_Word_Character (Text (Position - 1))
               loop
                  Position := Position - 1;
               end loop;
            elsif Position > 1 then
               Position := Position - 1;
            end if;
         elsif Right and then Position <= Text'Length then
            Position := Position + 1;
         elsif not Right and then Position > 1 then
            Position := Position - 1;
         end if;
         State.Position := Position;
         if not Extend_Selection then State.Anchor := Position; end if;
         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, Position, Line, Column);
         State.Preferred_Column := Column;
         CuBit.UI.Editor.Cursors.Set_Element (Source_Cursors, Index, State);
      end loop;
      CuBit.UI.Editor.Cursors.Coalesce (Source_Cursors);
      Reveal_Source_Cursor;
   end Move_Source_Horizontal;

   procedure Move_Source_Vertical
     (Direction : CuBit.UI.Editor.Documents.Vertical_Direction;
      Extend_Selection : Boolean)
   is
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Position : CuBit.UI.Editor.Documents.Document_Position;
   begin
      Source_Histories.Break_Sequence (Source_History);
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         CuBit.UI.Editor.Documents.Move_Vertically
           (Source, State.Position, State.Preferred_Column,
            Direction, Position);
         State.Position := Position;
         if not Extend_Selection then State.Anchor := Position; end if;
         CuBit.UI.Editor.Cursors.Set_Element (Source_Cursors, Index, State);
      end loop;
      CuBit.UI.Editor.Cursors.Coalesce (Source_Cursors);
      Reveal_Source_Cursor;
   end Move_Source_Vertical;

   procedure Add_Source_Cursor_Vertically
     (Direction : CuBit.UI.Editor.Documents.Vertical_Direction)
   is
      State : constant CuBit.UI.Editor.Cursors.Cursor_State := Source_Cursor;
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Result : CuBit.UI.Editor.Cursors.Add_Result;
   begin
      Source_Histories.Break_Sequence (Source_History);
      CuBit.UI.Editor.Documents.Move_Vertically
        (Source, State.Position, State.Preferred_Column,
         Direction, Position);
      if Position = State.Position then
         return;
      end if;

      CuBit.UI.Editor.Cursors.Add_At
        (Source_Cursors, Position, State.Preferred_Column, Result);
      if Result = CuBit.UI.Editor.Cursors.Cursor_Limit_Reached then
         Set_Result ("cursor limit reached");
      end if;
      Reveal_Source_Cursor;
   end Add_Source_Cursor_Vertically;

   procedure Move_Source_Line_End
     (To_End, Extend_Selection : Boolean)
   is
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Line, Column : Positive;
      Position : CuBit.UI.Editor.Documents.Document_Position;
   begin
      Source_Histories.Break_Sequence (Source_History);
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, State.Position, Line, Column);
         Position := CuBit.UI.Editor.Documents.Line_Column_To_Position
           (Source, Line,
            (if To_End then
               CuBit.UI.Editor.Documents.Line_Length (Source, Line) + 1
             else 1));
         State.Position := Position;
         if not Extend_Selection then
            State.Anchor := Position;
         end if;
         State.Preferred_Column :=
           (if To_End then
              CuBit.UI.Editor.Documents.Line_Length (Source, Line) + 1
            else 1);
         CuBit.UI.Editor.Cursors.Set_Element
           (Source_Cursors, Index, State);
      end loop;
      CuBit.UI.Editor.Cursors.Coalesce (Source_Cursors);
      Reveal_Source_Cursor;
   end Move_Source_Line_End;

   procedure Select_All_Source is
      State : CuBit.UI.Editor.Cursors.Cursor_State := Source_Cursor;
   begin
      Source_Histories.Break_Sequence (Source_History);
      State.Anchor := 1;
      State.Position := CuBit.UI.Editor.Documents.Length (Source) + 1;
      Store_Source_Cursor (State);
      Reveal_Source_Cursor;
   end Select_All_Source;

   procedure Select_Next_Occurrence is
      Text : constant String := CuBit.UI.Editor.Documents.Content (Source);
      State : CuBit.UI.Editor.Cursors.Cursor_State := Source_Cursor;
      Selection_First : CuBit.UI.Editor.Documents.Document_Position :=
        CuBit.UI.Editor.Documents.Document_Position'Min
          (State.Position, State.Anchor);
      Selection_End : CuBit.UI.Editor.Documents.Document_Position :=
        CuBit.UI.Editor.Documents.Document_Position'Max
          (State.Position, State.Anchor);
      Candidate : Natural := 0;
      Line, Column : Positive;
      Add_Result : CuBit.UI.Editor.Cursors.Add_Result;
      Wrapped : Boolean := False;

      function Is_Word_Character (Value : Character) return Boolean is
        ((Value >= 'a' and then Value <= 'z') or else
         (Value >= 'A' and then Value <= 'Z') or else
         (Value >= '0' and then Value <= '9') or else Value = '_');
   begin
      Source_Histories.Break_Sequence (Source_History);
      if State.Position = State.Anchor then
         declare
            Index : Natural := 0;
            First, Last : Positive;
         begin
            if State.Position <= Text'Length and then
              Is_Word_Character (Text (State.Position))
            then
               Index := State.Position;
            elsif State.Position > 1 and then
              Is_Word_Character (Text (State.Position - 1))
            then
               Index := State.Position - 1;
            end if;
            if Index = 0 then
               Set_Result ("Ctrl+D requires a word or selection");
               return;
            end if;
            First := Index;
            Last := Index;
            while First > 1 and then
              Is_Word_Character (Text (First - 1))
            loop
               First := First - 1;
            end loop;
            while Last < Text'Length and then
              Is_Word_Character (Text (Last + 1))
            loop
               Last := Last + 1;
            end loop;
            State.Anchor := First;
            State.Position := Last + 1;
            CuBit.UI.Editor.Documents.Position_To_Line_Column
              (Source, State.Position, Line, Column);
            State.Preferred_Column := Column;
            CuBit.UI.Editor.Cursors.Set_Element
              (Source_Cursors,
               CuBit.UI.Editor.Cursors.Primary_Index (Source_Cursors), State);
            Reveal_Source_Cursor;
            Set_Result ("selected word; Ctrl+D finds the next occurrence");
            return;
         end;
      end if;

      Selection_First := CuBit.UI.Editor.Documents.Document_Position'Min
        (State.Position, State.Anchor);
      Selection_End := CuBit.UI.Editor.Documents.Document_Position'Max
        (State.Position, State.Anchor);
      declare
         Pattern_Length : constant Positive := Selection_End - Selection_First;
         Pattern : constant String :=
           Text (Selection_First .. Selection_End - 1);
         Last_Candidate : constant Positive :=
           Text'Length - Pattern_Length + 1;
         Whole_Word : Boolean := True;

         function Occurrence_Available (First : Positive) return Boolean is
            Last : constant Positive := First + Pattern_Length;
            Existing : CuBit.UI.Editor.Cursors.Cursor_State;
            Existing_First, Existing_Last : Positive;
         begin
            for Index in 1 ..
              CuBit.UI.Editor.Cursors.Length (Source_Cursors)
            loop
               Existing :=
                 CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
               Existing_First := Positive'Min
                 (Existing.Position, Existing.Anchor);
               Existing_Last := Positive'Max
                 (Existing.Position, Existing.Anchor);
               if (Existing_First = Existing_Last and then
                   Existing_First >= First and then Existing_First <= Last) or
                 else
                 (Existing_First < Existing_Last and then
                  First < Existing_Last and then Existing_First < Last)
               then
                  return False;
               end if;
            end loop;
            return True;
         end Occurrence_Available;

         procedure Find_In_Range (First, Last : Positive) is
            Next : Positive := First;
            Search : CuBit.UI.Editor.Search.Search_Result;
         begin
            while Next <= Last loop
               CuBit.UI.Editor.Search.Find_Next
                 (Text, Pattern, Start_At => Next, Wrap => False,
                  Whole_Word => Whole_Word, Case_Sensitive => True,
                  Result => Search);
               exit when Search.Status /=
                 CuBit.UI.Editor.Search.Match_Found or else
                 Search.First > Last;
               if Occurrence_Available (Search.First) then
                  Candidate := Search.First;
                  return;
               elsif Search.First = Text'Length then
                  return;
               else
                  Next := Search.First + 1;
               end if;
            end loop;
         end Find_In_Range;
      begin
         for Position in Selection_First .. Selection_End - 1 loop
            if not Is_Word_Character (Text (Position)) then
               Whole_Word := False;
               exit;
            end if;
         end loop;
         if Whole_Word then
            Whole_Word :=
              (Selection_First = 1 or else
               not Is_Word_Character (Text (Selection_First - 1))) and then
              (Selection_End > Text'Length or else
               not Is_Word_Character (Text (Selection_End)));
         end if;

         if Selection_End <= Last_Candidate then
            Find_In_Range (Selection_End, Last_Candidate);
         end if;
         if Candidate = 0 and then Selection_End > 1 then
            Find_In_Range
              (1, Positive'Min (Last_Candidate, Selection_End - 1));
            Wrapped := Candidate > 0;
         end if;
         if Candidate = 0 then
            Set_Result ("no unselected occurrence");
            return;
         end if;

         CuBit.UI.Editor.Documents.Position_To_Line_Column
           (Source, Candidate + Pattern_Length, Line, Column);
         CuBit.UI.Editor.Cursors.Add_Selection
           (Source_Cursors,
            Anchor => Candidate,
            Position => Candidate + Pattern_Length,
            Preferred_Column => Column,
            Result => Add_Result);
         if Add_Result = CuBit.UI.Editor.Cursors.Cursor_Limit_Reached then
            Set_Result ("cursor limit reached");
         elsif Add_Result = CuBit.UI.Editor.Cursors.Cursor_Added then
            Reveal_Source_Cursor;
            Set_Result
              ((if Wrapped then "wrapped; " else "") &
               "selected next occurrence");
         else
            Set_Result ("occurrence already selected");
         end if;
      end;
   end Select_Next_Occurrence;

   procedure Open_Find is
      State : constant CuBit.UI.Editor.Cursors.Cursor_State := Source_Cursor;
      First : constant Positive := Positive'Min
        (State.Position, State.Anchor);
      Last : constant Positive := Positive'Max
        (State.Position, State.Anchor);
      Accepted : Boolean;
   begin
      if Last > First and then
        Last - First <= CuBit.UI.Editor.MAX_TEXT_LENGTH
      then
         CuBit.UI.Editor.Initialize
           (Find_Query,
            CuBit.UI.Editor.Documents.Content (Source) (First .. Last - 1),
            Accepted);
      else
         CuBit.UI.Editor.Initialize (Find_Query, "", Accepted);
      end if;
      Find_Active := Accepted;
      Set_Result ("find: Enter next, Escape close");
   end Open_Find;

   procedure Find_Next_Query is
      Text : constant String := CuBit.UI.Editor.Documents.Content (Source);
      Pattern : constant String := CuBit.UI.Editor.Content (Find_Query);
      Start_At : constant Positive := Positive'Max
        (Source_Cursor.Position, Source_Cursor.Anchor);
      Search : CuBit.UI.Editor.Search.Search_Result;
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Line, Column : Positive;
   begin
      CuBit.UI.Editor.Search.Find_Next
        (Text, Pattern, Start_At => Start_At, Wrap => True,
         Whole_Word => False, Case_Sensitive => True, Result => Search);
      case Search.Status is
         when CuBit.UI.Editor.Search.Match_Found =>
            CuBit.UI.Editor.Cursors.Initialize
              (Source_Cursors, Search.Last);
            State := Source_Cursor;
            State.Anchor := Search.First;
            State.Position := Search.Last;
            CuBit.UI.Editor.Documents.Position_To_Line_Column
              (Source, State.Position, Line, Column);
            State.Preferred_Column := Column;
            Store_Source_Cursor (State);
            Reveal_Source_Cursor;
            Set_Result
              ((if Search.First < Start_At then "find wrapped; " else "") &
               "match selected");
         when CuBit.UI.Editor.Search.No_Match =>
            Set_Result ("no match");
         when CuBit.UI.Editor.Search.Empty_Pattern =>
            Set_Result ("enter text to find");
         when CuBit.UI.Editor.Search.Pattern_Too_Long =>
            Set_Result ("search text exceeds bounded search limit");
      end case;
   end Find_Next_Query;

   procedure Find_Matching_Paren
     (Text : String;
      Cursor : CuBit.UI.Editor.Documents.Document_Position;
      Found : out Boolean;
      Candidate, Match : out Positive)
   is
      type Paren_Stack is array (Positive range 1 .. SOURCE_CAPACITY)
        of Positive;
      Stack : Paren_Stack := [others => 1];
      Depth : Natural range 0 .. SOURCE_CAPACITY := 0;
      Target : Natural := 0;
      Offset : Natural := 0;
      Position, Open_Position : Positive;

      function Is_Paren (Value : Character) return Boolean is
        (Value = '(' or else Value = ')');
   begin
      Found := False;
      Candidate := 1;
      Match := 1;
      if Cursor <= Text'Length and then
        Is_Paren (Text (Text'First + Cursor - 1))
      then
         Target := Cursor;
      elsif Cursor > 1 and then Cursor - 1 <= Text'Length and then
        Is_Paren (Text (Text'First + Cursor - 2))
      then
         Target := Cursor - 1;
      end if;
      if Target = 0 then
         return;
      end if;

      while Offset < Text'Length loop
         if Text (Text'First + Offset) = '#' then
            while Offset < Text'Length and then
              Text (Text'First + Offset) /= ASCII.LF and then
              Text (Text'First + Offset) /= ASCII.CR
            loop
               Offset := Offset + 1;
            end loop;
         elsif Text (Text'First + Offset) = '(' then
            Depth := Depth + 1;
            Stack (Depth) := Offset + 1;
            Offset := Offset + 1;
         elsif Text (Text'First + Offset) = ')' then
            Position := Offset + 1;
            if Depth > 0 then
               Open_Position := Stack (Depth);
               if Target = Open_Position or else Target = Position then
                  Candidate := Target;
                  Match :=
                    (if Target = Open_Position then Position
                     else Open_Position);
                  Found := True;
                  return;
               end if;
               Depth := Depth - 1;
            end if;
            Offset := Offset + 1;
         else
            Offset := Offset + 1;
         end if;
      end loop;
   end Find_Matching_Paren;

   --  This bounded scanner controls presentation only.  Parsing, diagnostics,
   --  types, and execution always use CCL.Language's independent parser.
   procedure Build_Source_Styles (Text : String) is
      Offset : Natural := 0;

      Dark_Field : constant Boolean :=
        (Colors.field and 255) + (Shift_Right (Colors.field, 8) and 255) +
        (Shift_Right (Colors.field, 16) and 255) < 384;
      COMMENT_COLOR : constant CuBit.UI.Color := (if Dark_Field then 16#93B79B# else 16#55705A#);
      FORM_COLOR : constant CuBit.UI.Color := (if Dark_Field then 16#C6A2D5# else 16#704A7C#);
      LITERAL_COLOR : constant CuBit.UI.Color := (if Dark_Field then 16#E4B889# else 16#8B4A19#);
      BOOLEAN_COLOR : constant CuBit.UI.Color := (if Dark_Field then 16#8DBFE3# else 16#245F88#);
      DELIMITER_COLOR : constant CuBit.UI.Color := Colors.muted;
      MATCH_COLOR : constant CuBit.UI.Color := 16#C8AD63#;

      function Is_Name_Character (Item : Character) return Boolean is
        ((Item >= 'a' and then Item <= 'z') or else
         (Item >= 'A' and then Item <= 'Z') or else
         (Item >= '0' and then Item <= '9') or else
         Item = '-' or else Item = '_' or else Item = '.' or else
         Item = '?' or else Item = '+' or else Item = '=');

      procedure Add_Style
        (First_Offset, End_Offset : Natural; Foreground : CuBit.UI.Color)
      is
      begin
         if End_Offset > First_Offset and then
           Source_Style_Count < MAX_SOURCE_STYLE_SPANS
         then
            Source_Style_Count := Source_Style_Count + 1;
            Source_Styles (Source_Style_Count) :=
              (firstPosition => First_Offset + 1,
               lastPosition => End_Offset,
               foreground => Foreground,
               decoration => CuBit.UI.No_Text_Decoration,
               decorationColor => 0);
         end if;
      end Add_Style;
   begin
      Source_Style_Count := 0;
      while Offset < Text'Length loop
         declare
            Start : constant Natural := Offset;
            Item : constant Character := Text (Text'First + Offset);
         begin
            if Item = '#' then
               while Offset < Text'Length and then
                 Text (Text'First + Offset) /= ASCII.LF and then
                 Text (Text'First + Offset) /= ASCII.CR
               loop
                  Offset := Offset + 1;
               end loop;
               Add_Style (Start, Offset, COMMENT_COLOR);
            elsif Item in '(' | ')' | ',' | '*' | '/' | '%' then
               Offset := Offset + 1;
               Add_Style (Start, Offset, DELIMITER_COLOR);
            elsif Item >= '0' and then Item <= '9' then
               while Offset < Text'Length and then
                 Text (Text'First + Offset) >= '0' and then
                 Text (Text'First + Offset) <= '9'
               loop
                  Offset := Offset + 1;
               end loop;
               Add_Style (Start, Offset, LITERAL_COLOR);
            elsif Item = '-' and then Offset + 1 < Text'Length and then
              Text (Text'First + Offset + 1) >= '0' and then
              Text (Text'First + Offset + 1) <= '9'
            then
               Offset := Offset + 1;
               while Offset < Text'Length and then
                 Text (Text'First + Offset) >= '0' and then
                 Text (Text'First + Offset) <= '9'
               loop
                  Offset := Offset + 1;
               end loop;
               Add_Style (Start, Offset, LITERAL_COLOR);
            elsif Is_Name_Character (Item) then
               while Offset < Text'Length and then
                 Is_Name_Character (Text (Text'First + Offset))
               loop
                  Offset := Offset + 1;
               end loop;
               declare
                  Name : constant String :=
                    Text (Text'First + Start .. Text'First + Offset - 1);
               begin
                  if Name = "true" or else Name = "false" then
                     Add_Style (Start, Offset, BOOLEAN_COLOR);
                  elsif Name = "let" or else Name = "LET" or else
                    Name = "IN" or else Name = "END" or else Name = "if" or else
                    Name = "IF" or else Name = "THEN" or else Name = "ELSE" or else
                    Name = "MOD" or else
                    Name = "not" or else Name = "+" or else Name = "="
                  then
                     Add_Style (Start, Offset, FORM_COLOR);
                  elsif (for some Character_Of_Name of Name =>
                           Character_Of_Name = '.')
                  then
                     Add_Style (Start, Offset, Colors.accent);
                  end if;
               end;
            elsif Item = ' ' or else Item = ASCII.HT or else
              Item = ASCII.LF or else Item = ASCII.CR
            then
               Offset := Offset + 1;
            else
               Offset := Offset + 1;
               Add_Style (Start, Offset, Colors.danger);
            end if;
         end;
      end loop;
      declare
         Found : Boolean;
         Candidate, Match : Positive;
      begin
         Find_Matching_Paren
           (Text, Source_Cursor.Position, Found, Candidate, Match);
         if Found then
            for Index in 1 .. Source_Style_Count loop
               if Source_Styles (Index).firstPosition = Candidate or else
                 Source_Styles (Index).firstPosition = Match
               then
                  Source_Styles (Index).decoration := CuBit.UI.Text_Underline;
                  Source_Styles (Index).decorationColor := MATCH_COLOR;
               end if;
            end loop;
         end if;
      end;
   end Build_Source_Styles;

   procedure Jump_To_Matching_Paren (Extend_Selection : Boolean) is
      Text : constant String := CuBit.UI.Editor.Documents.Content (Source);
      State : CuBit.UI.Editor.Cursors.Cursor_State;
      Candidate, Match : Positive;
      Found, Any_Found : Boolean := False;
      Target : CuBit.UI.Editor.Documents.Document_Position;
      Line, Column : Positive;
   begin
      Source_Histories.Break_Sequence (Source_History);
      for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
         State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         Find_Matching_Paren
           (Text, State.Position, Found, Candidate, Match);
         if Found then
            Target :=
              (if Extend_Selection and then Match > Candidate then Match + 1
               else Match);
            State.Position := Target;
            if not Extend_Selection then
               State.Anchor := Target;
            end if;
            CuBit.UI.Editor.Documents.Position_To_Line_Column
              (Source, Target, Line, Column);
            State.Preferred_Column := Column;
            CuBit.UI.Editor.Cursors.Set_Element
              (Source_Cursors, Index, State);
            Any_Found := True;
         end if;
      end loop;
      CuBit.UI.Editor.Cursors.Coalesce (Source_Cursors);
      if Any_Found then
         Reveal_Source_Cursor;
      else
         Set_Result ("no matching parenthesis");
      end if;
   end Jump_To_Matching_Paren;

   function Source_Position_At (Pixel_X, Pixel_Y : Natural)
     return CuBit.UI.Editor.Documents.Document_Position
   is
      Line_Height : constant Natural := CuBit.UI.Code_Text_Height + 2;
      Relative_Line : constant Natural :=
        (if Pixel_Y <= Source_Bounds.y + 5 then 0
         else (Pixel_Y - Source_Bounds.y - 5) / Line_Height);
      Line : Positive := CuBit.UI.Editor.Viewports.First_Line (Source_View);
      Column : Positive;
      Offset : constant Natural :=
        (if Pixel_X <= Source_Bounds.x + 6 then 0
         else Pixel_X - Source_Bounds.x - 6);
      Draw_X : Natural := 0;
      Width : Natural;
      Position : CuBit.UI.Editor.Documents.Document_Position;
      Text : constant String := CuBit.UI.Editor.Documents.Content (Source);
   begin
      Line := Positive'Min
        (Line + Relative_Line, CuBit.UI.Editor.Documents.Line_Count (Source));
      Column := Positive'Min
        (CuBit.UI.Editor.Viewports.First_Column (Source_View),
         CuBit.UI.Editor.Documents.Line_Length (Source, Line) + 1);
      for Candidate in Column ..
        CuBit.UI.Editor.Documents.Line_Length (Source, Line)
      loop
         Position := CuBit.UI.Editor.Documents.Line_Column_To_Position
           (Source, Line, Candidate);
         Width := CuBit.UI.Code_Text_Width (Text (Position .. Position));
         exit when Offset < Draw_X + (Width + 1) / 2;
         Draw_X := Draw_X + Width;
         Column := Candidate + 1;
      end loop;
      return CuBit.UI.Editor.Documents.Line_Column_To_Position
        (Source, Line, Column);
   end Source_Position_At;

   procedure Draw_Title_Controls is
      type Icon_Rows is array (Natural range 0 .. 8) of String (1 .. 9);
      --  Compact mask from CuBit's attributed Bluecurve window-icon atlas.
      Close_Icon : constant Icon_Rows :=
        [".........",
         "..#...#..",
         ".###.###.",
         "..#####..",
         "...###...",
         "..#####..",
         ".###.###.",
         "..#...#..",
         "........."];
      Minimize : constant CuBit.UI.Rect :=
        (x => Canvas.width - 60, y => 3, w => 18, h => 17);
      Maximize : constant CuBit.UI.Rect :=
        (x => Canvas.width - 40, y => 3, w => 18, h => 17);
      Close : constant CuBit.UI.Rect :=
        (x => Canvas.width - 20, y => 3, w => 18, h => 17);
   begin
      CuBit.UI.Draw_Button
        (Canvas, Minimize, Colors, CuBit.UI.Button_Normal, "");
      CuBit.UI.Fill_Rect
        (Canvas, (x => Minimize.x + 5, y => Minimize.y + 11,
                  w => 7, h => 2), Colors.text);
      CuBit.UI.Draw_Button
        (Canvas, Maximize, Colors, CuBit.UI.Button_Normal, "");
      CuBit.UI.Stroke_Rect
        (Canvas, (x => Maximize.x + 4, y => Maximize.y + 4,
                  w => 10, h => 9), Colors.text, Colors.text);
      CuBit.UI.Fill_Rect
        (Canvas, (x => Maximize.x + 5, y => Maximize.y + 5,
                  w => 8, h => 1), Colors.text);
      CuBit.UI.Draw_Button
        (Canvas, Close, Colors, CuBit.UI.Button_Normal, "");
      for Icon_Y in Close_Icon'Range loop
         for Icon_X in Close_Icon (Icon_Y)'Range loop
            if Close_Icon (Icon_Y) (Icon_X) = '#' then
               CuBit.UI.Set_Pixel
                 (Canvas, Close.x + 3 + Icon_X, Close.y + 4 + Icon_Y,
                  Colors.text);
            end if;
         end loop;
      end loop;
   end Draw_Title_Controls;

   function Hex_Digit (Value : Natural) return Character is
     (if Value < 10 then Character'Val (Character'Pos ('0') + Value)
      else Character'Val (Character'Pos ('A') + Value - 10));

   function Op_Byte (Op : CCL.VM.Op_Code) return String is
      Value : constant Natural := CCL.VM.Op_Code'Pos (Op);
   begin
      return String'(1 => Hex_Digit (Value / 16),
                     2 => Hex_Digit (Value mod 16));
   end Op_Byte;

   function Instruction_Text (Item : CCL.VM.Instruction) return String is
   begin
      case Item.Op is
         when CCL.VM.Push_Integer =>
            return "PUSH_INTEGER" & Integer_64'Image (Item.Immediate);
         when CCL.VM.Push_Boolean =>
            return "PUSH_BOOLEAN " &
              (if Item.Immediate = 0 then "false" else "true");
         when CCL.VM.Jump | CCL.VM.Jump_If_False =>
            return CCL.VM.Op_Code'Image (Item.Op) &
              CCL.VM.Instruction_Index'Image (Item.Target);
         when CCL.VM.Copy_Stack | CCL.VM.Switch_Variant =>
            return CCL.VM.Op_Code'Image (Item.Op) & Integer_64'Image (Item.Immediate);
         when CCL.VM.Make_Variant | CCL.VM.Equal_Variant =>
            return CCL.VM.Op_Code'Image (Item.Op) &
              " type" & Natural'Image (Natural (Item.Data_Type)) &
              (if Item.Op = CCL.VM.Make_Variant then
                 " alternative" & Natural'Image (Item.Alternative) else "");
         when CCL.VM.Initialize_Local | CCL.VM.Copy_Local |
              CCL.VM.Move_Local | CCL.VM.Drop_Local |
              CCL.VM.Borrow_Local_RO | CCL.VM.Return_Local_RO |
              CCL.VM.Borrow_Local_RW | CCL.VM.Return_Local_RW =>
            return CCL.VM.Op_Code'Image (Item.Op) &
              Natural'Image (Natural (Item.Local));
         when others =>
            return CCL.VM.Op_Code'Image (Item.Op);
      end case;
   end Instruction_Text;

   function Value_Text (Item : CCL.VM.Value) return String is
   begin
      case Item.Kind is
         when CCL.VM.Integer_Value =>
            return "int" & Integer_64'Image (Item.Integer);
         when CCL.VM.Boolean_Value =>
            return "bool " & (if Item.Boolean then "true" else "false");
         when CCL.VM.Variant_Value | CCL.VM.Object_Value | CCL.VM.Resource_Value |
              CCL.VM.Text_Value | CCL.VM.Character_Value | CCL.VM.List_Value |
              CCL.VM.Function_Value | CCL.VM.UInt64_Value =>
            return CCL.VM.Value_Image (Compiled_Artifact.Program.Data_Types, Item);
      end case;
   end Value_Text;

   function Natural_Text (Value : Natural) return String is
      Image : constant String := Natural'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Natural_Text;

   function Local_Name_Text
     (Local : CCL.Ownership.Binding_Id) return String
   is
      Identifier : constant CCL.Language.Name :=
        CCL.Debug_Maps.Local_Name (Compiled_Artifact.Debug, Local);
   begin
      if CCL.Debug_Maps.Has_Local_Name (Compiled_Artifact.Debug, Local) and then
        Identifier.Length > 0
      then
         return Identifier.Data (1 .. Identifier.Length);
      else
         return "L" & Natural_Text (Natural (Local));
      end if;
   end Local_Name_Text;

   function Ownership_Mode_Text
     (Mode : CCL.Ownership.Ownership_Mode) return String
   is
   begin
      case Mode is
         when CCL.Ownership.Unrestricted =>
            return "unrestricted";
         when CCL.Ownership.Move_Only =>
            return "move-only";
         when CCL.Ownership.Must_Handle =>
            return "must-handle";
      end case;
   end Ownership_Mode_Text;

   --  Whether each command can run now (as its toolbar button shows) and
   --  whether its setting is on.
   function Menu_Enabled (Item : Real_Menu_Command) return Boolean is
     (case Item is
         when Open_File | Save_File => CCL_Workspace.Supported,
         when Run_Bytecode => Has_Verified,
         when Pause_Program => VM_Has_State and then VM_Continuous and then not VM_Snapshot.Terminal,
         when Stop_Program =>
           (VM_Has_State and then not VM_Snapshot.Terminal) or else CCL.UI_Buttons.Visible (Live_Button),
         when Step_Into | Step_Over =>
           Has_Verified and then not VM_Continuous and then (not VM_Has_State or else not VM_Snapshot.Terminal),
         when others => True);
   function Menu_Checked (Item : Real_Menu_Command) return Boolean is
     (case Item is
         when Show_REPL => REPL_Visible,
         when Basic_Syntax => Source_Syntax = CCL.Language.Views.Basic,
         when Watch_Live => Watching,
         when others => False);

   function Build_Menus return Menus.Model is
      Result : Menus.Model;
   begin
      for M in Menu_Name loop
         Result.Menu_Count := Result.Menu_Count + 1;
         Result.Menus (Result.Menu_Count) := (Caption => MENU_TITLES (M), Mnemonic => MENU_MNEMONICS (M));
      end loop;
      for Item in Real_Menu_Command loop
         declare
            E : Menu_Entry renames MENU_ENTRIES (Item);
            Parent : constant Positive := Menu_Name'Pos (E.Parent) + 1;
         begin
            if E.Separated then
               Result.Item_Count := Result.Item_Count + 1;
               Result.Items (Result.Item_Count) := (Parent => Parent, Separator => True, others => <>);
            end if;
            Result.Item_Count := Result.Item_Count + 1;
            Result.Items (Result.Item_Count) :=
              (Parent => Parent, Caption => E.Caption, Hint => E.Hint, Mnemonic => E.Mnemonic,
               Command => Menu_Command'Pos (Item), Enabled => Menu_Enabled (Item),
               Checked => Menu_Checked (Item), Separator => False, Shade => CuBit.UI.Keycaps.Neutral);
         end;
      end loop;
      return Result;
   end Build_Menus;

   function Menu_Popup_Width return Positive is
     (Positive'Max (MENU_MINIMUM_WIDTH, Menus.Required_Width (Build_Menus)));

   --  Where the open menu's popup is (empty while none is open).
   function Menu_Popup return CuBit.UI.Rect is
     (Menus.Popup_Bounds (Menu, Build_Menus, Menu_Bar, (0, 0, Canvas.width, Canvas.height),
                          Menu_Popup_Width, MENU_ROW_HEIGHT));

   --  The bar and its popup over everything; its controls cover the whole
   --  window whatever this paint's clip.
   procedure Draw_Menus is
      Whole : CuBit.UI.Canvas := Canvas;
   begin
      CuBit.UI.Controls.Clear (Menu_Controls);
      Whole.inputClipEnabled := True;
      Whole.inputClip := (0, 0, Canvas.width, Canvas.height);
      Menus.Draw (Whole, Menu_Controls, Menu, Build_Menus, MENU_BASE, Menu_Bar, Colors,
                  Menu_Popup_Width, MENU_ROW_HEIGHT);
   end Draw_Menus;

   SHORTCUTS_TEXT : constant String :=
     "F5 run, F6 REPL, F7 watch, F8 Lisp/BASIC, Ctrl+O open, Ctrl+S save, Ctrl+C/X/V clipboard, F10 menus";
   ABOUT_TEXT : constant String :=
     "CCL Workbench: write, run, compile, verify and step CuBit Control Language";

   --  A chosen command: the event its shortcut sends (Inject, with Shift
   --  for Shift+F8), or No_Event when it ran here as its toolbar button.
   procedure Run_Menu_Command
     (Item : Real_Menu_Command; Inject : out Platform.Window_Event; Shift : out Boolean) is
   begin
      Shift := False;
      Inject := Platform.No_Event;
      case Item is
         when Open_File => Inject := Platform.Open_Source;
         when Save_File => Inject := Platform.Save_Source;
         when Close_Window => Inject := Platform.Close_Request;
         when Undo_Edit => Inject := Platform.Undo;
         when Redo_Edit => Inject := Platform.Redo;
         when Select_All_Text => Inject := Platform.Select_All;
         when Add_Next_Match => Inject := Platform.Add_Next_Occurrence;
         when Find_Text => Inject := Platform.Open_Find;
         when Find_Next_Match => Inject := Platform.Find_Next;
         when Matching_Paren => Inject := Platform.Match_Parenthesis;
         when Show_REPL => Inject := Platform.Toggle_REPL;
         when Basic_Syntax => Inject := Platform.Toggle_Syntax;
         when Format_Source =>
            Inject := Platform.Toggle_Syntax;
            Shift := True;
         when Run_Source_Command => Inject := Platform.Run_Source;
         when Watch_Live => Inject := Platform.Toggle_Watch;
         when Compile_Program => Compile_Source;
         when Compile_And_Run =>
            Compile_Source;
            if Has_Verified and VM_Has_State and CCL_Execution.Can_Replace then Start_Bytecode; end if;
         when Run_Bytecode => Start_Bytecode;
         when Pause_Program => Pause_Bytecode;
         when Stop_Program => Stop_Bytecode;
         when Step_Into => Step_Bytecode;
         when Step_Over => Step_Over_Bytecode;
         when Show_Shortcuts => Set_Result (SHORTCUTS_TEXT);
         when About_Workbench => Set_Result (ABOUT_TEXT);
      end case;
   end Run_Menu_Command;

   procedure Render is
      Execution_Content : CuBit.UI.Rect;
      Editor_Content : CuBit.UI.Rect;
      --  The source text below the header row (and the Find row).
      Source_Top : Natural;
      Workspace : constant CuBit.UI.Rect :=
        (x => WORKSPACE_MARGIN, y => WORKSPACE_TOP,
         w => (if Canvas.width > WORKSPACE_MARGIN * 2 then
                  Canvas.width - WORKSPACE_MARGIN * 2 else 0),
         h => (if Canvas.height > WORKSPACE_TOP + WORKSPACE_BOTTOM then
                  Canvas.height - WORKSPACE_TOP - WORKSPACE_BOTTOM else 0));
      Inspector_Bounds : CuBit.UI.Rect;
      Source_Pane_Bounds : CuBit.UI.Rect;
      Disassembly_Bounds : CuBit.UI.Rect;
      Cursor_State : CuBit.UI.Editor.Cursors.Cursor_State;
      Cursor_Visuals : CuBit.UI.Text_Cursor_States
        (1 .. CuBit.UI.Editor.Cursors.MAX_CURSORS) :=
          [others => (cursor => 1, selectionStart => 1, selectionEnd => 1)];
      Cursor_Count : constant Positive :=
        CuBit.UI.Editor.Cursors.Length (Source_Cursors);
      Visual_Count : Positive := Cursor_Count;
   begin
      CuBit.UI.State.Begin_Frame (Workbench_UI);
      CuBit.UI.Controls.Clear (Workbench_Controls);
      Build_Source_Styles (CuBit.UI.Editor.Documents.Content (Source));
      Inspector_Width := Natural'Max
        (MINIMUM_INSPECTOR_WIDTH,
         Natural'Min
           (Inspector_Width,
            Workspace.w - MINIMUM_SOURCE_WIDTH -
              MINIMUM_DISASSEMBLY_WIDTH - SPLITTER_WIDTH * 2));
      Disassembly_Width := Natural'Max
        (MINIMUM_DISASSEMBLY_WIDTH,
         Natural'Min
           (Disassembly_Width,
            Workspace.w - Inspector_Width - MINIMUM_SOURCE_WIDTH -
              SPLITTER_WIDTH * 2));
      declare
         Frame : CuBit.UI.Layout.Dock_Frame :=
           CuBit.UI.Layout.Begin_Dock (Workspace);
      begin
         Inspector_Bounds :=
           CuBit.UI.Layout.Dock_Left (Frame, Inspector_Width);
         Inspector_Splitter :=
           CuBit.UI.Layout.Dock_Left (Frame, SPLITTER_WIDTH);
         Disassembly_Bounds :=
           CuBit.UI.Layout.Dock_Right (Frame, Disassembly_Width);
         Disassembly_Splitter :=
           CuBit.UI.Layout.Dock_Right (Frame, SPLITTER_WIDTH);
         Source_Pane_Bounds := CuBit.UI.Layout.Fill (Frame);
      end;
      declare
         Frame : CuBit.UI.Layout.Dock_Frame :=
           CuBit.UI.Layout.Begin_Dock (Source_Pane_Bounds);
      begin
         Output_Area := CuBit.UI.Layout.Dock_Bottom
           (Frame, Natural'Max (110, Source_Pane_Bounds.h / 3));
         Source_Pane_Bounds := CuBit.UI.Layout.Fill (Frame);
         Frame := CuBit.UI.Layout.Begin_Dock (Output_Area);
         Icon_Bounds := CuBit.UI.Layout.Dock_Left (Frame, CCL_Icon_View.Width (Live_Icon));
         Output_Bounds := CuBit.UI.Layout.Fill (Frame);
      end;

      CuBit.UI.Fill_Rect
        (Canvas, (x => 0, y => 0, w => Canvas.width, h => Canvas.height),
         Colors.desktop);

      if CLIENT_TITLE_HEIGHT > 0 then
         CuBit.UI.Fill_Vertical_Gradient
           (Canvas, (x => 0, y => 0, w => Canvas.width, h => 22),
            Colors.activeTitleTop, Colors.activeTitleBottom);
         CuBit.UI.Draw_UI_Text_Transparent
           (Canvas, 6, 4, "CuBit CCL Workbench", Colors.selectionText);
         Draw_Title_Controls;
      end if;

      --  The menu bar is drawn over the content by Draw (Draw_Menus).

      CuBit.UI.Widgets.Toolbar
        (Canvas, (x => 0, y => CLIENT_TITLE_HEIGHT + MENU_BAR_HEIGHT,
                  w => Canvas.width, h => TOOLBAR_HEIGHT), Colors);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Open_Button_Bounds, Colors,
         CuBit.UI.Widgets.Open_Document, enabled => CCL_Workspace.Supported,
         pressed => Open_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Save_Button_Bounds, Colors,
         CuBit.UI.Widgets.Save_Document, enabled => CCL_Workspace.Supported,
         pressed => Save_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Separator
        (Canvas, (x => FILE_SEPARATOR_X, y => TOOL_TOP,
                  w => SEPARATOR_WIDTH, h => TOOL_SIZE), Colors);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Compile_Button_Bounds, Colors,
         CuBit.UI.Widgets.Compile_Program,
         pressed => Compile_Button_Pressed);
      Run_Button_Bounds :=
        (x => RUN_X, y => TOOL_TOP, w => TOOL_SIZE, h => TOOL_SIZE);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Run_Button_Bounds, Colors, CuBit.UI.Widgets.Interpret_Source,
         pressed => Run_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, VM_Run_Button_Bounds, Colors, CuBit.UI.Widgets.Run_Program,
         enabled => Has_Verified, pressed => VM_Run_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Pause_Button_Bounds, Colors,
         CuBit.UI.Widgets.Pause_Program,
         enabled => VM_Has_State and then VM_Continuous and then
           not VM_Snapshot.Terminal,
         pressed => Pause_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Stop_Button_Bounds, Colors,
         CuBit.UI.Widgets.Stop_Program,
         enabled => (VM_Has_State and then not VM_Snapshot.Terminal) or else CCL.UI_Buttons.Visible (Live_Button),
         pressed => Stop_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Separator
        (Canvas, (x => RUN_SEPARATOR_X, y => TOOL_TOP,
                  w => SEPARATOR_WIDTH, h => TOOL_SIZE), Colors);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Step_Into_Button_Bounds, Colors,
         CuBit.UI.Widgets.Step_Into,
         enabled => Has_Verified and then not VM_Continuous and then
           (not VM_Has_State or else not VM_Snapshot.Terminal),
         pressed => Step_Into_Button_Pressed);
      CuBit.UI.Widgets.Toolbar_Button
        (Canvas, Step_Over_Button_Bounds, Colors,
         CuBit.UI.Widgets.Step_Over,
         enabled => Has_Verified and then not VM_Continuous and then
           (not VM_Has_State or else not VM_Snapshot.Terminal),
         pressed => Step_Over_Button_Pressed);

      CuBit.UI.Draw_Button
        (Canvas, Watch_Button_Bounds, Colors,
         (if Watch_Button_Pressed then CuBit.UI.Button_Pressed else CuBit.UI.Button_Normal),
         (if Watching then "Unwatch" else "Watch"));
      Render_Live_Label;
      Render_Handler_Button;

      CuBit.UI.Widgets.Group_Box
        (Canvas, Inspector_Bounds, Colors,
         (if REPL_Visible then "Source execution" else "Execution"), Execution_Content, 8);
      declare
         Execution_Canvas : constant CuBit.UI.Canvas :=
           CuBit.UI.With_Clip (Canvas, Execution_Content);
         Status_Text : constant String :=
           (if VM_Continuous then "running"
            elsif Breakpoint_Paused then "breakpoint"
            elsif VM_Has_Run then
               CCL.Diagnostics.Message (Last_VM_Outcome.Status)
            elsif Has_Run then
               CCL.Diagnostics.Message (Last_Outcome.Status)
            elsif Has_Verified then "compiled + verified"
            elsif Has_Compiled then "compiled; verification failed"
            else "not run");
         Fuel_Text : constant String :=
           (if VM_Has_Run then
               Unsigned_32'Image (Last_VM_Outcome.Fuel_Remaining)
            elsif Has_Run then Natural'Image (Last_Outcome.Fuel_Remaining)
            else "n/a");
         Location_Text : constant String :=
           (if Diagnostic_Line > 0 then
               Natural'Image (Diagnostic_Line) & ":" &
               Natural'Image (Diagnostic_Column)
            elsif VM_Has_State then
               "PC" & Natural'Image (Natural (VM_Snapshot.Instruction))
            else "n/a");
         INFO_LINE_STEP : constant Natural := CuBit.UI.UI_Text_Height + 2;
         STATUS_TOP_OFFSET : constant Natural := 0;
         RESULT_TOP_OFFSET : constant Natural :=
           STATUS_TOP_OFFSET + INFO_LINE_STEP;
         FUEL_TOP_OFFSET : constant Natural :=
           RESULT_TOP_OFFSET + INFO_LINE_STEP;
         DIVIDER_TOP_OFFSET : constant Natural :=
           FUEL_TOP_OFFSET + CuBit.UI.UI_Text_Height + 3;
         STACK_HEADING_TOP_OFFSET : constant Natural :=
           DIVIDER_TOP_OFFSET + 7;
         STACK_FIRST_TOP_OFFSET : constant Natural :=
           STACK_HEADING_TOP_OFFSET + CuBit.UI.UI_Text_Height + 2;
         STACK_LINE_STEP : constant Natural := CuBit.UI.UI_Text_Height;
         MAX_VISIBLE_STACK_VALUES : constant Natural := 2;
         LOCALS_LABEL_TOP_OFFSET : constant Natural :=
           STACK_FIRST_TOP_OFFSET + MAX_VISIBLE_STACK_VALUES * STACK_LINE_STEP + M.Line_Height;
         LOCALS_ROW_HEIGHT : constant Natural := 2 * M.Line_Height + M.Space_XS;
         LOCALS_TOP_OFFSET : constant Natural := LOCALS_LABEL_TOP_OFFSET + M.Line_Height + 1;
         CATALOG_TEXT_HEIGHT : constant Natural := M.Line_Height + 1;
         CATALOG_TABLE_GAP : constant Natural := 6;
         Catalog_Y : constant Natural :=
           Execution_Content.y + Execution_Content.h - CATALOG_TEXT_HEIGHT;
      begin
         Locals_Table :=
           (x => Execution_Content.x,
            y => Execution_Content.y + LOCALS_TOP_OFFSET,
            w => Execution_Content.w,
            h => (if Execution_Content.h >
                     LOCALS_TOP_OFFSET + CATALOG_TEXT_HEIGHT +
                       CATALOG_TABLE_GAP
                  then Execution_Content.h - LOCALS_TOP_OFFSET -
                    CATALOG_TEXT_HEIGHT - CATALOG_TABLE_GAP
                  else 0));
         Locals_Table_Regions := CuBit.UI.Layout_Table (Locals_Table);
         if Locals_Table_Regions.Header.w >=
           MINIMUM_TABLE_COLUMN_WIDTH * 2 +
             MINIMUM_OWNERSHIP_COLUMN_WIDTH
         then
            Locals_Columns.First_Width := Natural'Max
              (MINIMUM_TABLE_COLUMN_WIDTH,
               Natural'Min
                 (Locals_Columns.First_Width,
                  Locals_Table_Regions.Header.w -
                    MINIMUM_TABLE_COLUMN_WIDTH -
                    MINIMUM_OWNERSHIP_COLUMN_WIDTH));
            Locals_Columns.Second_Width := Natural'Max
              (MINIMUM_TABLE_COLUMN_WIDTH,
               Natural'Min
                 (Locals_Columns.Second_Width,
                  Locals_Table_Regions.Header.w -
                    Locals_Columns.First_Width -
                    MINIMUM_OWNERSHIP_COLUMN_WIDTH));
            First_Local_Column_Divider :=
              (x => Locals_Table_Regions.Header.x +
                    Locals_Columns.First_Width - 3,
               y => Locals_Table_Regions.Header.y, w => 6,
               h => CuBit.UI.Table_Header_Height);
            Second_Local_Column_Divider :=
              (x => Locals_Table_Regions.Header.x +
                    Locals_Columns.First_Width +
                    Locals_Columns.Second_Width - 3,
               y => Locals_Table_Regions.Header.y, w => 6,
               h => CuBit.UI.Table_Header_Height);
         else
            First_Local_Column_Divider := (others => 0);
            Second_Local_Column_Divider := (others => 0);
         end if;

         CuBit.UI.Draw_UI_Text
           (Execution_Canvas, Execution_Content.x,
            Execution_Content.y + STATUS_TOP_OFFSET,
            "Status: " & Status_Text, Colors.text, Colors.face);
         CuBit.UI.Draw_UI_Text
           (Execution_Canvas, Execution_Content.x,
            Execution_Content.y + RESULT_TOP_OFFSET,
            "Result: " & Result_Text (1 .. Result_Last),
            Colors.text, Colors.face);
         CuBit.UI.Draw_UI_Text
           (Execution_Canvas, Execution_Content.x,
            Execution_Content.y + FUEL_TOP_OFFSET,
            "Fuel: " & Fuel_Text & "   " & Location_Text,
            Colors.text, Colors.face);
         CuBit.UI.Fill_Rect
           (Execution_Canvas,
            (x => Execution_Content.x,
             y => Execution_Content.y + DIVIDER_TOP_OFFSET,
             w => Execution_Content.w, h => 1),
            Colors.shadow);
         CuBit.UI.Draw_UI_Text
           (Execution_Canvas, Execution_Content.x,
            Execution_Content.y + STACK_HEADING_TOP_OFFSET,
            "Operand stack (top first)", Colors.text, Colors.face);

         if Has_VM_Inspection and then VM_Inspection.Stack_Length > 0 then
            declare
               Visible : constant Natural := Natural'Min
                 (Natural (VM_Inspection.Stack_Length),
                  MAX_VISIBLE_STACK_VALUES);
            begin
               for Position in 0 .. Visible - 1 loop
                  CuBit.UI.Draw_UI_Text
                    (Execution_Canvas, Execution_Content.x + 5,
                     Execution_Content.y + STACK_FIRST_TOP_OFFSET +
                       Position * STACK_LINE_STEP,
                     Natural'Image (Position) & ": " &
                       Value_Text
                         (VM_Inspection.Stack
                            (CCL.VM.Stack_Index (Position))),
                     Colors.text, Colors.face);
               end loop;
               if Natural (VM_Inspection.Stack_Length) > Visible then
                  CuBit.UI.Draw_UI_Text
                    (Execution_Canvas, Execution_Content.x + 5,
                     Execution_Content.y + STACK_FIRST_TOP_OFFSET +
                       Visible * STACK_LINE_STEP,
                     "+" & Natural'Image
                       (Natural (VM_Inspection.Stack_Length) - Visible) &
                       " more",
                     Colors.muted, Colors.face);
               end if;
            end;
         else
            CuBit.UI.Draw_UI_Text
              (Execution_Canvas, Execution_Content.x + 5,
               Execution_Content.y + STACK_FIRST_TOP_OFFSET,
               "(empty)", Colors.muted, Colors.face);
         end if;

         CuBit.UI.Draw_UI_Text
           (Execution_Canvas, Execution_Content.x,
            Execution_Content.y + LOCALS_LABEL_TOP_OFFSET,
            "Locals", Colors.text, Colors.face);
         CuBit.UI.Draw_Table_Viewport
           (Execution_Canvas, Locals_Table, Colors);
         CuBit.UI.Draw_Table_Header
           (Execution_Canvas, Locals_Table_Regions.Header,
            Colors, "Local", "Value", "Ownership", Locals_Columns);
         if Has_VM_Inspection and then Natural (VM_Inspection.Locals_Length) > 0 and then
           Locals_Table_Regions.Rows.h > 0
         then
            declare
               Visible : constant Natural := Natural'Min
                 (Natural (VM_Inspection.Locals_Length),
                  Locals_Table_Regions.Rows.h / LOCALS_ROW_HEIGHT);
               Local : CCL.Ownership.Binding_Id;
            begin
               if Visible > 0 then
                  for Position in 0 .. Visible - 1 loop
                     Local := CCL.Ownership.Binding_Id (Position);
                     CuBit.UI.Draw_Table_Row
                       (Execution_Canvas,
                        (x => Locals_Table_Regions.Rows.x,
                         y => Locals_Table_Regions.Rows.y +
                           Position * LOCALS_ROW_HEIGHT,
                         w => Locals_Table_Regions.Rows.w,
                         h => LOCALS_ROW_HEIGHT),
                        Colors, selected => False, hot => False,
                        c1 => Local_Name_Text (Local),
                        c2 => Value_Text
                          (VM_Inspection.Locals (Local).Value),
                        c3 => CCL.Ownership.Binding_State'Image
                          (VM_Inspection.Locals (Local).Ownership_State),
                        layout => Locals_Columns,
                        textStyle => CuBit.UI.Table_Code_Text,
                        detail3 => Ownership_Mode_Text
                          (VM_Inspection.Locals (Local).Mode));
                  end loop;
               else
                  CuBit.UI.Draw_UI_Text
                    (Execution_Canvas, Locals_Table_Regions.Rows.x + 6,
                     Locals_Table_Regions.Rows.y + 3,
                     "resize to inspect locals", Colors.muted, Colors.field);
               end if;
            end;
         else
            CuBit.UI.Draw_UI_Text
              (Execution_Canvas, Locals_Table_Regions.Rows.x + 6,
               Locals_Table_Regions.Rows.y + 3,
               "(none)", Colors.muted, Colors.field);
         end if;

         CuBit.UI.Fill_Rect
           (Execution_Canvas,
            (x => Execution_Content.x,
             y => (if Catalog_Y > 7 then Catalog_Y - 7 else Catalog_Y),
             w => Execution_Content.w, h => 1),
            Colors.shadow);
         CuBit.UI.Draw_UI_Text
           (Execution_Canvas, Execution_Content.x,
            Catalog_Y,
            "Catalog:" & Natural'Image
              (Natural (CCL.Catalog.Length (Visible_Interfaces))) &
              " visible /" & Natural'Image
              (Natural (CCL.Catalog.Length (Granted_Interfaces))) &
              " granted",
            Colors.text, Colors.face);
      end;

      CuBit.UI.Widgets.Group_Box
        (Canvas, Source_Pane_Bounds, Colors,
         (if REPL_Visible then "REPL" else "Source"), Editor_Content, 8);
      REPL_Toggle := (Editor_Content.x + Editor_Content.w - TOGGLE_WIDTH,
        Editor_Content.y, TOGGLE_WIDTH, HEADER_ROW);
      REPL_Bounds := (Editor_Content.x, Editor_Content.y + HEADER_ROW + HEADER_GAP,
        Editor_Content.w, (if Editor_Content.h > HEADER_ROW + HEADER_GAP
                           then Editor_Content.h - HEADER_ROW - HEADER_GAP else 0));
      CuBit.UI.Draw_Button (Canvas, REPL_Toggle, Colors,
        (if REPL_Toggle_Pressed then CuBit.UI.Button_Pressed else CuBit.UI.Button_Normal),
        (if REPL_Visible then "Source [F6]" else "REPL [F6]"));
      Syntax_Toggle := (Editor_Content.x + Editor_Content.w - 2 * TOGGLE_WIDTH - M.Space_S,
        Editor_Content.y, TOGGLE_WIDTH, HEADER_ROW);
      if not REPL_Visible then
         CuBit.UI.Draw_Button (Canvas, Syntax_Toggle, Colors,
           (if Syntax_Toggle_Pressed then CuBit.UI.Button_Pressed else CuBit.UI.Button_Normal),
           (if Source_Syntax = CCL.Language.Views.Lisp then "Lisp [F8]" else "BASIC [F8]"));
      end if;
      if REPL_Visible then
         CuBit.UI.Widgets.Label (Canvas,
           (Editor_Content.x, Editor_Content.y, Editor_Content.w - TOGGLE_WIDTH - M.Space_M, HEADER_ROW), Colors,
           "CCL session - Lisp or BASIC");
         CCL_REPL_View.Draw (REPL, Canvas, REPL_Bounds, Colors);
      else
      CuBit.UI.Draw_UI_Text_Fitted
        (Canvas, (Editor_Content.x, Editor_Content.y, Editor_Content.w - 2 * TOGGLE_WIDTH - M.Space_L,
                  HEADER_ROW),
         Editor_Content.x, Editor_Content.y + (HEADER_ROW - M.Line_Height) / 2,
         (if Current_Filename.Length = 0 then "untitled.ccl"
          else CuBit.File_Selection.Value (Current_Filename)) &
           "  |  F5 interpret  |  Compile for VM",
         Colors.muted, Colors.face);
      if Find_Active then
         CuBit.UI.Draw_UI_Text
           (Canvas, Editor_Content.x, Editor_Content.y + HEADER_ROW - 1 + (HEADER_ROW - M.Line_Height) / 2,
            "Find:", Colors.text, Colors.face);
         CuBit.UI.Draw_Text_Edit_Field
           (Canvas,
            (x => Editor_Content.x + FIND_LABEL_WIDTH, y => Editor_Content.y + HEADER_ROW - 1,
             w => (if Editor_Content.w > FIND_LABEL_WIDTH + 6 then
                      Editor_Content.w - FIND_LABEL_WIDTH - 6 else 1),
             h => HEADER_ROW),
            Colors, CuBit.UI.Editor.Content (Find_Query),
            cursor => CuBit.UI.Editor.Cursor (Find_Query) - 1,
            selectionStart =>
              CuBit.UI.Editor.Selection_First (Find_Query) - 1,
            selectionEnd => CuBit.UI.Editor.Selection_Last (Find_Query) - 1,
            focused => True, hot => False);
      end if;
      Source_Top := (if Find_Active then 2 * HEADER_ROW + 2 else HEADER_ROW + 2);
      Source_Bounds :=
        (x => Editor_Content.x,
         y => Editor_Content.y + Source_Top,
         w => Editor_Content.w - 18,
         h =>
           (if Editor_Content.h > Source_Top + SCROLLBAR_ROOM then
               Editor_Content.h - Source_Top - SCROLLBAR_ROOM
            else 1));
      declare
         Line_Height : constant Positive := CuBit.UI.Code_Text_Height + 2;
         Column_Width : constant Positive :=
           Positive'Max (1, CuBit.UI.Code_Text_Width ("M"));
         Usable_Height : constant Natural :=
           (if Source_Bounds.h > 6 then Source_Bounds.h - 6 else 1);
         Usable_Width : constant Natural :=
           (if Source_Bounds.w > 12 then Source_Bounds.w - 12 else 1);
         Visible_Lines : constant Positive :=
           Positive'Max (1, Usable_Height / Line_Height);
         Visible_Columns : constant Positive :=
           Positive'Max (1, Usable_Width / Column_Width);
      begin
         CuBit.UI.Editor.Viewports.Set_Line_Capacity
           (Source_View, Visible_Lines,
            CuBit.UI.Editor.Documents.Line_Count (Source));
         CuBit.UI.Editor.Viewports.Set_Column_Capacity
           (Source_View, Visible_Columns, Maximum_Source_Columns);
      end;
      Source_Scrollbar :=
        (x => Source_Bounds.x + Source_Bounds.w + 2,
         y => Source_Bounds.y, w => 16, h => Source_Bounds.h);
      Source_Horizontal_Scrollbar :=
        (x => Source_Bounds.x,
         y => Source_Bounds.y + Source_Bounds.h + 2,
         w => Source_Bounds.w, h => 16);
      declare
         First_Line : constant Positive :=
           CuBit.UI.Editor.Viewports.First_Line (Source_View);
         First_Column : constant Positive :=
           CuBit.UI.Editor.Viewports.First_Column (Source_View);
         Line_Value : Natural := First_Line;
         Column_Value : Natural := First_Column;
         Vertical_Result, Horizontal_Result : CuBit.UI.Widget_Result;
      begin
         CuBit.UI.Widgets.Vertical_Scrollbar
           (Canvas, Workbench_UI, Workbench_Controls,
            CONTROL_SOURCE_VERTICAL_SCROLLBAR, Source_Scrollbar,
            Source_Scrollbar, Colors, 1,
            CuBit.UI.Editor.Documents.Line_Count (Source), Line_Value,
            Vertical_Result,
            pageSize =>
              CuBit.UI.Editor.Viewports.Line_Capacity (Source_View));
         CuBit.UI.Widgets.Horizontal_Scrollbar
           (Canvas, Workbench_UI, Workbench_Controls,
            CONTROL_SOURCE_HORIZONTAL_SCROLLBAR,
            Source_Horizontal_Scrollbar, Source_Horizontal_Scrollbar,
            Colors, 1, Maximum_Source_Columns, Column_Value,
            Horizontal_Result,
            pageSize =>
              CuBit.UI.Editor.Viewports.Column_Capacity (Source_View));
         if Line_Value /= First_Line then
            CuBit.UI.Editor.Viewports.Scroll_Lines
              (Source_View, Integer (Line_Value) - Integer (First_Line),
               CuBit.UI.Editor.Documents.Line_Count (Source));
         end if;
         if Column_Value /= First_Column then
            CuBit.UI.Editor.Viewports.Scroll_Columns
              (Source_View, Integer (Column_Value) - Integer (First_Column),
               Maximum_Source_Columns);
         end if;
         pragma Unreferenced (Vertical_Result, Horizontal_Result);
      end;
      for Index in 1 .. Cursor_Count loop
         Cursor_State :=
           CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
         Cursor_Visuals (Index) :=
           (cursor => Cursor_State.Position,
            selectionStart => Positive'Min
              (Cursor_State.Position, Cursor_State.Anchor),
            selectionEnd => Positive'Max
              (Cursor_State.Position, Cursor_State.Anchor));
      end loop;
      if Has_Active_Debug_Entry and then
        Visual_Count < CuBit.UI.Editor.Cursors.MAX_CURSORS and then
        Debug_Source_First > 0 and then
        Debug_Source_End > Debug_Source_First
      then
         declare
            Debug_First : constant
              CuBit.UI.Editor.Documents.Document_Position :=
                CuBit.UI.Editor.Documents.Document_Position'Min
                  (Debug_Source_First,
                   CuBit.UI.Editor.Documents.Length (Source) + 1);
            Debug_End : constant
              CuBit.UI.Editor.Documents.Document_Position :=
                CuBit.UI.Editor.Documents.Document_Position'Min
                  (Debug_Source_End,
                   CuBit.UI.Editor.Documents.Length (Source) + 1);
         begin
            if Debug_End > Debug_First then
               Visual_Count := Visual_Count + 1;
               Cursor_Visuals (Visual_Count) :=
                 (cursor => Debug_First,
                  selectionStart => Debug_First,
                  selectionEnd => Debug_End);
            end if;
         end;
      end if;
      if Source_Style_Count > 0 then
         CuBit.UI.Draw_Multiline_Text_Edit_Multiple_Styled
           (CuBit.UI.With_Clip (Canvas, Source_Bounds), Source_Bounds, Colors,
            CuBit.UI.Editor.Documents.Content (Source),
            CuBit.UI.Editor.Viewports.First_Line (Source_View),
            CuBit.UI.Editor.Viewports.Line_Capacity (Source_View),
            Cursor_Visuals (1 .. Visual_Count),
            Source_Styles (1 .. Source_Style_Count),
            focused => not Find_Active, hot => False,
            firstColumn =>
              CuBit.UI.Editor.Viewports.First_Column (Source_View));
      else
         CuBit.UI.Draw_Multiline_Text_Edit_Multiple
           (CuBit.UI.With_Clip (Canvas, Source_Bounds), Source_Bounds, Colors,
            CuBit.UI.Editor.Documents.Content (Source),
            CuBit.UI.Editor.Viewports.First_Line (Source_View),
            CuBit.UI.Editor.Viewports.Line_Capacity (Source_View),
            Cursor_Visuals (1 .. Visual_Count),
            focused => not Find_Active, hot => False,
            firstColumn =>
              CuBit.UI.Editor.Viewports.First_Column (Source_View));
      end if;
      end if; -- Source editor / REPL share this pane, not their mutable state.
      CuBit.UI.Widgets.Group_Box
        (Canvas, Disassembly_Bounds, Colors,
         "Disassembly", Bytecode_Content, 8);
      CuBit.UI.Draw_Table_Viewport
        (Canvas,
         (x => Bytecode_Content.x, y => Bytecode_Content.y,
          w => Bytecode_Content.w,
          h => (if Bytecode_Content.h > VERIFIER_ROW then
                   Bytecode_Content.h - VERIFIER_ROW else Bytecode_Content.h)),
         Colors);
      Bytecode_Table := CuBit.UI.Layout_Table
        ((x => Bytecode_Content.x, y => Bytecode_Content.y,
          w => Bytecode_Content.w,
          h => (if Bytecode_Content.h > VERIFIER_ROW then
                   Bytecode_Content.h - VERIFIER_ROW else Bytecode_Content.h)));
      Bytecode_Columns.First_Width := Natural'Max
        (MINIMUM_TABLE_COLUMN_WIDTH,
         Natural'Min
           (Bytecode_Columns.First_Width,
            Bytecode_Table.Header.w - MINIMUM_TABLE_COLUMN_WIDTH -
              MINIMUM_INSTRUCTION_COLUMN_WIDTH));
      Bytecode_Columns.Second_Width := Natural'Max
        (MINIMUM_TABLE_COLUMN_WIDTH,
         Natural'Min
           (Bytecode_Columns.Second_Width,
            Bytecode_Table.Header.w - Bytecode_Columns.First_Width -
              MINIMUM_INSTRUCTION_COLUMN_WIDTH));
      First_Column_Divider :=
        (x => Bytecode_Table.Header.x + Bytecode_Columns.First_Width - 3,
         y => Bytecode_Table.Header.y, w => 6,
         h => CuBit.UI.Table_Header_Height);
      Second_Column_Divider :=
        (x => Bytecode_Table.Header.x + Bytecode_Columns.First_Width +
           Bytecode_Columns.Second_Width - 3,
         y => Bytecode_Table.Header.y, w => 6,
         h => CuBit.UI.Table_Header_Height);
      CuBit.UI.Draw_Table_Header
        (Canvas, Bytecode_Table.Header,
         Colors, "PC", "Bytes", "Instruction", BYTECODE_COLUMNS);
      if Has_Compiled then
         declare
            Row_Height : constant Positive := BYTECODE_ROW_HEIGHT;
            Maximum_Rows : constant Natural :=
              Bytecode_Table.Rows.h / Row_Height;
            Rows : constant Natural := Natural'Min
              (Natural (Compiled_Artifact.Program.Length), Maximum_Rows);
            Item : CCL.VM.Instruction;
            PC   : CCL.VM.Instruction_Index;
            Row_Y : Natural;
            Listing_Clip : constant CuBit.UI.Canvas := CuBit.UI.With_Clip
              (Canvas, Bytecode_Table.Rows);
         begin
            if Rows > 0 then
               for Row in 0 .. Rows - 1 loop
                  PC := CCL.VM.Instruction_Index (Row);
                  Item := Compiled_Artifact.Program.Code (PC);
                  Row_Y := Bytecode_Table.Rows.y + Row * Row_Height;
                  CuBit.UI.Draw_Table_Row
                    (Listing_Clip,
                     (x => Bytecode_Table.Rows.x, y => Row_Y,
                      w => Bytecode_Table.Rows.w,
                      h => Row_Height),
                     Colors,
                     selected => VM_Has_State and then
                       VM_Snapshot.Instruction = PC,
                     hot => False,
                     c1 =>
                       ((if Breakpoints (PC) then "*" else " ") &
                        Natural'Image (Row)),
                     c2 => Op_Byte (Item.Op),
                     c3 => Instruction_Text (Item),
                     layout => BYTECODE_COLUMNS,
                     textStyle => CuBit.UI.Table_Code_Text);
               end loop;
            end if;
            CuBit.UI.Draw_UI_Text_Fitted
              (Canvas,
               (x => Bytecode_Content.x,
                y => Bytecode_Content.y + Bytecode_Content.h - M.Line_Height - 3,
                w => Bytecode_Content.w, h => M.Line_Height + 1),
               Bytecode_Content.x,
               Bytecode_Content.y + Bytecode_Content.h - M.Line_Height - 3,
               (if Has_Verified then "VM verifier: VALID"
                else "VM verifier: REJECTED"),
               (if Has_Verified then Colors.text else Colors.muted),
               Colors.face);
         end;
      else
         CuBit.UI.Draw_UI_Text_Fitted
           (Canvas,
            (x => Bytecode_Content.x, y => Bytecode_Content.y + NOTE_TOP,
             w => Bytecode_Content.w, h => 2 * M.Line_Height + 2),
            Bytecode_Content.x + 7, Bytecode_Content.y + NOTE_TOP,
            "No CCLB artifact", Colors.text, Colors.field);
         CuBit.UI.Draw_UI_Text_Fitted
           (Canvas,
            (x => Bytecode_Content.x, y => Bytecode_Content.y + NOTE_TOP + M.Line_Height + 3,
             w => Bytecode_Content.w, h => 2 * M.Line_Height + 2),
            Bytecode_Content.x + 7, Bytecode_Content.y + NOTE_TOP + M.Line_Height + 3,
            "Compile to show the bytecode a run uses",
            Colors.muted, Colors.field);
      end if;

      CuBit.UI.Draw_Vertical_Splitter
        (Canvas, Inspector_Splitter, Colors,
         hot => Pointer_Known and then
           CuBit.UI.Point_In_Rect
             (Pointer_X, Pointer_Y, Inspector_Splitter),
         active => Active_Resize = Inspector_Pane);
      CuBit.UI.Draw_Vertical_Splitter
        (Canvas, Disassembly_Splitter, Colors,
         hot => Pointer_Known and then
           CuBit.UI.Point_In_Rect
             (Pointer_X, Pointer_Y, Disassembly_Splitter),
         active => Active_Resize = Disassembly_Pane);

      CuBit.UI.Draw_Status_Bar
        (Canvas,
         (x => 0, y => Canvas.height - STATUS_HEIGHT, w => Canvas.width, h => STATUS_HEIGHT), Colors,
         Toolbar_Hint, "");
      CuBit.UI.Fill_Rect (Canvas, Icon_Bounds, Colors.face);
      CCL_Icon_View.Draw (Live_Icon, Canvas, Icon_Bounds, Colors);
      Render_Output;
      if Help.Visible (Live_Help) then
         --  A tooltip repaint may cover only the tip, outside its button.
         --  Keep the input geometry stable across partial paints, as for menus.
         declare
            Whole : CuBit.UI.Canvas := Canvas;
         begin
            Whole.inputClipEnabled := True;
            Whole.inputClip := (0, 0, Canvas.width, Canvas.height);
            CuBit.UI.Context_Help.Button
              (Whole, Workbench_UI, Workbench_Controls, Tips, Help_Dialog, Help_Art,
               Help_ID, Help_Bounds, Colors, Help.Text (Live_Help), Activate => Activate_Help);
         end;
      end if;
      Activate_Help := False;
      Help.Painted (Live_Help);
      CuBit.UI.State.Finish_Frame (Workbench_UI);
      CuBit.UI.File_Dialogs.Draw (Canvas, File_Dialog, Colors);
      Dialog_Background_Dirty := False;
   end Render;


procedure Run is
begin
   CCL_Log_IO.Announce ("ccl-workbench: started");
   CCL_Desktop_Platform.Activate (Name => "ccl-workbench", Title => "CCL Workbench");
   Initialize_Visible_Interfaces;
   CCL_REPL_View.Initialize (REPL, Visible_Interfaces);
   declare
      Source_Result : CuBit.UI.Editor.Documents.Edit_Result;
      Find_Accepted : Boolean;
   begin
      CuBit.UI.Editor.Documents.Initialize
         (Source,
         "# Strings are immutable and indexes start at one." & ASCII.LF &
         "# Watch takes a snapshot; stop and restart to apply edits." & ASCII.LF &
         "(let ((elapsed-ms (clock.monotonic-ms)))" & ASCII.LF &
         "  (let ((label ""uptime""))" & ASCII.LF &
         "    (let ((initial (at label 1)))" & ASCII.LF &
         "      (let ((hours (/ elapsed-ms 3600000)))" & ASCII.LF &
         "        (let ((minutes (/ (mod elapsed-ms 3600000) 60000)))" &
           ASCII.LF &
         "          (let ((seconds (/ (mod elapsed-ms 60000) 1000)))" &
           ASCII.LF &
         "            (concat" & ASCII.LF &
         "              (if (= (length (to-string hours)) 1)" & ASCII.LF &
         "                  (concat ""0"" (to-string hours)) " &
           "(to-string hours))" & ASCII.LF &
         "              (concat "":""" & ASCII.LF &
         "                (concat" & ASCII.LF &
         "                  (if (= (length (to-string minutes)) 1)" &
           ASCII.LF &
         "                      (concat ""0"" (to-string minutes)) " &
           "(to-string minutes))" & ASCII.LF &
         "                  (concat "":""" & ASCII.LF &
         "                    (if (= (length (to-string seconds)) 1)" &
           ASCII.LF &
         "                        (concat ""0"" (to-string seconds))" &
           ASCII.LF &
         "                        (to-string seconds))))))))))))" &
           ASCII.LF,
         Source_Result);
      if Source_Result /= CuBit.UI.Editor.Documents.Applied then
         raise Program_Error;
      end if;
      CuBit.UI.Editor.Cursors.Initialize (Source_Cursors, 1);
      Source_Histories.Initialize (Source_History);
      CuBit.UI.Editor.Viewports.Initialize (Source_View, 15);
      Saved_Length := CuBit.UI.Editor.Documents.Length (Source);
      Saved_Source (1 .. Saved_Length) := CuBit.UI.Editor.Documents.Content (Source);
      CuBit.UI.Editor.Initialize (Find_Query, "", Find_Accepted);
      if not Find_Accepted then
         raise Program_Error;
      end if;
   end;
   Result_Text (1 .. Result_Last) := "ready";
   declare
      Handle : constant System.Address :=
        CCL_Window.Open (Integer_32 (WIDTH), Integer_32 (HEIGHT));
      Kind : Integer_32 := 0;
      Polled : Platform.Window_Event := Platform.No_Event;
      Code : Unsigned_32 := 0;
      Modifiers : Unsigned_32 := 0;
      Mouse_X : Integer_32 := 0;
      Mouse_Y : Integer_32 := 0;
      Surface_Width : aliased Integer_32 := Integer_32 (WIDTH);
      Surface_Height : aliased Integer_32 := Integer_32 (HEIGHT);
      Running : Boolean := Handle /= System.Null_Address;
      Dragging : Boolean := False;
      type Scrollbar_Axis is
        (No_Scrollbar, Vertical_Scrollbar, Horizontal_Scrollbar);
      Active_Source_Scrollbar : Scrollbar_Axis := No_Scrollbar;
      Next_Scrollbar_Repeat : Interfaces.Unsigned_64 := 0;
      Last_Pointer_Cursor : Integer_32 := -1;
      SCROLL_REPEAT_DELAY : constant Interfaces.Unsigned_64 := 350;
      SCROLL_REPEAT_INTERVAL : constant Interfaces.Unsigned_64 := 60;
      Needs_Render : Boolean := True;
      Needs_Pointer_Feedback : Boolean := False;
      Previous_Hover : Hover_Target := Hover_None;
      --  What tooltips showed, moved or hid since the last paint.
      Tip_Repair : CuBit.UI.Rect := (others => 0);
      procedure Note_Tip (Damage : CuBit.UI.Rect) is
      begin
         if CuBit.UI.Is_Empty (Tip_Repair) then
            Tip_Repair := Damage;
         elsif not CuBit.UI.Is_Empty (Damage) then
            Tip_Repair := CuBit.UI.Union_Rect (Tip_Repair, Damage);
         end if;
      end Note_Tip;
      REPL_Only_Render : Boolean := False;
      REPL_Full_Render : Boolean := False;
      --  This event was the menu bar's alone (Menu_Input).
      Menu_Consumed : Boolean := False;
      REPL_Pointer_Down : Boolean := False;
      Changed : Boolean;
      Extend : Boolean;
      By_Word : Boolean;
      Cursor_Toggle : CuBit.UI.Editor.Cursors.Toggle_Result;

      function Clamp_Width
        (Value, Minimum, Maximum : Natural) return Natural
      is
      begin
         if Maximum <= Minimum then
            return Minimum;
         else
            return Natural'Max (Minimum, Natural'Min (Value, Maximum));
         end if;
      end Clamp_Width;

      function Desired_Pointer_Cursor return Integer_32 is
      begin
         if Messages.Is_Open (Help_Dialog) or else CuBit.UI.File_Dialogs.Is_Open (File_Dialog) then
            return Integer_32 (CuBit.UI.Pointer_Cursor_Style'Enum_Rep
              (CuBit.UI.Pointer_Default));
         elsif REPL_Visible and then Pointer_Known and then
           CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, REPL_Bounds)
         then
            return Integer_32 (CuBit.UI.Pointer_Cursor_Style'Enum_Rep
              (CuBit.UI.Pointer_Default));
         elsif Active_Resize /= No_Resize then
            return Integer_32
              (CuBit.UI.Pointer_Cursor_Style'Enum_Rep
                 (CuBit.UI.Pointer_Resize_Horizontal));
         elsif Pointer_Known and then
           (CuBit.UI.Point_In_Rect
              (Pointer_X, Pointer_Y, Inspector_Splitter) or else
            CuBit.UI.Point_In_Rect
              (Pointer_X, Pointer_Y, Disassembly_Splitter) or else
            CuBit.UI.Point_In_Rect
              (Pointer_X, Pointer_Y, First_Column_Divider) or else
            CuBit.UI.Point_In_Rect
              (Pointer_X, Pointer_Y, Second_Column_Divider) or else
            CuBit.UI.Point_In_Rect
              (Pointer_X, Pointer_Y, First_Local_Column_Divider) or else
            CuBit.UI.Point_In_Rect
              (Pointer_X, Pointer_Y, Second_Local_Column_Divider))
         then
            return Integer_32
              (CuBit.UI.Pointer_Cursor_Style'Enum_Rep
                 (CuBit.UI.Pointer_Resize_Horizontal));
         elsif Pointer_Known and then
           CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Source_Bounds)
         then
            return Integer_32
              (CuBit.UI.Pointer_Cursor_Style'Enum_Rep
                 (CuBit.UI.Pointer_Text));
         else
            return Integer_32
              (CuBit.UI.Pointer_Cursor_Style'Enum_Rep
                 (CuBit.UI.Pointer_Default));
         end if;
      end Desired_Pointer_Cursor;

      procedure Prepare_Surface is
         Old_Width : constant Natural := Canvas.width;
         Old_Height : constant Natural := Canvas.height;
      begin
         if CCL_Window.Prepare_Frame
           (Handle, Integer_32 (WIDTH), Integer_32 (HEIGHT),
            Integer_32 (MAXIMUM_WIDTH),
            Integer_32 (MAXIMUM_HEIGHT),
            Surface_Width'Access, Surface_Height'Access) /= 0
         then
            Running := False;
         else
            Canvas.width := Natural (Surface_Width);
            Canvas.height := Natural (Surface_Height);
            if Canvas.width /= Old_Width or else Canvas.height /= Old_Height then
               Needs_Render := True;
               Dialog_Background_Dirty := True;
               REPL_Full_Render := True;
            end if;
         end if;
      end Prepare_Surface;

      procedure Handle_File_Dialog is
         use CuBit.UI.File_Dialogs;
         Action : Dialog_Action;
         Event : Dialog_Event;
         procedure Name_Clipboard (Name : in out CuBit.UI.Editor.Edit_State; Name_Changed : out Boolean) is
            Copied : Boolean;
         begin
            CCL_Field_Clipboard.Apply (Name, Polled, Single_Line => True, Changed => Name_Changed, Copied => Copied);
         end Name_Clipboard;
         procedure Edit_Name is new CuBit.UI.File_Dialogs.Edit_Name (Name_Clipboard);
      begin
         if Polled in CCL_Field_Clipboard.Clipboard_Event then
            --  The name field: copy, cut and paste a file name.
            Edit_Name (File_Dialog);
            return;
         end if;
         Event.Kind :=
           (case Polled is
               when Platform.Text_Input => Text_Input, when Platform.Backspace => Backspace, when Platform.Enter => Enter,
               when Platform.Left => Left, when Platform.Right => Right, when Platform.Home => Home, when Platform.End_Key => End_Key,
               when Platform.Delete => Delete, when Platform.Select_All => Select_All, when Platform.Pointer_Down | Platform.Triple_Click => Pointer_Down,
               when Platform.Pointer_Drag => Pointer_Drag, when Platform.Pointer_Up => Pointer_Up, when Platform.Double_Click => Double_Click,
               when Platform.Up => Up, when Platform.Down => Down, when Platform.Wheel_Up => Wheel_Up, when Platform.Wheel_Down => Wheel_Down,
               when Platform.Page_Up => Page_Up, when Platform.Page_Down => Page_Down, when Platform.Escape => Escape,
               when Platform.Tab => Tab,
               when others => No_Event);
         if Code <= 127 then Event.Character_Value := Character'Val (Code); end if;
         Event.X := Pointer_X;
         Event.Y := Pointer_Y;
         Event.Shift := (Modifiers and 1) /= 0;
         Event.Control := (Modifiers and 2) /= 0;
         CuBit.UI.File_Dialogs.Handle
           (File_Dialog, Event, Canvas.width, Canvas.height, Action);
         case Action is
            when Submit => Apply_File_Selection;
            when Save_Changes =>
               Open_After_Save := True;
               Show_Source_Dialog (Save_New_File);
               if not Is_Open (File_Dialog) then Open_After_Save := False; end if;
            when Discard_Changes =>
               Open_After_Save := False;
               -- Keep the old document until a replacement loads successfully.
               Show_Source_Dialog (Open_File);
            when Cancelled => Open_After_Save := False;
            when others => null;
         end case;
         if not Is_Open (File_Dialog) then
            CuBit.UI.State.Resynchronize_Pointer (Workbench_UI, Pointer_X, Pointer_Y, False);
         end if;
      end Handle_File_Dialog;

      procedure Handle_REPL is
         use CCL_REPL_View;
         Event : View_Event;
         Submitted : Boolean;
      begin
         Event.Kind :=
           (case Polled is
               when Platform.Text_Input => Text_Input, when Platform.Backspace => Backspace, when Platform.Enter | Platform.Run_Source => Submit,
               when Platform.Left => Left, when Platform.Right => Right, when Platform.Home => Home, when Platform.End_Key => End_Key,
               when Platform.Delete => Delete, when Platform.Select_All => Select_All, when Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click => Pointer_Down,
               when Platform.Pointer_Drag => Pointer_Drag, when Platform.Pointer_Up => Pointer_Up,
               when Platform.Up => Previous, when Platform.Down => Next, when Platform.Wheel_Up => Wheel_Up, when Platform.Wheel_Down => Wheel_Down,
               when Platform.Complete_Operation => Complete,
               when Platform.Tab => Accept_Completion,
               when others => No_Event);
         if Code <= 127 then Event.Character_Value := Character'Val (Code); end if;
         Event.X := Pointer_X; Event.Y := Pointer_Y;
         Event.Shift := (Modifiers and 1) /= 0;
         Event.Control := (Modifiers and 2) /= 0;
         Handle_REPL_Event (REPL, Event, REPL_Bounds, Submitted);
         if Submitted then CCL_Desktop_Platform.REPL_Completed (CCL_REPL_View.Latest_Result (REPL)); end if;
      end Handle_REPL;

      --  Copy, cut and paste (docs/clipboard.md), for whatever has the
      --  keyboard: the file dialog's name, the read-only output (the run's
      --  result, typed), the REPL (its input's selection, else the newest
      --  result, typed), the find field, or the source's selections.
      procedure Workbench_Clipboard is
         subtype Clip is CCL_Field_Clipboard.Clipboard_Event;
         Event : constant Clip := Polled;
         Copy : constant Boolean := Event in Platform.Copy_Selection | Platform.Cut_Selection;
         Copied : Boolean := False;
         procedure Field (State : in out CuBit.UI.Editor.Edit_State; Field_Changed : out Boolean) is
         begin
            CCL_Field_Clipboard.Apply (State, Event, Single_Line => True, Changed => Field_Changed, Copied => Copied);
         end Field;
         procedure REPL_Field (State : in out CuBit.UI.Editor.Edit_State; Field_Changed : out Boolean) is
         begin
            --  REPL input takes several lines' paste as one entry.
            CCL_Field_Clipboard.Apply (State, Event, Single_Line => False, Changed => Field_Changed, Copied => Copied);
         end REPL_Field;
         procedure Edit_REPL is new CCL_REPL_View.Edit_Input (REPL_Field);
         procedure Copy_Outcome (Outcome : CCL.Language.Interpretation_Result) is
            Literal : constant String := CCL_Result_Copy.Literal (Outcome);
         begin
            Copied :=
              (if Literal'Length > 0 and then CCL_Result_Copy.Type_Name (Outcome)'Length > 0
               then Platform.Copy_Value (CCL_Result_Copy.Type_Name (Outcome), CCL_Result_Copy.Text_Form (Outcome), Literal)
               else Platform.Copy_Text (CCL_Result_Copy.Text_Form (Outcome)));
         end Copy_Outcome;
      begin
         if Output_Focused then
            if Copy and then Has_Run then
               Copy_Outcome (Last_Outcome);
            elsif Copy and then Result_Last > 0 then
               Copied := Platform.Copy_Text (Result_Text (1 .. Result_Last));
            end if;
         elsif REPL_Visible then
            if Copy and then not CCL_REPL_View.Input_Selected (REPL) then
               declare
                  Found : Boolean;
                  Outcome : CCL.Language.Interpretation_Result;
               begin
                  CCL_REPL_View.Latest_Value (REPL, Found, Outcome);
                  if Found then
                     Copy_Outcome (Outcome);
                  end if;
               end;
            else
               Edit_REPL (REPL);
            end if;
            REPL_Only_Render := True;
         elsif Find_Active then
            Field (Find_Query, Changed);
         elsif Copy then
            declare
               Text : constant String := CuBit.UI.Editor.Documents.Content (Source);
               Selected : String (1 .. Text'Length + CuBit.UI.Editor.Cursors.Length (Source_Cursors));
               Length : Natural := 0;
               State : CuBit.UI.Editor.Cursors.Cursor_State;
               First, After : Positive;
            begin
               --  Every cursor's selection, in cursor order, one per line.
               for Index in 1 .. CuBit.UI.Editor.Cursors.Length (Source_Cursors) loop
                  State := CuBit.UI.Editor.Cursors.Element (Source_Cursors, Index);
                  First := Positive'Min (State.Position, State.Anchor);
                  After := Positive'Max (State.Position, State.Anchor);
                  if After > First then
                     if Length > 0 then
                        Length := Length + 1;
                        Selected (Length) := ASCII.LF;
                     end if;
                     Selected (Length + 1 .. Length + After - First) :=
                       Text (Text'First + First - 1 .. Text'First + After - 2);
                     Length := Length + After - First;
                  end if;
               end loop;
               if Length > 0 then
                  Copied := Platform.Copy_Text (Selected (1 .. Length));
                  if Copied and then Event = Platform.Cut_Selection then
                     Backspace_Source (Changed);
                  end if;
               end if;
            end;
         else
            declare
               Text : String (1 .. SOURCE_CAPACITY);
               Last : Natural;
               Pasted : Boolean;
            begin
               CCL_Field_Clipboard.Paste_Into (Text, Last, Pasted);
               if Pasted and then Last >= Text'First then
                  Insert_Source (Text (1 .. Last), Changed, Source_Histories.Other_Edit);
               end if;
            end;
         end if;
         --  The platform logs each copy and paste outcome.
      end Workbench_Clipboard;

      procedure Toggle_REPL is
      begin
         Output_Focused := False;
         CCL_REPL_View.Deactivate (REPL);
         REPL_Visible := not REPL_Visible;
         REPL_Full_Render := True;
         REPL_Pointer_Down := False;
         Dragging := False;
         Active_Resize := No_Resize;
         Active_Source_Scrollbar := No_Scrollbar;
         Next_Scrollbar_Repeat := 0;
         CuBit.UI.State.Resynchronize_Pointer (Workbench_UI, Pointer_X, Pointer_Y, False);
      end Toggle_REPL;

      --  What the menu bar showed or shows since the last paint.
      Menu_Repair : CuBit.UI.Rect := (others => 0);

      --  The menu bar's share of this event (the CuBit.UI.Menus protocol,
      --  as in CuBit Text): F10 and Alt+letter are its own; while a menu is
      --  open, the menu keys, typed letters (mnemonics) and every press are
      --  its own, and an outside press only closes it; pointer motion and
      --  presses on its titles are its own. A chosen command comes back as
      --  the event its shortcut sends (Inject), or ran here.
      procedure Menu_Input
        (Consumed : out Boolean; Inject : out Platform.Window_Event; Shift : out Boolean)
      is
         use type CuBit.UI.Controls.Pointer_Action;
         Was_Open : constant Boolean := Menus.Is_Open (Menu);
         Old_Menu : constant Natural := Menus.Open_Menu (Menu);
         Old_Item : constant Natural := Menus.Selected_Item (Menu);
         Old_Hot  : constant Natural := Menus.Hot_Title (Menu);
         Old_Cues : constant Boolean := Menus.Cues_Shown (Menu);
         Old_Popup : constant CuBit.UI.Rect := Menu_Popup;
         Model : constant Menus.Model := Build_Menus;
         Chosen : Natural := 0;
         Handled : Boolean := False;
         Pointer : constant Boolean :=
           Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click |
                     Platform.Pointer_Up | Platform.Pointer_Drag | Platform.Pointer_Hover
           and then Mouse_X >= 0 and then Mouse_Y >= 0;
         Letter : constant Character :=
           (if Code in Character'Pos ('a') .. Character'Pos ('z') then Character'Val (Code)
            elsif Code in Character'Pos ('A') .. Character'Pos ('Z') then Character'Val (Code + 32)
            else ' ');

         procedure Key (Event : Menus.Key) is
         begin
            Menus.Handle_Key (Menu, Model, Event, Chosen, Handled, Letter);
            Consumed := True;
         end Key;
      begin
         Consumed := False;
         Inject := Platform.No_Event;
         Shift := False;
         --  Keyboard cues follow Alt: its own press and release, and the
         --  modifiers of every event that carries them (an Alt released
         --  over another window does not leave them showing).
         if Polled = Platform.Alt_Changed then
            Menus.Set_Alt_Held (Menu, Code /= 0);
            Consumed := True;
         elsif Polled not in Platform.No_Event | Platform.Close_Request | Platform.Pointer_Up |
                             Platform.Pointer_Drag | Platform.Pointer_Hover
         then
            Menus.Set_Alt_Held (Menu, (Modifiers and Platform.ALT_MODIFIER) /= 0);
         end if;
         if CuBit.UI.File_Dialogs.Is_Open (File_Dialog) then
            null;
         elsif Polled = Platform.Alt_Changed then
            null;
         elsif Polled = Platform.Open_Menu then
            Key (if Code = 0 then Menus.Activate else Menus.Mnemonic);
         elsif Was_Open and then not Pointer then
            case Polled is
               when Platform.Left => Key (Menus.Left);
               when Platform.Right => Key (Menus.Right);
               when Platform.Up => Key (Menus.Up);
               when Platform.Down => Key (Menus.Down);
               when Platform.Home => Key (Menus.Home);
               when Platform.End_Key => Key (Menus.End_Key);
               when Platform.Enter => Key (Menus.Enter);
               when Platform.Escape => Key (Menus.Escape);
               when Platform.Tab => Key (Menus.Tab_Key);
               when Platform.Text_Input =>
                  Key (if Code = Character'Pos (' ') then Menus.Space else Menus.Mnemonic);
               when Platform.Close_Request | Platform.No_Event => null;
               when others =>
                  --  Any other command closes the menu and runs as usual.
                  Menus.Dismiss (Menu);
            end case;
         elsif Pointer then
            declare
               Target : constant CuBit.UI.Controls.Control_ID :=
                 CuBit.UI.Controls.Hit (Menu_Controls, Natural (Mouse_X), Natural (Mouse_Y));
               Ours : constant Boolean := Menus.Is_Menu_Control (MENU_BASE, Target);
               Action : constant CuBit.UI.Controls.Pointer_Action :=
                 (case Polled is
                     when Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click =>
                       CuBit.UI.Controls.Pointer_Press,
                     when Platform.Pointer_Up => CuBit.UI.Controls.Pointer_Release,
                     when others => CuBit.UI.Controls.Pointer_Move);
               Changed, Dispatched : Boolean;
            begin
               if not Was_Open and then not Ours and then not Menu_Block_Release
                 and then (Action /= CuBit.UI.Controls.Pointer_Move or else Old_Hot = 0)
               then
                  return;
               end if;
               if Action = CuBit.UI.Controls.Pointer_Release and then Menu_Block_Release then
                  Menu_Block_Release := False;
                  Consumed := True;
                  return;
               end if;
               if Action = CuBit.UI.Controls.Pointer_Press and then Was_Open and then not Ours then
                  Menu_Block_Release := True;
               else
                  CuBit.UI.Controls.Dispatch_Pointer
                    (Menu_Controls, Target, Action, Natural (Mouse_X), Natural (Mouse_Y), Changed, Dispatched);
               end if;
               Menus.Handle_Pointer (Menu, Model, Menu_Controls, MENU_BASE, Target, Action, Chosen, Handled);
               Consumed := Handled or else Was_Open or else (Ours and then Action /= CuBit.UI.Controls.Pointer_Move);
            end;
         end if;
         if Menus.Is_Open (Menu) /= Was_Open or else Menus.Open_Menu (Menu) /= Old_Menu or else
           Menus.Selected_Item (Menu) /= Old_Item or else Menus.Hot_Title (Menu) /= Old_Hot or else
           Menus.Cues_Shown (Menu) /= Old_Cues
         then
            Menu_Repair := CuBit.UI.Union_Rect
              ((if CuBit.UI.Is_Empty (Menu_Repair) then Menu_Bar else CuBit.UI.Union_Rect (Menu_Repair, Menu_Bar)),
               CuBit.UI.Union_Rect (Old_Popup, Menu_Popup));
         end if;
         if Chosen in Menu_Command'Pos (Real_Menu_Command'First) .. Menu_Command'Pos (Real_Menu_Command'Last) then
            Run_Menu_Command (Menu_Command'Val (Chosen), Inject, Shift);
            if Inject = Platform.No_Event then
               --  It ran here: its results show everywhere.
               Needs_Render := True;
            end if;
         end if;
      end Menu_Input;
      --  UI-039: the platform's loop (CuBit.UI.App.Run on CuBit) polls,
      --  waits and presents; the Workbench handles input, works and draws.
      Pending_Damage : CuBit.UI.Rect := (others => 0);
      procedure Note_Damage (Area : CuBit.UI.Rect) is
      begin
         if not CuBit.UI.Is_Empty (Area) then
            Pending_Damage := (if CuBit.UI.Is_Empty (Pending_Damage) then Area
                               else CuBit.UI.Union_Rect (Pending_Damage, Area));
         end if;
      end Note_Damage;

      --  A help dialog owns all input, including shortcuts and menus. The
      --  ordinary message dialog performs layout and traps keyboard focus.
      procedure Handle_Help_Dialog is
         Answer : Messages.Answer;
         Window : constant CuBit.UI.Rect := (0, 0, Canvas.width, Canvas.height);
      begin
         case Polled is
            when Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click |
                 Platform.Pointer_Up | Platform.Pointer_Hover | Platform.Pointer_Drag =>
               if Mouse_X < 0 or else Mouse_Y < 0 then
                  Messages.Handle_Pointer
                    (Help_Dialog, CuBit.UI.Controls.Pointer_Cancel, 0, 0, Answer);
               else
                  Pointer_X := Natural (Mouse_X);
                  Pointer_Y := Natural (Mouse_Y);
                  Messages.Layout (Help_Dialog, Window);
                  Messages.Handle_Pointer
                    (Help_Dialog,
                     (case Polled is
                         when Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click =>
                            CuBit.UI.Controls.Pointer_Press,
                         when Platform.Pointer_Up => CuBit.UI.Controls.Pointer_Release,
                         when others => CuBit.UI.Controls.Pointer_Move),
                     Pointer_X, Pointer_Y, Answer);
               end if;
            when Platform.Enter => Messages.Handle_Key (Help_Dialog, +K.Enter, Answer);
            when Platform.Escape => Messages.Handle_Key (Help_Dialog, +K.Escape, Answer);
            when Platform.Tab =>
               Messages.Handle_Key
                 (Help_Dialog, (if (Modifiers and Platform.SHIFT_MODIFIER) /= 0 then K.Shift + K.Tab
                                else +K.Tab), Answer);
            when Platform.Text_Input =>
               if Code = 32 then Messages.Handle_Key (Help_Dialog, +K.Space, Answer); end if;
            when others => null;
         end case;
         if Messages.Is_Open (Help_Dialog) then
            Note_Damage (Messages.Area (Help_Dialog));
         else
            CuBit.UI.State.Resynchronize_Pointer (Workbench_UI, Pointer_X, Pointer_Y, False);
            Needs_Render := True;
            REPL_Only_Render := False;
         end if;
      end Handle_Help_Dialog;

      procedure Handle_Input
        (Event : Platform.Window_Event; Event_Code, Event_Modifiers : Unsigned_32;
         X, Y : Integer_32)
      is
      begin
         Kind := Platform.Window_Event'Enum_Rep (Event);
         Code := Event_Code;
         Modifiers := Event_Modifiers;
         Mouse_X := X;
         Mouse_Y := Y;
            Polled := Platform.Event_Of (Kind);
            if Messages.Is_Open (Help_Dialog) and then Polled /= Platform.Close_Request then
               Handle_Help_Dialog;
               return;
            end if;
            declare
               Consumed, Shift : Boolean;
               Inject : Platform.Window_Event;
            begin
               Menu_Input (Consumed, Inject, Shift);
               Menu_Consumed := Consumed and then Inject = Platform.No_Event;
               if Consumed then
                  --  The menu's own input reaches nothing below it; a chosen
                  --  command continues as its shortcut's event.
                  Polled := Inject;
                  Modifiers := (if Shift then Platform.SHIFT_MODIFIER else 0);
                  Mouse_X := -1;
                  Mouse_Y := -1;
               end if;
            end;
            Previous_Hover := Current_Hover_Target;
            --  All semantic input other than free pointer motion may update
            --  application state. Plain motion is handled below by comparing
            --  semantic hover regions.
            if Polled /= Platform.Pointer_Hover and then not Menu_Consumed then
               Needs_Render := True;
               REPL_Only_Render := False;
            end if;
            if Mouse_X >= 0 and then Mouse_Y >= 0 then
               Pointer_X := Natural (Mouse_X);
               Pointer_Y := Natural (Mouse_Y);
               Pointer_Known := True;
               if Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click then
                  Output_Focused := CuBit.UI.Point_In_Rect
                    (Pointer_X, Pointer_Y, Output_Bounds);
               end if;
               if Output_Pointer_Down or else
                 (Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click and then
                  CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Output_Bounds))
               then
                  --  The output pane owns independent widget capture.
                  if Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click then
                     CuBit.UI.State.Resynchronize_Pointer
                       (Workbench_UI, Pointer_X, Pointer_Y, False);
                  end if;
               elsif CuBit.UI.File_Dialogs.Is_Open (File_Dialog) or else
                 (REPL_Visible and then not CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Help_Bounds)
                  and then Workbench_UI.activeItem /= CuBit.UI.State.Widget_ID (Help_ID)
                  and then not (Polled = Platform.Pointer_Hover and then
                                Workbench_UI.hotItem = CuBit.UI.State.Widget_ID (Help_ID)))
               then
                  null; -- Modal input must never reach the background widgets.
               elsif Polled = Platform.Pointer_Down or else Polled = Platform.Double_Click or else Polled = Platform.Triple_Click then
                  CuBit.UI.State.Set_Pointer
                    (Workbench_UI, Pointer_X, Pointer_Y, True,
                     pressed => True);
               elsif Polled = Platform.Pointer_Drag then
                  CuBit.UI.State.Set_Pointer
                    (Workbench_UI, Pointer_X, Pointer_Y, True);
               elsif Polled = Platform.Pointer_Up then
                  CuBit.UI.State.Set_Pointer
                    (Workbench_UI, Pointer_X, Pointer_Y, False,
                     released => True);
               elsif Polled = Platform.Pointer_Hover then
                  CuBit.UI.State.Set_Pointer
                    (Workbench_UI, Pointer_X, Pointer_Y, False);
               end if;
            end if;
            --  Tooltips follow the resting pointer; any other input hides
            --  them (the delay is a deadline of this loop's wait, below).
            declare
               Tip_Damage : CuBit.UI.Rect;
            begin
               if Polled = Platform.Pointer_Hover and then Pointer_Known
                 and then (not REPL_Visible or else CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Help_Bounds))
                 and then not Menus.Is_Open (Menu)
                 and then not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
               then
                  Tooltips.Pointer_At
                    (Tip, Tips, Workbench_Controls, Pointer_X, Pointer_Y, CCL_Window.Ticks, Tip_Damage);
               else
                  Tooltips.Dismiss (Tip, Tip_Damage);
               end if;
               Note_Tip (Tip_Damage);
               if Help.Visible (Live_Help) and then not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
                 and then not Menus.Is_Open (Menu) and then not Menu_Consumed
               then
                  if Polled = Platform.Tab and then not REPL_Visible and then not Find_Active then
                     if Help_Focused then
                        CuBit.UI.State.Clear_Keyboard_Focus (Workbench_UI);
                     else
                        Workbench_UI.keyboardItem := CuBit.UI.State.Widget_ID (Help_ID);
                        Tooltips.Focus_On (Tip, Tips, Workbench_Controls, Help_ID, CCL_Window.Ticks, Tip_Damage);
                        Note_Tip (Tip_Damage);
                     end if;
                     return;
                  elsif Help_Focused and then not REPL_Visible and then
                    (Polled = Platform.Enter or else (Polled = Platform.Text_Input and then Code = 32))
                  then
                     Activate_Help := True;
                     return;
                  elsif Help_Focused and then Polled not in Platform.Pointer_Hover | Platform.Pointer_Up |
                    Platform.Pointer_Drag | Platform.No_Event
                  then
                     CuBit.UI.State.Clear_Keyboard_Focus (Workbench_UI);
                     if Polled = Platform.Escape then return; end if;
                  end if;
                  if Polled = Platform.Pointer_Hover and then
                    (CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Help_Bounds) /=
                     (Workbench_UI.hotItem = CuBit.UI.State.Widget_ID (Help_ID)))
                  then
                     Note_Damage (Help_Bounds);
                  end if;
               end if;
            end;
            if CuBit.UI.File_Dialogs.Is_Open (File_Dialog) and then Polled /= Platform.Close_Request then
               Handle_File_Dialog;
            elsif (Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click | Platform.Wheel_Up | Platform.Wheel_Down and then
              CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Output_Bounds)) or else
              (Polled in Platform.Pointer_Drag | Platform.Pointer_Up and then Output_Pointer_Down) or else
              (Polled = Platform.Pointer_Hover and then not Output_Pointer_Down and then
               CuBit.UI.Controls.Hit (Output_Controls,
                 Output_UI.pointer.x, Output_UI.pointer.y) /=
               CuBit.UI.Controls.Hit (Output_Controls, Pointer_X, Pointer_Y))
            then
               if Polled in Platform.Wheel_Up | Platform.Wheel_Down then
                  CuBit.UI.Apply_Wheel_Scroll
                    (Output_Line, 1, Output_Max_Line,
                     (if Polled = Platform.Wheel_Up then 1 else -1), 3);
               else
                  Output_Pointer_Down := Polled in Platform.Pointer_Down | Platform.Pointer_Drag | Platform.Double_Click | Platform.Triple_Click;
                  CuBit.UI.State.Set_Pointer
                    (Output_UI, Pointer_X, Pointer_Y, Output_Pointer_Down,
                     pressed => Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click, released => Polled = Platform.Pointer_Up);
               end if;
               --  Output interaction never edits the source or REPL, and
               --  does not repaint their expensive text areas.
               Note_Damage (Output_Bounds);
               Needs_Render := False;
            elsif Output_Focused and then
              Polled in Platform.Text_Input .. Platform.Select_All | Platform.Up .. Platform.Page_Down | Platform.Undo .. Platform.Redo | Platform.Wheel_Left .. Platform.Find_Next
            then
               null; -- read-only output cannot mutate the source behind it
            elsif Polled in CCL_Field_Clipboard.Clipboard_Event then
               Workbench_Clipboard;
            elsif Polled = Platform.Toggle_REPL then
               Toggle_REPL;
            elsif Polled = Platform.Toggle_Watch then
               Toggle_Watch;
            elsif Polled = Platform.Toggle_Syntax then
               Toggle_Syntax (Format_Only => (Modifiers and 1) /= 0);
            elsif not REPL_Visible and then Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click and then
              CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Syntax_Toggle)
            then
               Syntax_Toggle_Pressed := True;
            elsif Polled = Platform.Pointer_Up and then Syntax_Toggle_Pressed then
               if CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Syntax_Toggle) then Toggle_Syntax; end if;
               Syntax_Toggle_Pressed := False;
            elsif Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click and then
              CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, REPL_Toggle)
            then
               REPL_Toggle_Pressed := True;
            elsif Polled = Platform.Pointer_Up and then REPL_Toggle_Pressed then
               if CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, REPL_Toggle) then Toggle_REPL; end if;
               REPL_Toggle_Pressed := False;
            elsif REPL_Visible and then Polled = Platform.Escape then
               Toggle_REPL;
            elsif REPL_Visible and then
              (Polled in Platform.Text_Input .. Platform.Select_All | Platform.Up .. Platform.Page_Down | Platform.Undo .. Platform.Run_Source | Platform.Wheel_Left .. Platform.Find_Next | Platform.Tab or else
               Polled = Platform.Complete_Operation or else
               (Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click and then
                CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, REPL_Bounds)) or else
               (Polled in Platform.Pointer_Drag .. Platform.Pointer_Up and then REPL_Pointer_Down))
            then
               if Polled in Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click then REPL_Pointer_Down := True;
               elsif Polled = Platform.Pointer_Up then REPL_Pointer_Down := False;
               end if;
               Handle_REPL;
               REPL_Only_Render := True;
            else
            case Polled is
               when Platform.Close_Request => Running := False;
               when Platform.Text_Input =>
                  if Find_Active and then Code >= 32 and then Code <= 126 then
                     CuBit.UI.Editor.Insert
                       (Find_Query, String'(1 => Character'Val (Code)), Changed);
                  elsif Code >= 32 and then Code <= 126 then
                     Insert_Source
                       (String'(1 => Character'Val (Code)), Changed);
                  end if;
               when Platform.Backspace =>
                  if Find_Active then
                     CuBit.UI.Editor.Backspace (Find_Query, Changed);
                  else
                     Backspace_Source (Changed);
                  end if;
               when Platform.Enter =>
                  if Find_Active then
                     Find_Next_Query;
                  else
                     Insert_Source
                       (String'(1 => ASCII.LF), Changed,
                        Source_Histories.Other_Edit);
                  end if;
               when Platform.Left | Platform.Right =>
                  Extend := (Modifiers and 1) /= 0;
                  By_Word := (Modifiers and 2) /= 0;
                  if Find_Active then
                     CuBit.UI.Editor.Move
                       (Find_Query,
                        (if By_Word and then Polled = Platform.Right then
                            CuBit.UI.Editor.Move_Word_Right
                         elsif By_Word then CuBit.UI.Editor.Move_Word_Left
                         elsif Polled = Platform.Right then CuBit.UI.Editor.Move_Right
                         else CuBit.UI.Editor.Move_Left),
                        Extend_Selection => Extend);
                  else
                     Move_Source_Horizontal
                       (Right => Polled = Platform.Right, By_Word => By_Word,
                        Extend_Selection => Extend);
                  end if;
               when Platform.Home =>
                  if Find_Active then
                     CuBit.UI.Editor.Move
                       (Find_Query, CuBit.UI.Editor.Move_Start,
                        Extend_Selection => (Modifiers and 1) /= 0);
                  else
                     Move_Source_Line_End
                       (To_End => False,
                        Extend_Selection => (Modifiers and 1) /= 0);
                  end if;
               when Platform.End_Key =>
                  if Find_Active then
                     CuBit.UI.Editor.Move
                       (Find_Query, CuBit.UI.Editor.Move_End,
                        Extend_Selection => (Modifiers and 1) /= 0);
                  else
                     Move_Source_Line_End
                       (To_End => True,
                        Extend_Selection => (Modifiers and 1) /= 0);
                  end if;
               when Platform.Delete =>
                  if Find_Active then
                     CuBit.UI.Editor.Delete_Forward (Find_Query, Changed);
                  else
                     Delete_Source_Forward (Changed);
                  end if;
               when Platform.Select_All =>
                  if Find_Active then
                     CuBit.UI.Editor.Select_All (Find_Query);
                  else
                     Select_All_Source;
                  end if;
               when Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click =>
                  Active_Source_Scrollbar := No_Scrollbar;
                  Next_Scrollbar_Repeat := 0;
                  if Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Inspector_Splitter)
                  then
                     Active_Resize := Inspector_Pane;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Disassembly_Splitter)
                  then
                     Active_Resize := Disassembly_Pane;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       First_Column_Divider)
                  then
                     Active_Resize := First_Table_Column;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Second_Column_Divider)
                  then
                     Active_Resize := Second_Table_Column;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       First_Local_Column_Divider)
                  then
                     Active_Resize := First_Local_Table_Column;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Second_Local_Column_Divider)
                  then
                     Active_Resize := Second_Local_Table_Column;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Open_Button_Bounds) and then CCL_Workspace.Supported
                  then
                     Open_Button_Pressed := True;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Watch_Button_Bounds)
                  then
                     Watch_Button_Pressed := True;
                     Dragging := False;
                  elsif CCL.UI_Buttons.Enabled (Live_Button) and then Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect (Natural (Mouse_X), Natural (Mouse_Y), Handler_Button_Bounds)
                  then
                     Handler_Button_Pressed := True;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Save_Button_Bounds) and then CCL_Workspace.Supported
                  then
                     Save_Button_Pressed := True;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Compile_Button_Bounds)
                  then
                     Compile_Button_Pressed := True;
                     Dragging := False;
                  elsif Has_Verified and then Mouse_X >= 0 and then
                    Mouse_Y >= 0 and then CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       VM_Run_Button_Bounds)
                  then
                     VM_Run_Button_Pressed := True;
                     Dragging := False;
                  elsif VM_Has_State and then VM_Continuous and then
                    not VM_Snapshot.Terminal and then Mouse_X >= 0 and then
                    Mouse_Y >= 0 and then CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Pause_Button_Bounds)
                  then
                     Pause_Button_Pressed := True;
                     Dragging := False;
                  elsif ((VM_Has_State and then not VM_Snapshot.Terminal) or else
                         CCL.UI_Buttons.Visible (Live_Button)) and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Stop_Button_Bounds)
                  then
                     Stop_Button_Pressed := True;
                     Dragging := False;
                  elsif Has_Verified and then not VM_Continuous and then
                    (not VM_Has_State or else not VM_Snapshot.Terminal) and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Step_Into_Button_Bounds)
                  then
                     Step_Into_Button_Pressed := True;
                     Dragging := False;
                  elsif Has_Verified and then not VM_Continuous and then
                    (not VM_Has_State or else not VM_Snapshot.Terminal) and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Step_Over_Button_Bounds)
                  then
                     Step_Over_Button_Pressed := True;
                     Dragging := False;
                  elsif Has_Compiled and then Mouse_X >= 0 and then
                    Mouse_Y >= 0 and then CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Bytecode_Table.Rows)
                  then
                     declare
                        Row : constant Natural :=
                          (Natural (Mouse_Y) - Bytecode_Table.Rows.y) /
                            BYTECODE_ROW_HEIGHT;
                     begin
                        if Row < Natural (Compiled_Artifact.Program.Length) then
                           Breakpoints (CCL.VM.Instruction_Index (Row)) :=
                             not Breakpoints (CCL.VM.Instruction_Index (Row));
                           Set_Result
                             ((if Breakpoints
                                (CCL.VM.Instruction_Index (Row))
                               then "breakpoint set at PC"
                               else "breakpoint cleared at PC") &
                              Natural'Image (Row));
                        end if;
                        Dragging := False;
                     end;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Run_Button_Bounds)
                  then
                     Run_Button_Pressed := True;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Source_Bounds)
                  then
                     Find_Active := False;
                     if (Modifiers and 2) /= 0 then
                        Source_Histories.Break_Sequence (Source_History);
                        CuBit.UI.Editor.Cursors.Toggle_At
                          (Source_Cursors,
                           Source_Position_At
                             (Natural (Mouse_X), Natural (Mouse_Y)),
                           Cursor_Toggle);
                        if Cursor_Toggle =
                          CuBit.UI.Editor.Cursors.Cursor_Limit_Reached
                        then
                           Set_Result ("cursor limit reached");
                        end if;
                        Dragging := False;
                        Reveal_Source_Cursor;
                     else
                        declare
                           Click_Position : constant
                             CuBit.UI.Editor.Documents.Document_Position :=
                               Source_Position_At
                                 (Natural (Mouse_X), Natural (Mouse_Y));
                        begin
                           CuBit.UI.Editor.Cursors.Initialize
                             (Source_Cursors, Click_Position);
                           Place_Source_Cursor
                             (Click_Position,
                              Extend_Selection => (Modifiers and 1) /= 0);
                        end;
                        Dragging := True;
                     end if;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Source_Scrollbar)
                  then
                     Active_Source_Scrollbar := Vertical_Scrollbar;
                     Dragging := False;
                  elsif Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Source_Horizontal_Scrollbar)
                  then
                     Active_Source_Scrollbar := Horizontal_Scrollbar;
                     Dragging := False;
                  end if;
               when Platform.Pointer_Drag =>
                  if Active_Resize /= No_Resize and then Mouse_X >= 0 then
                     declare
                        Pointer : constant Natural := Natural (Mouse_X);
                        Maximum : Natural;
                        Desired : Natural;
                     begin
                        case Active_Resize is
                           when Inspector_Pane =>
                              Maximum :=
                                Canvas.width - WORKSPACE_MARGIN * 2 -
                                SPLITTER_WIDTH * 2 - Disassembly_Width -
                                MINIMUM_SOURCE_WIDTH;
                              Desired :=
                                (if Pointer <= WORKSPACE_MARGIN then 0
                                 else Pointer - WORKSPACE_MARGIN);
                              Inspector_Width := Clamp_Width
                                (Desired, MINIMUM_INSPECTOR_WIDTH, Maximum);
                           when Disassembly_Pane =>
                              Maximum :=
                                Canvas.width - WORKSPACE_MARGIN * 2 -
                                SPLITTER_WIDTH * 2 - Inspector_Width -
                                MINIMUM_SOURCE_WIDTH;
                              Desired :=
                                (if Pointer + SPLITTER_WIDTH / 2 +
                                    WORKSPACE_MARGIN >= Canvas.width
                                 then 0
                                 else Canvas.width - WORKSPACE_MARGIN -
                                   Pointer - SPLITTER_WIDTH / 2);
                              Disassembly_Width := Clamp_Width
                                (Desired, MINIMUM_DISASSEMBLY_WIDTH, Maximum);
                           when First_Table_Column =>
                              Maximum :=
                                Bytecode_Table.Header.w -
                                Bytecode_Columns.Second_Width -
                                MINIMUM_INSTRUCTION_COLUMN_WIDTH;
                              Desired :=
                                (if Pointer <= Bytecode_Table.Header.x then 0
                                 else Pointer - Bytecode_Table.Header.x);
                              Bytecode_Columns.First_Width := Clamp_Width
                                (Desired, MINIMUM_TABLE_COLUMN_WIDTH, Maximum);
                           when Second_Table_Column =>
                              Maximum :=
                                Bytecode_Table.Header.w -
                                Bytecode_Columns.First_Width -
                                MINIMUM_INSTRUCTION_COLUMN_WIDTH;
                              Desired :=
                                (if Pointer <= Bytecode_Table.Header.x +
                                    Bytecode_Columns.First_Width
                                 then 0
                                 else Pointer - Bytecode_Table.Header.x -
                                   Bytecode_Columns.First_Width);
                              Bytecode_Columns.Second_Width := Clamp_Width
                                (Desired, MINIMUM_TABLE_COLUMN_WIDTH, Maximum);
                           when First_Local_Table_Column =>
                              Maximum :=
                                Locals_Table_Regions.Header.w -
                                Locals_Columns.Second_Width -
                                MINIMUM_OWNERSHIP_COLUMN_WIDTH;
                              Desired :=
                                (if Pointer <=
                                   Locals_Table_Regions.Header.x
                                 then 0
                                 else Pointer -
                                   Locals_Table_Regions.Header.x);
                              Locals_Columns.First_Width := Clamp_Width
                                (Desired, MINIMUM_TABLE_COLUMN_WIDTH, Maximum);
                           when Second_Local_Table_Column =>
                              Maximum :=
                                Locals_Table_Regions.Header.w -
                                Locals_Columns.First_Width -
                                MINIMUM_OWNERSHIP_COLUMN_WIDTH;
                              Desired :=
                                (if Pointer <=
                                   Locals_Table_Regions.Header.x +
                                     Locals_Columns.First_Width
                                 then 0
                                 else Pointer -
                                   Locals_Table_Regions.Header.x -
                                   Locals_Columns.First_Width);
                              Locals_Columns.Second_Width := Clamp_Width
                                (Desired, MINIMUM_TABLE_COLUMN_WIDTH, Maximum);
                           when No_Resize => null;
                        end case;
                     end;
                  elsif Active_Source_Scrollbar /= No_Scrollbar then
                     null;
                  elsif Dragging and then Mouse_X >= 0 then
                     if Mouse_Y >= 0 then
                        Place_Source_Cursor
                          (Source_Position_At
                             (Natural (Mouse_X), Natural (Mouse_Y)),
                           Extend_Selection => True);
                     end if;
                  end if;
               when Platform.Pointer_Up =>
                  if Open_Button_Pressed and then Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect (Natural (Mouse_X), Natural (Mouse_Y), Open_Button_Bounds)
                  then
                     Open_Source;
                  end if;
                  if Save_Button_Pressed and then Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect (Natural (Mouse_X), Natural (Mouse_Y), Save_Button_Bounds)
                  then
                     Save_Source;
                  end if;
                  Open_Button_Pressed := False;
                  Save_Button_Pressed := False;
                  if Watch_Button_Pressed and then Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Watch_Button_Bounds)
                  then
                     Toggle_Watch;
                  end if;
                  Watch_Button_Pressed := False;
                  if Handler_Button_Pressed and then Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect (Natural (Mouse_X), Natural (Mouse_Y), Handler_Button_Bounds)
                  then
                     declare Enqueued : CCL.Callbacks.Events.Enqueue_Result; begin
                        CCL.UI_Buttons.Click (Live_Button, Enqueued);
                        if Enqueued /= CCL.Callbacks.Events.Enqueued then
                           Set_Result ("Button event: " & Enqueued'Image);
                        end if;
                     end;
                  end if;
                  Handler_Button_Pressed := False;
                  if Compile_Button_Pressed and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Compile_Button_Bounds)
                  then
                     Compile_Source;
                  end if;
                  if VM_Run_Button_Pressed and then Has_Verified and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       VM_Run_Button_Bounds)
                  then
                     Start_Bytecode;
                  end if;
                  if Pause_Button_Pressed and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Pause_Button_Bounds)
                  then
                     Pause_Bytecode;
                  end if;
                  if Stop_Button_Pressed and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y), Stop_Button_Bounds)
                  then
                     Stop_Bytecode;
                  end if;
                  if Step_Into_Button_Pressed and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Step_Into_Button_Bounds)
                  then
                     Step_Bytecode;
                  end if;
                  if Step_Over_Button_Pressed and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Step_Over_Button_Bounds)
                  then
                     Step_Over_Bytecode;
                  end if;
                  if Run_Button_Pressed and then
                    Mouse_X >= 0 and then Mouse_Y >= 0 and then
                    CuBit.UI.Point_In_Rect
                      (Natural (Mouse_X), Natural (Mouse_Y),
                       Run_Button_Bounds)
                  then
                     Run_Source;
                  end if;
                  Compile_Button_Pressed := False;
                  VM_Run_Button_Pressed := False;
                  Pause_Button_Pressed := False;
                  Stop_Button_Pressed := False;
                  Step_Into_Button_Pressed := False;
                  Step_Over_Button_Pressed := False;
                  Run_Button_Pressed := False;
                  Active_Resize := No_Resize;
                  Dragging := False;
                  Active_Source_Scrollbar := No_Scrollbar;
                  Next_Scrollbar_Repeat := 0;
               when Platform.Up | Platform.Down =>
                  if (Modifiers and 6) = 6 or else
                    (Modifiers and 3) = 3
                  then
                     Add_Source_Cursor_Vertically
                       ((if Polled = Platform.Up then
                           CuBit.UI.Editor.Documents.Up
                         else CuBit.UI.Editor.Documents.Down));
                  else
                     Move_Source_Vertical
                       ((if Polled = Platform.Up then
                           CuBit.UI.Editor.Documents.Up
                         else CuBit.UI.Editor.Documents.Down),
                        Extend_Selection => (Modifiers and 1) /= 0);
                  end if;
               when Platform.Wheel_Up =>
                  CuBit.UI.Editor.Viewports.Scroll_Lines
                    (Source_View, -3,
                     CuBit.UI.Editor.Documents.Line_Count (Source));
               when Platform.Wheel_Down =>
                  CuBit.UI.Editor.Viewports.Scroll_Lines
                    (Source_View, 3,
                     CuBit.UI.Editor.Documents.Line_Count (Source));
               when Platform.Page_Up | Platform.Page_Down =>
                  CuBit.UI.Editor.Viewports.Scroll_Lines
                    (Source_View,
                     (if Polled = Platform.Page_Up then
                         -Integer
                           (CuBit.UI.Editor.Viewports.Line_Capacity
                              (Source_View))
                      else Integer
                        (CuBit.UI.Editor.Viewports.Line_Capacity
                           (Source_View))),
                     CuBit.UI.Editor.Documents.Line_Count (Source));
               when Platform.Wheel_Left | Platform.Wheel_Right =>
                  CuBit.UI.Editor.Viewports.Scroll_Columns
                    (Source_View, (if Polled = Platform.Wheel_Left then -3 else 3),
                     Maximum_Source_Columns);
               when Platform.Match_Parenthesis | Platform.Select_To_Parenthesis =>
                  Jump_To_Matching_Paren
                    (Extend_Selection => Polled = Platform.Select_To_Parenthesis);
               when Platform.Add_Next_Occurrence =>
                  if not Find_Active then
                     Select_Next_Occurrence;
                  end if;
               when Platform.Open_Find =>
                  Open_Find;
               when Platform.Find_Next =>
                  if Find_Active or else
                    CuBit.UI.Editor.Length (Find_Query) > 0
                  then
                     Find_Next_Query;
                  else
                     Open_Find;
                  end if;
               when Platform.Escape =>
                  if Find_Active then
                     Find_Active := False;
                  else
                     Source_Histories.Break_Sequence (Source_History);
                     Collapse_Source_Cursors;
                     Reveal_Source_Cursor;
                  end if;
               when Platform.Undo =>
                  if not Find_Active and then
                    Source_Histories.Can_Undo (Source_History)
                  then
                     Source_Histories.Undo
                       (Source_History, Source, Source_Cursors);
                     Source_Syntax := CCL.Language.Views.Detect
                       (CuBit.UI.Editor.Documents.Content (Source));
                     Invalidate_Run_Result;
                     Reveal_Source_Cursor;
                  end if;
               when Platform.Redo =>
                  if not Find_Active and then
                    Source_Histories.Can_Redo (Source_History)
                  then
                     Source_Histories.Redo
                       (Source_History, Source, Source_Cursors);
                     Source_Syntax := CCL.Language.Views.Detect
                       (CuBit.UI.Editor.Documents.Content (Source));
                     Invalidate_Run_Result;
                     Reveal_Source_Cursor;
                  end if;
               when Platform.Open_Source =>
                  Open_Source;
               when Platform.Save_Source =>
                  Save_Source;
               when Platform.Run_Source =>
                  if (Modifiers and 2) /= 0 then
                     Compile_Source;
                     if Has_Verified and VM_Has_State and CCL_Execution.Can_Replace then Start_Bytecode; end if;
                  else Run_Source; end if;
               when Platform.Pointer_Hover =>
                  if Current_Hover_Target /= Previous_Hover then
                     Needs_Pointer_Feedback := True;
                  end if;
               when others => null;
            end case;
            end if;
      end Handle_Input;

      procedure Work is
      begin
            declare
               Ran : Boolean;
               Outcome : CCL.Language.Interpretation_Result;
            begin
               Dispatch_Button (Live_Button, Granted_Interfaces, Live_Host, Ran, Outcome);
               if Ran then
                  Set_Result ("Button: " & CCL.Sessions.Result_Image (Outcome));
                  Needs_Render := True;
                  REPL_Only_Render := False;
                  Dialog_Background_Dirty := True;
               end if;
            end;
            declare
               Desired : constant Integer_32 := Desired_Pointer_Cursor;
            begin
               if Desired /= Last_Pointer_Cursor then
                  CCL_Window.Set_Cursor (Handle, Desired);
                  Last_Pointer_Cursor := Desired;
               end if;
            end;
            if Active_Source_Scrollbar /= No_Scrollbar and then
              (CuBit.UI.State.Active_Scrollbar_Part (Workbench_UI) =
                 CuBit.UI.Scrollbar_Decrement or else
               CuBit.UI.State.Active_Scrollbar_Part (Workbench_UI) =
                 CuBit.UI.Scrollbar_Increment) and then
              Next_Scrollbar_Repeat /= 0 and then
              CCL_Window.Ticks >= Next_Scrollbar_Repeat
            then
               Needs_Render := True;
               declare
                  Moving_Back : constant Boolean :=
                    CuBit.UI.State.Active_Scrollbar_Part (Workbench_UI) =
                      CuBit.UI.Scrollbar_Decrement;
                  Old_Value, New_Value, Maximum_Value : Natural;
               begin
                  if Active_Source_Scrollbar = Vertical_Scrollbar then
                     Old_Value :=
                       CuBit.UI.Editor.Viewports.First_Line (Source_View);
                     Maximum_Value := Natural'Max
                       (1, CuBit.UI.Editor.Documents.Line_Count (Source) -
                          Natural'Min
                            (CuBit.UI.Editor.Documents.Line_Count (Source),
                             CuBit.UI.Editor.Viewports.Line_Capacity
                               (Source_View)) + 1);
                     New_Value := Old_Value;
                     CuBit.UI.Apply_Wheel_Scroll
                       (New_Value, 1, Maximum_Value,
                        (if Moving_Back then 1 else -1), 1);
                     if New_Value /= Old_Value then
                        CuBit.UI.Editor.Viewports.Scroll_Lines
                          (Source_View,
                           Integer (New_Value) - Integer (Old_Value),
                           CuBit.UI.Editor.Documents.Line_Count (Source));
                     end if;
                  else
                     Old_Value :=
                       CuBit.UI.Editor.Viewports.First_Column (Source_View);
                     Maximum_Value := Natural'Max
                       (1, Maximum_Source_Columns -
                          Natural'Min
                            (Maximum_Source_Columns,
                             CuBit.UI.Editor.Viewports.Column_Capacity
                               (Source_View)) + 1);
                     New_Value := Old_Value;
                     CuBit.UI.Apply_Wheel_Scroll
                       (New_Value, 1, Maximum_Value,
                        (if Moving_Back then 1 else -1), 1);
                     if New_Value /= Old_Value then
                        CuBit.UI.Editor.Viewports.Scroll_Columns
                          (Source_View,
                           Integer (New_Value) - Integer (Old_Value),
                           Maximum_Source_Columns);
                     end if;
                  end if;
                  if New_Value /= Old_Value then
                     Next_Scrollbar_Repeat :=
                       CCL_Window.Ticks + SCROLL_REPEAT_INTERVAL;
                  else
                     Active_Source_Scrollbar := No_Scrollbar;
                     Next_Scrollbar_Repeat := 0;
                  end if;
               end;
            end if;
            declare Changed : Boolean; begin
               CCL_Execution.Take_Changed (Changed);
               if Changed and VM_Has_State then
                  Advance_Bytecode (0);
                  Needs_Render := True;
                  REPL_Only_Render := False;
                  Dialog_Background_Dirty := True;
               end if;
            end;
            if VM_Continuous and then not CCL_Execution.Waiting_For_IO and then
              not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
            then
               Needs_Render := True;
               declare
                  Current_PC : constant CCL.VM.Instruction_Index :=
                    VM_Snapshot.Instruction;
               begin
                  if Breakpoints (Current_PC) and then
                    not Ignore_Current_Breakpoint
                  then
                     VM_Continuous := False;
                     VM_Step_Over_Active := False;
                     Breakpoint_Paused := True;
                     Set_Result
                       ("breakpoint at PC" &
                        Natural'Image (Natural (Current_PC)));
                  else
                     Ignore_Current_Breakpoint := False;
                     Advance_Bytecode (1);
                     if VM_Step_Over_Active and then
                       (VM_Snapshot.Terminal or else VM_Snapshot.Waiting or else
                        CCL.VM.Program_Length (VM_Snapshot.Instruction) >=
                          Step_Over_End)
                     then
                        VM_Continuous := False;
                        VM_Step_Over_Active := False;
                        if not VM_Snapshot.Terminal and then
                          not VM_Snapshot.Waiting
                        then
                           Set_Result ("step over complete");
                        end if;
                     end if;
                  end if;
               end;
            end if;
            Prepare_Surface;
            if not Running then return; end if;
            declare
               Updated : Boolean;
            begin
               Pump_Live (Live_Program, Visible_Interfaces, Granted_Interfaces, Live_Host, Updated);
               if Updated and then CCL.Periodic_Programs.State (Live_Program) =
                 CCL.Periodic_Programs.Faulted
               then
                  Needs_Render := True;
                  REPL_Only_Render := False;
                  Dialog_Background_Dirty := True;
                  CCL_Desktop_Platform.Live_Label_Changed (CCL_Desktop_Platform.Faulted);
               elsif Updated and then CCL.Periodic_Programs.Completed_Runs (Live_Program) <= 2 then
                  CCL_Desktop_Platform.Live_Label_Changed (CCL_Desktop_Platform.Sampled);
               end if;
               if Updated and then REPL_Only_Render then
                  REPL_Only_Render := False;
               end if;
               if Updated and then not Needs_Render and then
                 not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
               then
                  Note_Damage (Live_Label_Bounds);
               end if;
            end;
            if CCL.UI_Buttons.Changed (Live_Button) and then
              not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
            then
               --  Restore both the previous and current label positions.
               declare Area : constant CuBit.UI.Rect :=
                 (HANDLER_X, TOOL_TOP, Canvas.width - HANDLER_X - LIVE_RIGHT_MARGIN, TOOL_SIZE); begin
                  Note_Damage (Area);
               end;
               Needs_Render := True; -- also update Stop's enabled state
               REPL_Only_Render := False;
            end if;
            if CCL.UI_Labels.Changed (Live_Host.Label) and then
              not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
            then
               Note_Damage (Live_Label_Bounds);
            end if;
            if Help.Changed (Live_Help) then
               declare
                  Damage : CuBit.UI.Rect;
               begin
                  Tooltips.Dismiss (Tip, Damage);
                  Note_Tip (Damage);
               end;
               Dialog_Background_Dirty := True;
               Note_Damage ((HANDLER_X, TOOL_TOP, Canvas.width - HANDLER_X - LIVE_RIGHT_MARGIN, TOOL_SIZE));
            end if;
            if CCL_Icon_View.Changed (Live_Icon) then
               Dialog_Background_Dirty := True;
               if not CuBit.UI.File_Dialogs.Is_Open (File_Dialog) then
                  --  Only a width change moves the neighbouring Output pane.
                  if Icon_Bounds.w > 0 and then Icon_Bounds.w = CCL_Icon_View.Width (Live_Icon) then
                     Note_Damage (Icon_Bounds);
                  else
                     Note_Damage (Output_Area);
                  end if;
               end if;
            end if;
            if CCL.UI_Outputs.Changed (Live_Host.Output) then
               Dialog_Background_Dirty := True;
               if not CuBit.UI.File_Dialogs.Is_Open (File_Dialog) then
                  Note_Damage (Output_Bounds);
               end if;
            end if;
            if Needs_Render then
               declare
                  Damage : CuBit.UI.Rect :=
                    (if Needs_Render then (0, 0, Canvas.width, Canvas.height) else (0, 0, 0, 0));
               begin
                  if Needs_Render and then REPL_Visible and then REPL_Only_Render and then
                    not REPL_Full_Render and then not CuBit.UI.File_Dialogs.Is_Open (File_Dialog)
                  then
                     Damage := REPL_Bounds;
                  elsif Needs_Render and then CuBit.UI.File_Dialogs.Is_Open (File_Dialog) and then
                    not Dialog_Background_Dirty
                  then
                     Damage := CuBit.UI.File_Dialogs.Bounds (Canvas.width, Canvas.height);
                  end if;
                  Note_Damage (Damage);
               end;
               Needs_Render := False;
               REPL_Only_Render := False;
               REPL_Full_Render := False;
               Needs_Pointer_Feedback := False;
            elsif Needs_Pointer_Feedback then
               Note_Damage (Inspector_Splitter);
               Note_Damage (Disassembly_Splitter);
               Note_Damage ((0, Canvas.height - STATUS_HEIGHT, Canvas.width, STATUS_HEIGHT));
               Needs_Pointer_Feedback := False;
            end if;
            if Active_Source_Scrollbar /= No_Scrollbar and then
              Next_Scrollbar_Repeat = 0 and then
              (CuBit.UI.State.Active_Scrollbar_Part (Workbench_UI) =
                 CuBit.UI.Scrollbar_Decrement or else
               CuBit.UI.State.Active_Scrollbar_Part (Workbench_UI) =
                 CuBit.UI.Scrollbar_Increment)
            then
               Next_Scrollbar_Repeat :=
                 CCL_Window.Ticks + SCROLL_REPEAT_DELAY;
            end if;
            if not CuBit.UI.Is_Empty (Menu_Repair) then
               Note_Damage (Menu_Repair);
               Menu_Repair := (others => 0);
            end if;
            declare
               Tip_Damage : CuBit.UI.Rect;
            begin
               Tooltips.Tick (Tip, Tips, CCL_Window.Ticks, Tip_Damage);
               Note_Tip (Tip_Damage);
               if not CuBit.UI.Is_Empty (Tip_Repair) then
                  Note_Damage (Tip_Repair);
                  Tip_Repair := (others => 0);
               end if;
            end;
      end Work;

      function Take_Damage return CuBit.UI.Rect is
         Area : constant CuBit.UI.Rect := Pending_Damage;
      begin
         Pending_Damage := (others => 0);
         return Area;
      end Take_Damage;

      --  Everything the window shows, clipped to Area (Paint's full repair).
      procedure Draw (Target : in out CuBit.UI.Canvas; Area : CuBit.UI.Rect) is
         pragma Unreferenced (Area);
      begin
         Canvas := Target;
         Set_Tooltips;
         Render;
         Draw_Menus;
         if Messages.Is_Open (Help_Dialog) then
            Messages.Draw (Canvas, Help_Dialog, (0, 0, Canvas.width, Canvas.height), Colors, Pointer_X, Pointer_Y);
         elsif (not REPL_Visible or else CuBit.UI.Point_In_Rect (Pointer_X, Pointer_Y, Help_Bounds))
           and then not CuBit.UI.File_Dialogs.Is_Open (File_Dialog) and then not Menus.Is_Open (Menu)
         then
            Tooltips.Draw (Canvas, Tip, Tips, (0, 0, Canvas.width, Canvas.height), Colors);
         end if;
         Target := Canvas;
      end Draw;

      --  The live program, tooltips and scrollbar repeat; now when the VM
      --  or a button has runnable work.
      function Wake_At return Unsigned_64 is
         Wakeup : Unsigned_64 :=
           Unsigned_64'Min (CCL.Periodic_Programs.Next_Deadline (Live_Program), Tooltips.Next_Deadline (Tip));
      begin
         if (VM_Continuous and not CCL_Execution.Waiting_For_IO) or else
           CCL.UI_Buttons.Pending (Live_Button) > 0
         then
            return CCL_Window.Ticks;
         end if;
         if Active_Source_Scrollbar /= No_Scrollbar and then
           Next_Scrollbar_Repeat /= 0 and then
           CuBit.UI.State.Active_Scrollbar_Part (Workbench_UI) in
             CuBit.UI.Scrollbar_Decrement | CuBit.UI.Scrollbar_Increment
         then
            Wakeup := Unsigned_64'Min (Wakeup, Next_Scrollbar_Repeat);
         end if;
         return (if Wakeup = Unsigned_64'Last then 0 else Wakeup);
      end Wake_At;

      function Is_Running return Boolean is (Running);

      procedure Event_Loop is new Platform.Run_Window
        (Handle => Handle_Input, Work => Work, Take_Damage => Take_Damage, Draw => Draw,
         Wake_At => Wake_At, Running => Is_Running);
   begin
      if not Running then raise Program_Error; end if;
      Prepare_Surface;
      if not Running then raise Program_Error; end if;
      Event_Loop (Handle);
      CCL.Periodic_Programs.Stop (Live_Program);
      CCL.UI_Buttons.Close (Live_Button);
      CCL_Execution.Stop;
      CCL_Window.Close (Handle);
   end;
end Run;
end CCL_Workbench;
