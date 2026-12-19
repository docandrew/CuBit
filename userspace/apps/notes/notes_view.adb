------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Notes_View: calm, uncluttered 2-pane direct-edit
--  Markdown notebook with automatic cross-note To-Do checkboxes and @due(...)
--  badges, built strictly on standard 3D-beveled CuBit.UI widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.UI.Icons;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Notes_View is
   package Keys    renames CuBit.Keys;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   use type Keys.Key, Controls.Pointer_Action, Dialogs.Answer, State.Widget_ID,
            M.Sidebar_Mode, M.Block_Kind, M.Notebook_Kind;

   --  Disjoint Control_IDs.
   ID_BTN_NEW        : constant Controls.Control_ID := 10;
   ID_SEARCH_FIELD   : constant Controls.Control_ID := 11;
   ID_BTN_TODO       : constant Controls.Control_ID := 12;
   ID_BTN_SAVE       : constant Controls.Control_ID := 13;
   ID_BTN_DELETE     : constant Controls.Control_ID := 14;
   ID_BTN_CLEAR_DONE : constant Controls.Control_ID := 15;
   ID_SPLIT_MAIN     : constant Controls.Control_ID := 20;
   ID_SIDEBAR_SEG    : constant Controls.Control_ID := 25; -- 25..26
   ID_SIDEBAR_SURF   : constant Controls.Control_ID := 28;
   ID_BLOCK_EDITOR   : constant Controls.Control_ID := 30;
   ID_DOC_SCROLL     : constant Controls.Control_ID := 35;
   ID_COL_BASE       : constant Tables.Column_ID_Base := 100; -- 100..115
   ID_NB_COMBO       : constant Combo.ID_Base := 200;         -- 200..266
   ID_TMPL_COMBO     : constant Combo.ID_Base := 300;         -- 300..366
   ID_DUE_COMBO      : constant Combo.ID_Base := 400;         -- 400..466
   ID_MENU_BASE      : constant Menus.ID_Base := 500;         -- 500..572
   ID_BLOCK_CHK_BASE : constant Controls.Control_ID := 600;   -- 600..727 (128 blocks)

   MENU_HEIGHT       : constant Positive := 24;
   CMD_NEW           : constant Natural := 1;
   CMD_TODO          : constant Natural := 2;
   CMD_SAVE          : constant Natural := 3;
   CMD_COPY          : constant Natural := 4;
   CMD_DELETE        : constant Natural := 5;
   CMD_CLOSE         : constant Natural := 6;
   CMD_VIEW_NOTES    : constant Natural := 10;
   CMD_VIEW_TODOS    : constant Natural := 11;
   CMD_CLEAR_DONE    : constant Natural := 12;

   M_FILE_TXT        : aliased constant String := "File";
   M_VIEW_TXT        : aliased constant String := "View";
   MI_NEW_TXT        : aliased constant String := "New Note";
   MI_TODO_TXT       : aliased constant String := "Add To-Do";
   MI_SAVE_TXT       : aliased constant String := "Save All";
   MI_COPY_TXT       : aliased constant String := "Copy as Markdown";
   MI_DEL_TXT        : aliased constant String := "Delete Note...";
   MI_CLOSE_TXT      : aliased constant String := "Close";
   MI_CLEAR_TXT      : aliased constant String := "Clear Checked Items";
   CHORD_CLOSE       : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   SEG_NOTES_TXT : aliased constant String := "Notes";
   SEG_TODOS_TXT : aliased constant String := "To-Dos";
   SIDEBAR_LABELS : constant Widgets.Tab_Title_List (1 .. 2) :=
     [SEG_NOTES_TXT'Access, SEG_TODOS_TXT'Access];

   NB_ALL_TXT  : aliased constant String := "All Notebooks";
   NB_PER_TXT  : aliased constant String := "Personal";
   NB_WRK_TXT  : aliased constant String := "Work";
   NB_IDE_TXT  : aliased constant String := "Ideas";
   NB_VLT_TXT  : aliased constant String := "Vault";

   TMPL_HDR_TXT  : aliased constant String := "+ Template";
   TMPL_GROC_TXT : aliased constant String := "Grocery List";
   TMPL_MEAL_TXT : aliased constant String := "Weekly Meal Plan";
   TMPL_PACK_TXT : aliased constant String := "Travel Packing";
   TMPL_ERR_TXT  : aliased constant String := "Errands Checklist";
   TMPL_MTG_TXT  : aliased constant String := "Meeting Notes";

   DUE_HDR_TXT   : aliased constant String := "+ Due";
   DUE_TODAY_TXT : aliased constant String := "Today";
   DUE_TMRW_TXT  : aliased constant String := "Tomorrow";
   DUE_MON_TXT   : aliased constant String := "Next Monday";
   DUE_3D_TXT    : aliased constant String := "In 3 Days";
   DUE_WEEK_TXT  : aliased constant String := "Next Week";
   DUE_CLEAR_TXT : aliased constant String := "Clear Due Date";

   CHORD_NEW   : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.N);
   CHORD_TODO  : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.T);
   CHORD_SAVE  : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.S);
   CHORD_FIND  : constant Keys.Chord := Keys."+" (Keys.Slash);

   ROW_HEIGHT     : constant Positive := Metrics.Default_Row_Height;
   HEADER_HEIGHT  : constant Positive := Metrics.Header_Height;
   CONTROL_HEIGHT : constant Positive := Metrics.Default_Button_Height;
   STATUS_HEIGHT  : constant Positive := Metrics.Header_Height;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   function Notebook_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 5;
      Def.Choices (1) := (Caption => NB_ALL_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => NB_PER_TXT'Access, Enabled => True);
      Def.Choices (3) := (Caption => NB_WRK_TXT'Access, Enabled => True);
      Def.Choices (4) := (Caption => NB_IDE_TXT'Access, Enabled => True);
      Def.Choices (5) := (Caption => NB_VLT_TXT'Access, Enabled => True);
      return Def;
   end Notebook_Combo_Model;

   function Template_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 6;
      Def.Choices (1) := (Caption => TMPL_HDR_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => TMPL_GROC_TXT'Access, Enabled => True);
      Def.Choices (3) := (Caption => TMPL_MEAL_TXT'Access, Enabled => True);
      Def.Choices (4) := (Caption => TMPL_PACK_TXT'Access, Enabled => True);
      Def.Choices (5) := (Caption => TMPL_ERR_TXT'Access, Enabled => True);
      Def.Choices (6) := (Caption => TMPL_MTG_TXT'Access, Enabled => True);
      return Def;
   end Template_Combo_Model;

   function Due_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 7;
      Def.Choices (1) := (Caption => DUE_HDR_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => DUE_TODAY_TXT'Access, Enabled => True);
      Def.Choices (3) := (Caption => DUE_TMRW_TXT'Access, Enabled => True);
      Def.Choices (4) := (Caption => DUE_MON_TXT'Access, Enabled => True);
      Def.Choices (5) := (Caption => DUE_3D_TXT'Access, Enabled => True);
      Def.Choices (6) := (Caption => DUE_WEEK_TXT'Access, Enabled => True);
      Def.Choices (7) := (Caption => DUE_CLEAR_TXT'Access, Enabled => True);
      return Def;
   end Due_Combo_Model;

   procedure Sync_Block_Editor (V : in out View_State) is
      Accepted : Boolean := False;
   begin
      if M.Has_Selected_Note (V.Model) then
         declare
            Slot : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
         begin
            if V.Model.Active_Block in 1 .. V.Model.Notes (Slot).Block_Total then
               Block_Edits.Initialize
                 (V.Block_Edit,
                  M.Block_Edit_String (V.Model.Notes (Slot).Blocks (V.Model.Active_Block)),
                  Accepted);
               return;
            end if;
         end;
      end if;
      Block_Edits.Initialize (V.Block_Edit, "", Accepted);
   end Sync_Block_Editor;

   procedure Initialize (V : out View_State; Seed_Examples : Boolean := True) is
      Accepted : Boolean := False;
      NB_Def   : constant Combo.Model := Notebook_Combo_Model;
   begin
      M.Initialize (V.Model, Seed_Examples => Seed_Examples);
      Search_Edits.Initialize (V.Search_Edit, "", Accepted);
      Block_Edits.Initialize (V.Block_Edit, "", Accepted);
      pragma Unreferenced (Accepted);

      V.Focus := Focus_Block;
      V.Block_Editing := False;
      V.Split_Pos := 324;
      V.Split_Sized := False;
      V.Hovered_Row := 0;
      V.Block_Rect_Num := 0;
      V.Doc_Scroll := 0;
      V.Doc_Content_H := 0;
      V.Doc_View_H := 0;
      V.Doc_Viewport := (others => 0);
      V.Scroll_To_Active := False;
      V.Pointer_X := 0;
      V.Pointer_Y := 0;
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := 0;
      V.Last_Bounds := (others => 0);

      --  Sidebar Notes Table: Title | Updated
      V.Note_Columns.Count := 2;
      V.Note_Columns.Flexible := 1;
      V.Note_Columns.Cell_Padding := 6;
      V.Note_Columns.Width (1 .. 2) := [216, 86];
      V.Note_Columns.Minimum (1 .. 2) := [120, 84];

      --  Sidebar To-Dos Table: Task | Due
      V.Todo_Columns.Count := 2;
      V.Todo_Columns.Flexible := 1;
      V.Todo_Columns.Cell_Padding := 6;
      V.Todo_Columns.Width (1 .. 2) := [176, 98];
      V.Todo_Columns.Minimum (1 .. 2) := [110, 78];

      Combo.Set_Selection (V.Notebook_Combo, NB_Def, 1);
      Combo.Set_Selection (V.Template_Combo, Template_Combo_Model, 1);
      Combo.Set_Selection (V.Due_Combo, Due_Combo_Model, 1);
      Sync_Block_Editor (V);
   end Initialize;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice_Buf'Length);
   begin
      V.Notice_Len := N;
      V.Notice_Buf := [others => ' '];
      if N > 0 then
         V.Notice_Buf (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   function Count_Wrapped_Lines (W : Natural; Text : String) return Positive is
      Pos   : Natural := Text'First;
      Lines : Natural := 0;
   begin
      if Text'Length = 0 or else W < 24 then
         return 1;
      end if;
      while Pos <= Text'Last loop
         declare
            Last_Fit   : Natural := Pos;
            Last_Space : Natural := 0;
         begin
            for I in Pos .. Text'Last loop
               if UI.UI_Text_Width (Text (Pos .. I)) <= W then
                  Last_Fit := I;
                  if Text (I) = ' ' then
                     Last_Space := I;
                  end if;
               else
                  exit;
               end if;
            end loop;
            declare
               Line_End : constant Natural :=
                 (if Last_Fit < Text'Last and then Last_Space > Pos then Last_Space - 1 else Last_Fit);
            begin
               Lines := Lines + 1;
               Pos := Line_End + 1;
               while Pos <= Text'Last and then Text (Pos) = ' ' loop
                  Pos := Pos + 1;
               end loop;
            end;
         end;
      end loop;
      return Positive'Max (1, Lines);
   end Count_Wrapped_Lines;

   --  Clean word-wrapped paragraph renderer supporting scrolled (signed) Y.
   procedure Draw_Wrapped_Paragraph
     (C       : UI.Canvas;
      X       : Natural;
      Y_Int   : Integer;
      W       : Natural;
      Min_Y   : Integer;
      Max_Y   : Integer;
      Text    : String;
      FG      : UI.Color;
      Lines   : out Natural)
   is
      Line_H : constant Integer := Integer (UI.UI_Text_Height + 4);
      Pos    : Natural := Text'First;
      Cur_Y  : Integer := Y_Int;
   begin
      Lines := 0;
      if Text'Length = 0 or else W < 24 then
         Lines := 1;
         return;
      end if;
      while Pos <= Text'Last loop
         declare
            Last_Fit   : Natural := Pos;
            Last_Space : Natural := 0;
         begin
            for I in Pos .. Text'Last loop
               if UI.UI_Text_Width (Text (Pos .. I)) <= W then
                  Last_Fit := I;
                  if Text (I) = ' ' then
                     Last_Space := I;
                  end if;
               else
                  exit;
               end if;
            end loop;
            declare
               Line_End : constant Natural :=
                 (if Last_Fit < Text'Last and then Last_Space > Pos then Last_Space - 1 else Last_Fit);
            begin
               if Cur_Y + Line_H >= Min_Y and then Cur_Y <= Max_Y and then Cur_Y >= 0 then
                  UI.Draw_UI_Text_Transparent (C, X, Natural (Cur_Y), Text (Pos .. Line_End), FG);
               end if;
               Lines := Lines + 1;
               Cur_Y := Cur_Y + Line_H;
               Pos := Line_End + 1;
               while Pos <= Text'Last and then Text (Pos) = ' ' loop
                  Pos := Pos + 1;
               end loop;
            end;
         end;
      end loop;
      if Lines = 0 then
         Lines := 1;
      end if;
   end Draw_Wrapped_Paragraph;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 9;
      Mdl.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.N), Mnemonic => 'N', Command => CMD_NEW, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_TODO_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.T), Mnemonic => 'T', Command => CMD_TODO, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_SAVE_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.S), Mnemonic => 'S', Command => CMD_SAVE, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_COPY_TXT'Access, Mnemonic => 'C', Command => CMD_COPY, others => <>);
      Mdl.Items (5) := (Parent => 1, Caption => MI_DEL_TXT'Access, Hint => Keys."+" (Keys.Delete), Mnemonic => 'D', Command => CMD_DELETE, Separator => True, others => <>);
      Mdl.Items (6) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => SEG_NOTES_TXT'Access, Mnemonic => 'N', Command => CMD_VIEW_NOTES, Checked => V.Model.Sidebar = M.Mode_Notes, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => SEG_TODOS_TXT'Access, Mnemonic => 'T', Command => CMD_VIEW_TODOS, Checked => V.Model.Sidebar = M.Mode_Todos, Separator => True, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => MI_CLEAR_TXT'Access, Mnemonic => 'C', Command => CMD_CLEAR_DONE, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Dispatch_Menu_Command
     (V      : in out View_State;
      Cmd    : Natural;
      Action : out Host_Action)
   is
      Created : M.Note_Count := 0;
   begin
      Action := Action_None;
      case Cmd is
         when CMD_NEW =>
            M.Create_Note (V.Model, "Untitled Note", M.NB_Personal, "Just now", Created);
            if Created > 0 then
               V.Model.Sidebar := M.Mode_Notes;
               V.Focus := Focus_Block;
               V.Block_Editing := True;
               Sync_Block_Editor (V);
               Set_Notice (V, "Created new note.");
            end if;
         when CMD_TODO =>
            if M.Has_Selected_Note (V.Model) then
               declare
                  Blk : M.Block_Count := V.Model.Active_Block;
               begin
                  M.Convert_Or_Insert_Todo (V.Model, M.Selected_Note_Slot (V.Model), Blk);
                  V.Model.Active_Block := Blk;
                  V.Focus := Focus_Block;
                  V.Block_Editing := True;
                  Sync_Block_Editor (V);
                  Action := Action_Publish_Todos;
               end;
            end if;
         when CMD_SAVE =>
            Action := Action_Save_Notes;
         when CMD_COPY =>
            Action := Action_Copy_Note;
         when CMD_DELETE =>
            if M.Has_Selected_Note (V.Model) then
               Dialogs.Open
                 (V.Confirm_Delete, Dialogs.Confirm,
                  "Delete Note?",
                  "Delete '" & M.Note_Title (V.Model.Notes (M.Selected_Note_Slot (V.Model))) &
                  "' and remove its tasks from To-Dos?");
               Dialogs.Layout (V.Confirm_Delete, V.Last_Bounds);
            end if;
         when CMD_CLOSE =>
            Action := Action_Close;
         when CMD_VIEW_NOTES =>
            V.Model.Sidebar := M.Mode_Notes;
         when CMD_VIEW_TODOS =>
            V.Model.Sidebar := M.Mode_Todos;
         when CMD_CLEAR_DONE =>
            if M.Has_Selected_Note (V.Model) then
               declare
                  Removed : Natural := 0;
               begin
                  M.Clear_Checked_Blocks (V.Model, M.Selected_Note_Slot (V.Model), Removed);
                  if Removed > 0 then
                     Sync_Block_Editor (V);
                     Set_Notice (V, "Cleared checked list items.");
                     Action := Action_Publish_Todos;
                  end if;
               end;
            end if;
         when others =>
            null;
      end case;
   end Dispatch_Menu_Command;

   procedure Render
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Action  : out Host_Action)
   is
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      TB_H        : constant Natural := CONTROL_HEIGHT + 12;
      Toolbar_Bar : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         Natural'Min (TB_H, (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0)));
      Body_Top    : constant Natural := Menu_Rect.h + Toolbar_Bar.h;
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Body_Top, Bounds.w,
         (if Bounds.h > Body_Top then Bounds.h - Body_Top else 0));
      Outer_Box   : constant Stacks.Box := Stacks.To_Box (Body_Bounds);
      Inner_Box   : constant Stacks.Box := Stacks.Inset (Outer_Box, 12, 10);
      Root_V      : Stacks.VStack := Stacks.Make_VStack (Inner_Box, Gap => Metrics.Space_M);
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Body_Box    : Stacks.Box;
      Status_Rect : UI.Rect;
      Split_Dam   : constant UI.Rect := Bounds;

      NB_Def      : constant Combo.Model := Notebook_Combo_Model;
      NB_Rect     : UI.Rect := (others => 0);
      Tmpl_Def    : constant Combo.Model := Template_Combo_Model;
      Tmpl_Rect   : UI.Rect := (others => 0);
      Due_Def     : constant Combo.Model := Due_Combo_Model;
      Due_Rect    : UI.Rect := (others => 0);
      Left_Pane   : UI.Rect;
      Right_Pane  : UI.Rect;

      procedure Draw_V_Divider (X, Y, H : Natural) is
      begin
         if H > 6 then
            UI.Fill_Rect (C, (X, Y + 3, 1, H - 6), Colors.shadow);
            UI.Fill_Rect (C, (X + 1, Y + 3, 1, H - 6), Colors.highlight);
         end if;
      end Draw_V_Divider;
   begin
      Action := Action_None;
      V.Last_Bounds := Bounds;
      V.Block_Rect_Num := 0;
      Combo.Sync_Selection (V.Notebook_Combo, NB_Def, V.Model.Notebook_Filter + 1);

      if Bounds.w < 160 or else Bounds.h < 120 then
         UI.Fill_Rect (C, Bounds, Colors.panel);
         return;
      end if;

      UI.Fill_Rect (C, Bounds, Colors.panel);

      Status_Rect :=
        (x => Bounds.x,
         y => Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT),
         w => Bounds.w,
         h => Natural'Min (STATUS_HEIGHT, Bounds.h));
      if Root_V.Bottom_Y > STATUS_HEIGHT + 10 then
         Root_V.Bottom_Y := Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT + 10);
      end if;

      -------------------------------------------------------------------------
      --  1. Framed 3D Toolbar Strip (Create | Search & Filter | Actions)
      -------------------------------------------------------------------------
      Widgets.Toolbar (C, Toolbar_Bar, Colors);
      declare
         TB_Inner   : constant Stacks.Box :=
           Stacks.Inset (Stacks.To_Box (Toolbar_Bar), 12, 6);
         Bar_H      : Stacks.HStack := Stacks.Make_HStack (TB_Inner, Gap => 8);
         Slot       : Stacks.Box;
         Btn_R      : UI.Widget_Result;
         Created    : M.Note_Count;
         Search_Str : constant String := Search_Edits.Content (V.Search_Edit);
         New_W      : constant Natural := Widgets.Button_Width ("     New", CHORD_NEW);
         Todo_W     : constant Natural := Widgets.Button_Width ("+ To-Do", CHORD_TODO);
         Save_W     : constant Natural := Widgets.Button_Width ("Save", CHORD_SAVE);
         NB_W       : constant Natural := Combo.Preferred_Width (NB_Def, Min_Width => 136);
      begin
         --  Group 1 (Left): New [Ctrl+N] + Template picker
         Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (New_W), Slot);
         declare
            NR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_NEW, NR, Split_Dam, Colors,
                            "     New", Btn_R, hint => CHORD_NEW);
            CuBit.UI.Icons.Draw
              (C, NR.x + 6, NR.y + (if NR.h > 16 then (NR.h - 16) / 2 else 0), CuBit.UI.Icons.Add);
         end;
         if Btn_R.activated then
            M.Create_Note (V.Model, "Untitled Note", M.NB_Personal, "Just now", Created);
            if Created > 0 then
               V.Model.Sidebar := M.Mode_Notes;
               V.Focus := Focus_Block;
               V.Block_Editing := True;
               Sync_Block_Editor (V);
               Set_Notice (V, "Created new note.");
            end if;
         end if;

         Stacks.Take_Left (Bar_H, 122, Slot);
         Tmpl_Rect := Stacks.To_Rect (Slot);

         --  Visual etched divider between Create group and Search/Filter group
         Stacks.Take_Left (Bar_H, 6, Slot);
         Draw_V_Divider (Slot.X + 2, Slot.Y, Slot.H);

         --  Group 3 (Right): + To-Do [Ctrl+T] & Save [Ctrl+S]
         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Save_W), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_SAVE, Stacks.To_Rect (Slot), Split_Dam, Colors,
                         "Save", Btn_R, hint => CHORD_SAVE);
         if Btn_R.activated then
            Action := Action_Save_Notes;
         end if;

         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Todo_W), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_TODO, Stacks.To_Rect (Slot), Split_Dam, Colors,
                         "+ To-Do", Btn_R, hint => CHORD_TODO);
         if Btn_R.activated and then M.Has_Selected_Note (V.Model) then
            declare
               Blk : M.Block_Count := V.Model.Active_Block;
            begin
               M.Convert_Or_Insert_Todo (V.Model, M.Selected_Note_Slot (V.Model), Blk);
               V.Model.Active_Block := Blk;
            end;
            V.Focus := Focus_Block;
            V.Block_Editing := True;
            Sync_Block_Editor (V);
            Action := Action_Publish_Todos;
         end if;

         --  Visual etched divider between Search/Filter group and Actions group
         Stacks.Take_Right (Bar_H, 6, Slot);
         Draw_V_Divider (Slot.X + 2, Slot.Y, Slot.H);

         --  Group 2 (Center): Search field + Notebook filter combo box
         Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (NB_W), Slot);
         NB_Rect := Stacks.To_Rect (Slot);

         --  Search field fills remaining center width cleanly with 8px gap from Notebook combo
         Slot := Stacks.Remaining_H (Bar_H);
         if Slot.W > 8 then
            Slot.W := Slot.W - 8;
         end if;
         declare
            Display : constant String :=
              (if Search_Str'Length > 0 or else V.Focus = Focus_Search
               then Search_Str else "Search notes & to-dos... [/]");
         begin
            if V.Focus = Focus_Search then
               UI_St.keyboardItem := State.Widget_ID (ID_SEARCH_FIELD);
               UI_St.textCursor := Search_Edits.Cursor (V.Search_Edit) - 1;
               UI_St.textSelectionStart := Search_Edits.Selection_First (V.Search_Edit) - 1;
               UI_St.textSelectionEnd := Search_Edits.Selection_Last (V.Search_Edit) - 1;
            elsif UI_St.keyboardItem = State.Widget_ID (ID_SEARCH_FIELD) then
               UI_St.keyboardItem := State.NO_ITEM;
            end if;
            Widgets.Text_Field (C, UI_St, Map, ID_SEARCH_FIELD, Stacks.To_Rect (Slot),
                                Split_Dam, Colors, Display, Btn_R);
         end;
      end;

      -------------------------------------------------------------------------
      --  2. Main 2-Pane Split (Left: Notes / To-Dos Sidebar | Right: Calm Direct-Edit Page)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Main_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
      begin
         if not V.Split_Sized and then Main_R.w > 400 then
            V.Split_Pos := (Main_R.w * 28) / 100;
            V.Split_Sized := True;
         end if;
         Widgets.Split_Pane
           (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Split_Dam, Colors,
            vertical => True, position => V.Split_Pos,
            first => Left_Pane, second => Right_Pane, minFirst => 220, minSecond => 420);
      end;

      -------------------------------------------------------------------------
      --  2A. Left Sidebar: Framed Panel with Segmented Control + Clean Table
      -------------------------------------------------------------------------
      declare
         Side_In  : UI.Rect;
         Side_V   : Stacks.VStack;
         Seg_Box  : Stacks.Box;
         Tbl_Box  : Stacks.Box;
         Mode_Idx : Natural := M.Sidebar_Mode'Pos (V.Model.Sidebar);
         Mode_Chg : Boolean := False;
      begin
         Widgets.Panel (C, Left_Pane, Colors, Side_In, padding => 8);
         Side_V := Stacks.Make_VStack (Stacks.To_Box (Side_In), Gap => 8);
         Stacks.Take_Top (Side_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Seg_Box);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_SIDEBAR_SEG, Stacks.To_Rect (Seg_Box), Split_Dam, Colors,
            SIDEBAR_LABELS, Mode_Idx, Mode_Chg);
         if Mode_Chg and then Mode_Idx <= 1 then
            V.Model.Sidebar := M.Sidebar_Mode'Val (Mode_Idx);
            V.Hovered_Row := 0;
         end if;

         Tbl_Box := Stacks.Remaining_V (Side_V);
         if Tbl_Box.H > 8 then
            Tbl_Box.Y := Tbl_Box.Y + 8;
            Tbl_Box.H := Tbl_Box.H - 8;
         end if;
         declare
            TF     : constant UI.Rect := Stacks.To_Rect (Tbl_Box);
            In_T   : constant UI.Rect := (TF.x + 1, TF.y + 1,
                                          (if TF.w > 2 then TF.w - 2 else 0),
                                          (if TF.h > 2 then TF.h - 2 else 0));
            H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
            R_Area : constant UI.Rect := (In_T.x, In_T.y + H_Rect.h, In_T.w,
                                          (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
            Right_F : constant Tables.Column_Flags := [1 => False, 2 => True, others => False];
         begin
            V.Sidebar_Rows := R_Area;
            UI.Fill_Rect (C, TF, Colors.field);
            UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
            Controls.Add_Surface (Map, ID_SIDEBAR_SURF, R_Area);

            if V.Model.Sidebar = M.Mode_Notes then
               declare
                  function Title (Col : Tables.Column_Index) return String is
                    (if Col = 1 then "Title" else "Updated");
                  procedure Draw_H is new Tables.Columns_Header (Title);
               begin
                  Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Split_Dam, Colors,
                          V.Note_Columns, Right_Aligned => Right_F);
                  for R in 1 .. V.Model.Visible_Count loop
                     exit when (R - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
                     declare
                        Slot : constant M.Note_Index := M.Note_Slot_At_Row (V.Model, R);
                        Note : M.Note_Record renames V.Model.Notes (Slot);
                        RBox : constant UI.Rect := (R_Area.x, R_Area.y + (R - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
                        Sel  : constant Boolean := (R = V.Model.Selected_Row);
                        function Cell (Col : Tables.Column_Index) return String is
                          (if Col = 1
                           then M.Note_Title (Note) & (if Note.Locked then " [Vault]" else "")
                           else M.Note_Updated (Note));
                        function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                          (if Sel then Default elsif Col = 2 then Colors.muted else Default);
                        procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
                     begin
                        Draw_R (C, RBox, Colors, V.Note_Columns, Sel, R = V.Hovered_Row, Right_Aligned => Right_F);
                     end;
                  end loop;
               end;
            else
               declare
                  function Title (Col : Tables.Column_Index) return String is
                    (if Col = 1 then "To-Do (" & M.Format_Unsigned (Unsigned_64 (V.Model.Open_Todo_Total)) & " open)"
                     else "Due");
                  procedure Draw_H is new Tables.Columns_Header (Title);
               begin
                  Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Split_Dam, Colors,
                          V.Todo_Columns, Right_Aligned => Right_F);
                  for T_Idx in 1 .. V.Model.Todo_Total loop
                     exit when (T_Idx - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
                     declare
                        T    : M.Todo_Entry renames V.Model.Todos (T_Idx);
                        RBox : constant UI.Rect := (R_Area.x, R_Area.y + (T_Idx - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
                        Sel  : constant Boolean := (T_Idx = V.Model.Selected_Todo);
                        function Cell (Col : Tables.Column_Index) return String is
                          (if Col = 1
                           then (if T.Checked then "[x] " else "[ ] ") & M.Todo_Text (T)
                           else (if T.Due_Len > 0 then M.Todo_Due (T) else "-"));
                        function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                          (if Sel then Default
                           elsif T.Checked then Colors.muted
                           elsif Col = 2 and then T.Due_Len > 0 then Colors.accent
                           else Default);
                        procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
                     begin
                        Draw_R (C, RBox, Colors, V.Todo_Columns, Sel, T_Idx = V.Hovered_Row, Right_Aligned => Right_F);
                     end;
                  end loop;
               end;
            end if;
         end;
      end;

      -------------------------------------------------------------------------
      --  2B. Right Pane: Framed Document Card with Clear Metadata vs Actions
      -------------------------------------------------------------------------
      declare
         Page_Frame : constant UI.Rect := Right_Pane;
         In_P       : constant UI.Rect :=
           (Page_Frame.x + 1, Page_Frame.y + 1,
            (if Page_Frame.w > 2 then Page_Frame.w - 2 else 0),
            (if Page_Frame.h > 2 then Page_Frame.h - 2 else 0));
         Hdr_H      : constant Natural := CONTROL_HEIGHT + 16;
         Hdr_Rect   : constant UI.Rect := (In_P.x, In_P.y, In_P.w, Natural'Min (Hdr_H, In_P.h));
         Doc_Area   : constant UI.Rect :=
           (In_P.x, In_P.y + Hdr_Rect.h, In_P.w,
            (if In_P.h > Hdr_Rect.h then In_P.h - Hdr_Rect.h else 0));
      begin
         --  Sunken white page frame with clean double-edge border.
         UI.Fill_Rect (C, Page_Frame, Colors.field);
         UI.Stroke_Rect (C, Page_Frame, Colors.shadow, Colors.highlight);

         --  Framed header strip cleanly separating note metadata (left) from actions (right).
         UI.Fill_Rect (C, Hdr_Rect, Colors.panel);
         if Hdr_Rect.h > 2 then
            UI.Fill_Rect (C, (Hdr_Rect.x, Hdr_Rect.y + Hdr_Rect.h - 2, Hdr_Rect.w, 1), Colors.shadow);
            UI.Fill_Rect (C, (Hdr_Rect.x, Hdr_Rect.y + Hdr_Rect.h - 1, Hdr_Rect.w, 1), Colors.highlight);
         end if;

         if not M.Has_Selected_Note (V.Model) then
            Widgets.Label
              (C, (Doc_Area.x + 22, Doc_Area.y + 22,
                   (if Doc_Area.w > 44 then Doc_Area.w - 44 else 0), UI.UI_Text_Height + 4),
               Colors, "No notes match your search. Press Ctrl+N to create one.", muted => True);
         else
            declare
               Slot       : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
               Note       : M.Note_Record renames V.Model.Notes (Slot);
               Open_Here  : constant Natural := M.Note_Open_Todos (Note);
               Todo_Lbl   : constant String :=
                 (if Open_Here = 0 then "All done"
                  elsif Open_Here = 1 then "1 open to-do"
                  else M.Format_Unsigned (Unsigned_64 (Open_Here)) & " open to-dos");
               Saved_Lbl  : constant String := (if Note.Modified then "Modified" else "Saved");
               NB_Lbl     : constant String := M.Notebook_Label (Note.Notebook);
               Hdr_In     : constant Stacks.Box := Stacks.Inset (Stacks.To_Box (Hdr_Rect), 14, 8);
               Hdr_H_Stk  : Stacks.HStack := Stacks.Make_HStack (Hdr_In, Gap => 10);
               BBox       : Stacks.Box;
               Btn_R      : UI.Widget_Result;
               Del_W      : constant Natural := Widgets.Button_Width ("     Delete");
            begin
               --  Right: Clearly separated clickable action buttons (Delete, Clear Done).
               Stacks.Take_Right (Hdr_H_Stk, Stacks.Layout_Coord (Del_W), BBox);
               declare
                  DR : constant UI.Rect := Stacks.To_Rect (BBox);
               begin
                  Widgets.Button (C, UI_St, Map, ID_BTN_DELETE, DR, Split_Dam, Colors,
                                  "     Delete", Btn_R);
                  CuBit.UI.Icons.Draw
                    (C, DR.x + 6, DR.y + (if DR.h > 16 then (DR.h - 16) / 2 else 0), CuBit.UI.Icons.Trash);
               end;
               if Btn_R.activated then
                  Dialogs.Open
                    (V.Confirm_Delete, Dialogs.Confirm,
                     "Delete Note?",
                     "Delete '" & M.Note_Title (Note) & "' and remove its tasks from To-Dos?");
                  Dialogs.Layout (V.Confirm_Delete, Bounds);
               end if;

               if M.Note_Checked_Todos (Note) > 0 then
                  declare
                     Clr_W   : constant Natural := Widgets.Button_Width ("Clear Done");
                     Removed : Natural := 0;
                  begin
                     Stacks.Take_Right (Hdr_H_Stk, Stacks.Layout_Coord (Clr_W), BBox);
                     Widgets.Button (C, UI_St, Map, ID_BTN_CLEAR_DONE, Stacks.To_Rect (BBox), Split_Dam, Colors,
                                     "Clear Done", Btn_R);
                     if Btn_R.activated then
                        M.Clear_Checked_Blocks (V.Model, Slot, Removed);
                        if Removed > 0 then
                           Sync_Block_Editor (V);
                           Set_Notice (V, "Cleared checked list items.");
                           Action := Action_Publish_Todos;
                        end if;
                     end if;
                  end;
               end if;

               --  + Due quick-insert combo button for anchoring due dates on active line.
               Stacks.Take_Right (Hdr_H_Stk, 88, BBox);
               Due_Rect := Stacks.To_Rect (BBox);

               --  Etched vertical separator between non-interactive metadata and action buttons.
               Stacks.Take_Right (Hdr_H_Stk, 6, BBox);
               Draw_V_Divider (BBox.X + 2, BBox.Y, BBox.H);

               --  Left: Clean non-button metadata readout via Widgets.Metadata_Item
               --  and gap-aware Stacks.Fill_H so it never looks like clickable buttons.
               BBox := Stacks.Fill_H (Hdr_H_Stk);
               declare
                  MR    : constant UI.Rect := Stacks.To_Rect (BBox);
                  TC    : constant UI.Canvas := UI.With_Clip (C, MR);
                  TY    : constant Natural :=
                    MR.y + UI.Sub_Clamp (MR.h, UI.UI_Text_Height) / 2;
                  CX    : Natural := MR.x;

                  procedure Draw_Meta_Seg
                    (Text : String; Dot_Col : UI.Color; Show_Dot : Boolean; Muted : Boolean)
                  is
                     W : constant Natural := Widgets.Metadata_Width (Text, with_dot => Show_Dot);
                  begin
                     Widgets.Metadata_Item
                       (TC, (CX, MR.y, W, MR.h), Colors, Text,
                        dot_color => Dot_Col, with_dot => Show_Dot, muted => Muted);
                     CX := CX + W + 4;
                  end Draw_Meta_Seg;

                  procedure Draw_Sep is
                     Sep : constant String := " | ";
                  begin
                     UI.Draw_UI_Text_Transparent (TC, CX, TY, Sep, Colors.edge);
                     CX := CX + UI.UI_Text_Width (Sep) + 4;
                  end Draw_Sep;
               begin
                  Draw_Meta_Seg
                    (NB_Lbl,
                     (if Note.Locked then Colors.danger else Colors.accent),
                     Show_Dot => True, Muted => False);
                  Draw_Sep;
                  Draw_Meta_Seg
                    (Saved_Lbl,
                     UI.Color (16#FFD9_7706#),
                     Show_Dot => Note.Modified, Muted => not Note.Modified);
                  Draw_Sep;
                  Draw_Meta_Seg
                    (Todo_Lbl,
                     Colors.good,
                     Show_Dot => Open_Here > 0, Muted => Open_Here = 0);
               end;

               --  Render formatted direct-edit blocks inside a scrollable calm white page!
               declare
                  Pad_X    : constant Natural := 20;
                  Pad_Y    : constant Natural := 14;
                  H1_H     : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
                  H2_H     : constant Natural := UI.UI_Text_Height + 6;
                  Line_H   : constant Natural := UI.UI_Text_Height + 4;
                  Est_W    : constant Natural :=
                    (if Doc_Area.w > 2 * Pad_X + 24 then Doc_Area.w - 2 * Pad_X - 24 else 40);
                  Blk_Tops : array (M.Block_Index) of Natural := [others => 0];
                  Blk_Hs   : array (M.Block_Index) of Natural := [others => 0];
                  Total_H  : Natural := Pad_Y;
                  Viewport : UI.Rect;
                  Origin_Y : Natural := 0;
               begin
                  --  Pass 1: measure total document height & each block's Y band.
                  for B_Idx in 1 .. Note.Block_Total loop
                     declare
                        Blk       : M.Note_Block renames Note.Blocks (B_Idx);
                        Is_Active : constant Boolean := (B_Idx = V.Model.Active_Block);
                        Editing   : constant Boolean :=
                          Is_Active and then V.Block_Editing and then V.Focus = Focus_Block;
                        BH        : Natural := ROW_HEIGHT;
                     begin
                        case Blk.Kind is
                           when M.Block_Heading1 =>
                              BH := (if Editing then CONTROL_HEIGHT + 8 else H1_H + 8);
                           when M.Block_Heading2 =>
                              Total_H := Total_H + 8;
                              BH := (if Editing then CONTROL_HEIGHT + 6 else H2_H + 4);
                           when M.Block_Todo =>
                              BH := CONTROL_HEIGHT + 2;
                           when M.Block_Code =>
                              BH := (if Editing then CONTROL_HEIGHT + 6 else UI.Code_Text_Height + 10);
                           when M.Block_Paragraph =>
                              BH := (if Editing then CONTROL_HEIGHT + 6
                                     else Count_Wrapped_Lines (Est_W, M.Block_Text (Blk)) * Line_H + 6);
                        end case;
                        Blk_Tops (B_Idx) := Total_H;
                        Blk_Hs (B_Idx) := BH;
                        Total_H := Total_H + BH + 2;
                     end;
                  end loop;
                  Total_H := Total_H + Pad_Y;

                  --  Keep active/edited block scrolled into view when navigating.
                  declare
                     Vis_H : constant Natural := (if Doc_Area.h > 8 then Doc_Area.h - 8 else 1);
                  begin
                     if V.Scroll_To_Active and then V.Model.Active_Block in 1 .. Note.Block_Total then
                        declare
                           ATop : constant Natural := Blk_Tops (V.Model.Active_Block);
                           ABot : constant Natural := ATop + Blk_Hs (V.Model.Active_Block) + 10;
                        begin
                           if ATop < V.Doc_Scroll + 8 then
                              V.Doc_Scroll := (if ATop > 8 then ATop - 8 else 0);
                           elsif ABot > V.Doc_Scroll + Vis_H then
                              V.Doc_Scroll := ABot - Vis_H;
                           end if;
                        end;
                        V.Scroll_To_Active := False;
                     end if;
                  end;

                  Widgets.Scroll_Area
                    (C, UI_St, Map, ID_DOC_SCROLL, Doc_Area, Split_Dam, Colors,
                     contentHeight => Total_H, scrollY => V.Doc_Scroll,
                     viewport => Viewport, contentOriginY => Origin_Y, padding => 2);
                  V.Doc_Content_H := Total_H;
                  V.Doc_View_H := Viewport.h;
                  V.Doc_Viewport := Viewport;
                  V.Block_Rect_Num := Note.Block_Total;

                  declare
                     Doc_C  : constant UI.Canvas := UI.With_Clip (C, Viewport);
                     Doc_W  : constant Natural :=
                       (if Viewport.w > 2 * Pad_X then Viewport.w - 2 * Pad_X else 0);
                     VP_Top : constant Integer := Integer (Viewport.y);
                     VP_Bot : constant Integer := Integer (Viewport.y + Viewport.h);
                  begin
                     for B_Idx in 1 .. Note.Block_Total loop
                        V.Block_Rects (B_Idx) := (others => 0);
                        declare
                           Blk       : M.Note_Block renames Note.Blocks (B_Idx);
                           Is_Active : constant Boolean := (B_Idx = V.Model.Active_Block);
                           Blk_H     : constant Natural := Blk_Hs (B_Idx);
                           Y_Int     : constant Integer :=
                             VP_Top + Integer (Blk_Tops (B_Idx)) - Integer (V.Doc_Scroll);
                           Lines     : Natural := 1;
                        begin
                           if Y_Int + Integer (Blk_H) > VP_Top and then Y_Int < VP_Bot then
                              --  Clip cached hit rect strictly inside the scroll viewport.
                              declare
                                 Hit_Top : constant Integer := Integer'Max (VP_Top, Y_Int);
                                 Hit_Bot : constant Integer := Integer'Min (VP_Bot, Y_Int + Integer (Blk_H));
                              begin
                                 if Hit_Bot > Hit_Top and then Hit_Top >= 0 then
                                    V.Block_Rects (B_Idx) :=
                                      (Viewport.x + Pad_X - 4, Natural (Hit_Top),
                                       Doc_W + 8, Natural (Hit_Bot - Hit_Top));
                                 end if;
                              end;

                              case Blk.Kind is
                                 when M.Block_Heading1 =>
                                    if Y_Int >= 0 then
                                       if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                                          declare
                                             ER : constant UI.Rect := (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT);
                                          begin
                                             UI_St.keyboardItem := State.Widget_ID (ID_BLOCK_EDITOR);
                                             UI_St.textCursor := Block_Edits.Cursor (V.Block_Edit) - 1;
                                             UI_St.textSelectionStart := Block_Edits.Selection_First (V.Block_Edit) - 1;
                                             UI_St.textSelectionEnd := Block_Edits.Selection_Last (V.Block_Edit) - 1;
                                             Widgets.Text_Field (Doc_C, UI_St, Map, ID_BLOCK_EDITOR, ER, Split_Dam, Colors,
                                                                 Block_Edits.Content (V.Block_Edit), Btn_R);
                                          end;
                                       else
                                          UI.Draw_Styled_Text_Transparent
                                            (Doc_C, Viewport.x + Pad_X, Natural (Y_Int), M.Block_Text (Blk),
                                             Colors.text, UI.Emphasis_Face, UI.Heading_Size);
                                       end if;
                                    end if;

                                 when M.Block_Heading2 =>
                                    if Y_Int >= 0 then
                                       if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                                          declare
                                             ER : constant UI.Rect := (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT);
                                          begin
                                             UI_St.keyboardItem := State.Widget_ID (ID_BLOCK_EDITOR);
                                             UI_St.textCursor := Block_Edits.Cursor (V.Block_Edit) - 1;
                                             UI_St.textSelectionStart := Block_Edits.Selection_First (V.Block_Edit) - 1;
                                             UI_St.textSelectionEnd := Block_Edits.Selection_Last (V.Block_Edit) - 1;
                                             Widgets.Text_Field (Doc_C, UI_St, Map, ID_BLOCK_EDITOR, ER, Split_Dam, Colors,
                                                                 Block_Edits.Content (V.Block_Edit), Btn_R);
                                          end;
                                       else
                                          UI.Draw_Emphasis_Text_Transparent
                                            (Doc_C, Viewport.x + Pad_X, Natural (Y_Int), M.Block_Text (Blk), Colors.text);
                                       end if;
                                    end if;

                                 when M.Block_Todo =>
                                    if Y_Int >= 0 then
                                       declare
                                          Cur_Y   : constant Natural := Natural (Y_Int);
                                          Row_R   : constant UI.Rect := (Viewport.x + Pad_X - 4, Cur_Y, Doc_W + 8, Blk_H);
                                          Chk_Val : Boolean := Blk.Checked;
                                          Chk_ID  : constant Controls.Control_ID :=
                                            ID_BLOCK_CHK_BASE + Controls.Control_ID (B_Idx - 1);
                                          Due_S   : constant String := M.Block_Due (Blk);
                                          Due_W   : constant Natural :=
                                            (if Due_S'Length > 0 then Widgets.Badge_Width (Due_S) else 0);
                                       begin
                                          if Is_Active then
                                             UI.Fill_Rect (Doc_C, Row_R, UI.Blend (Colors.selection, Colors.field, 24));
                                          end if;
                                          if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                                             Widgets.Checkbox
                                               (Doc_C, UI_St, Map, Chk_ID,
                                                (Viewport.x + Pad_X, Cur_Y + 4,
                                                 Metrics.Default_Checkbox_Size + 4, Metrics.Default_Checkbox_Size + 2),
                                                Split_Dam, Colors, checked => Chk_Val, result => Btn_R);
                                             if Chk_Val /= Blk.Checked then
                                                M.Toggle_Block_Checked (V.Model, Slot, B_Idx);
                                                Action := Action_Publish_Todos;
                                             end if;
                                             declare
                                                FX : constant Natural := Viewport.x + Pad_X + Metrics.Default_Checkbox_Size + 10;
                                                FW : constant Natural :=
                                                  (if Doc_W > Metrics.Default_Checkbox_Size + 10
                                                   then Doc_W - Metrics.Default_Checkbox_Size - 10 else 0);
                                             begin
                                                UI_St.keyboardItem := State.Widget_ID (ID_BLOCK_EDITOR);
                                                UI_St.textCursor := Block_Edits.Cursor (V.Block_Edit) - 1;
                                                UI_St.textSelectionStart := Block_Edits.Selection_First (V.Block_Edit) - 1;
                                                UI_St.textSelectionEnd := Block_Edits.Selection_Last (V.Block_Edit) - 1;
                                                Widgets.Text_Field (Doc_C, UI_St, Map, ID_BLOCK_EDITOR,
                                                                    (FX, Cur_Y + 1, FW, CONTROL_HEIGHT),
                                                                    Split_Dam, Colors, Block_Edits.Content (V.Block_Edit), Btn_R);
                                             end;
                                          else
                                             declare
                                                Due_Reserve : constant Natural := (if Due_W > 0 then Due_W + 12 else 0);
                                                Max_Txt_W   : constant Natural :=
                                                  (if Doc_W > Due_Reserve then Doc_W - Due_Reserve else 0);
                                                Txt_W : constant Natural :=
                                                  Natural'Min
                                                    (Max_Txt_W,
                                                     Metrics.Default_Checkbox_Size + 14 + UI.UI_Text_Width (M.Block_Text (Blk)));
                                                Chk_R : constant UI.Rect :=
                                                  (Viewport.x + Pad_X, Cur_Y + 2, Txt_W, CONTROL_HEIGHT - 2);
                                             begin
                                                Widgets.Checkbox
                                                  (Doc_C, UI_St, Map, Chk_ID, Chk_R, Split_Dam, Colors,
                                                   checked => Chk_Val, result => Btn_R, label => M.Block_Text (Blk));
                                                if Chk_Val /= Blk.Checked then
                                                   M.Toggle_Block_Checked (V.Model, Slot, B_Idx);
                                                   Action := Action_Publish_Todos;
                                                end if;
                                                if Due_W > 0 then
                                                   declare
                                                      DX : constant Natural := Viewport.x + Pad_X + Txt_W + 8;
                                                      DY : constant Natural :=
                                                        Cur_Y + (if Blk_H > Metrics.Default_Badge_Height
                                                                 then (Blk_H - Metrics.Default_Badge_Height) / 2 else 0);
                                                   begin
                                                      Widgets.Badge
                                                        (Doc_C, (DX, DY, Due_W, Metrics.Default_Badge_Height),
                                                         Colors, Due_S,
                                                         (if Blk.Checked then Widgets.Badge_Neutral else Widgets.Badge_Good));
                                                   end;
                                                end if;
                                             end;
                                          end if;
                                       end;
                                    end if;

                                 when M.Block_Code =>
                                    if Y_Int >= 0 then
                                       if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                                          declare
                                             ER : constant UI.Rect := (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT);
                                          begin
                                             UI_St.keyboardItem := State.Widget_ID (ID_BLOCK_EDITOR);
                                             UI_St.textCursor := Block_Edits.Cursor (V.Block_Edit) - 1;
                                             UI_St.textSelectionStart := Block_Edits.Selection_First (V.Block_Edit) - 1;
                                             UI_St.textSelectionEnd := Block_Edits.Selection_Last (V.Block_Edit) - 1;
                                             Widgets.Text_Field (Doc_C, UI_St, Map, ID_BLOCK_EDITOR, ER, Split_Dam, Colors,
                                                                 Block_Edits.Content (V.Block_Edit), Btn_R);
                                          end;
                                       else
                                          UI.Fill_Rect (Doc_C, (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, Blk_H), Colors.panel);
                                          UI.Stroke_Rect (Doc_C, (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, Blk_H), Colors.edge, Colors.edge);
                                          UI.Draw_Code_Text_Transparent
                                            (Doc_C, Viewport.x + Pad_X + 8, Natural (Y_Int) + 5, M.Block_Text (Blk), Colors.text);
                                       end if;
                                    end if;

                                 when M.Block_Paragraph =>
                                    if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block and then Y_Int >= 0 then
                                       declare
                                          ER : constant UI.Rect := (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT);
                                       begin
                                          UI_St.keyboardItem := State.Widget_ID (ID_BLOCK_EDITOR);
                                          UI_St.textCursor := Block_Edits.Cursor (V.Block_Edit) - 1;
                                          UI_St.textSelectionStart := Block_Edits.Selection_First (V.Block_Edit) - 1;
                                          UI_St.textSelectionEnd := Block_Edits.Selection_Last (V.Block_Edit) - 1;
                                          Widgets.Text_Field (Doc_C, UI_St, Map, ID_BLOCK_EDITOR, ER, Split_Dam, Colors,
                                                              Block_Edits.Content (V.Block_Edit), Btn_R);
                                       end;
                                    else
                                       Draw_Wrapped_Paragraph
                                         (Doc_C, Viewport.x + Pad_X, Y_Int, Doc_W, VP_Top, VP_Bot,
                                          M.Block_Text (Blk), Colors.text, Lines);
                                    end if;
                              end case;
                           end if;
                        end;
                     end loop;
                  end;
               end;
            end;
         end if;
      end;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines)
      -------------------------------------------------------------------------
      declare
         Line     : SL.Line;
         Words    : constant Natural :=
           (if M.Has_Selected_Note (V.Model)
            then M.Note_Word_Count (V.Model.Notes (M.Selected_Note_Slot (V.Model))) else 0);
         Lead_Txt : constant String :=
           (if V.Notice_Len > 0
            then V.Notice_Buf (1 .. V.Notice_Len)
            else M.Format_Unsigned (Unsigned_64 (V.Model.Note_Total)) & " notes | " &
                 M.Format_Unsigned (Unsigned_64 (V.Model.Open_Todo_Total)) & " open to-dos | " &
                 M.Format_Unsigned (Unsigned_64 (Words)) & " words");
         Right_Txt : constant String := "To-Dos synced with Calendar";
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_NEW, "new");
         SL.Add_Hint (Line, CHORD_TODO, "to-do");
         SL.Add_Hint (Line, CHORD_FIND, "search");
         SL.Add_Hint (Line, CHORD_SAVE, "save");
         SL.Draw (C, Status_Rect, Colors, Lead_Txt, Line, Right_Txt);
      end;

      -------------------------------------------------------------------------
      --  4. Combo Box Popup & Delete Confirmation Modal (drawn last on top)
      -------------------------------------------------------------------------
      Combo.Draw (C, Map, V.Notebook_Combo, NB_Def, ID_NB_COMBO, NB_Rect, Colors);
      Combo.Draw (C, Map, V.Template_Combo, Tmpl_Def, ID_TMPL_COMBO, Tmpl_Rect, Colors);
      if Due_Rect.w > 0 and then Due_Rect.h > 0 then
         Combo.Draw (C, Map, V.Due_Combo, Due_Def, ID_DUE_COMBO, Due_Rect, Colors);
      end if;
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));
      if Dialogs.Is_Open (V.Confirm_Delete) then
         Dialogs.Draw (C, V.Confirm_Delete, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      end if;

      pragma Unreferenced (Damage);
   end Render;

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      K         : constant Keys.Key := Pressed.Pressed;
      Has_Ctrl  : constant Boolean := Pressed.Modifiers (Keys.Ctrl);
      Has_Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
      Created   : M.Note_Count;
      New_Blk   : M.Block_Count;
   begin
      Changed := False;
      Action := Action_None;

      if Dialogs.Is_Open (V.Confirm_Delete) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Confirm_Delete, Pressed, Ans);
            if Ans = Dialogs.Accepted then
               M.Delete_Selected_Note (V.Model);
               Sync_Block_Editor (V);
               Set_Notice (V, "Deleted note.");
               Action := Action_Publish_Todos;
            end if;
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Confirm_Delete);
            end if;
            Changed := True;
            return;
         end;
      end if;

      if Has_Ctrl and then not Pressed.Modifiers (Keys.Alt) and then not Has_Shift and then K = Keys.Q then
         Action := Action_Close;
         Changed := True;
         return;
      end if;

      declare
         Menu_Def : constant Menus.Model := Build_Menu_Model (V);
         Cmd      : Natural := 0;
         M_Hand   : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, Menu_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            if Cmd /= 0 then
               Dispatch_Menu_Command (V, Cmd, Action);
            end if;
            Changed := True;
            return;
         end if;
      end;

      --  Global shortcuts.
      if Has_Ctrl and then K = Keys.N then
         M.Create_Note (V.Model, "Untitled Note", M.NB_Personal, "Just now", Created);
         if Created > 0 then
            V.Model.Sidebar := M.Mode_Notes;
            V.Focus := Focus_Block;
            V.Block_Editing := True;
            Sync_Block_Editor (V);
            Set_Notice (V, "Created new note.");
            Changed := True;
         end if;
         return;
      elsif Has_Ctrl and then K = Keys.S then
         Action := Action_Save_Notes;
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.T and then M.Has_Selected_Note (V.Model) then
         declare
            Blk : M.Block_Count := V.Model.Active_Block;
         begin
            M.Convert_Or_Insert_Todo (V.Model, M.Selected_Note_Slot (V.Model), Blk);
            V.Model.Active_Block := Blk;
         end;
         V.Focus := Focus_Block;
         V.Block_Editing := True;
         Sync_Block_Editor (V);
         Action := Action_Publish_Todos;
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.F then
         V.Focus := Focus_Search;
         V.Block_Editing := False;
         UI_St.keyboardItem := State.Widget_ID (ID_SEARCH_FIELD);
         Search_Edits.Select_All (V.Search_Edit);
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.C and then V.Focus /= Focus_Search and then not V.Block_Editing then
         Action := Action_Copy_Note;
         Changed := True;
         return;
      end if;

      if K = Keys.Escape then
         if Combo.Is_Open (V.Template_Combo) or else Combo.Is_Open (V.Notebook_Combo)
           or else Combo.Is_Open (V.Due_Combo)
         then
            Combo.Dismiss (V.Template_Combo);
            Combo.Dismiss (V.Notebook_Combo);
            Combo.Dismiss (V.Due_Combo);
            Changed := True;
            return;
         elsif V.Focus = Focus_Search then
            V.Focus := Focus_Block;
            UI_St.keyboardItem := State.NO_ITEM;
            if Search_Edits.Length (V.Search_Edit) > 0 then
               Search_Edits.Wipe (V.Search_Edit);
               M.Set_Filter (V.Model, "");
            end if;
            Changed := True;
            return;
         elsif V.Block_Editing then
            V.Block_Editing := False;
            UI_St.keyboardItem := State.NO_ITEM;
            Changed := True;
            return;
         end if;
      end if;

      --  Search box editing.
      if V.Focus = Focus_Search then
         declare
            Ed : Boolean := False;
         begin
            case K is
               when Keys.Backspace => Search_Edits.Backspace (V.Search_Edit, Ed);
               when Keys.Delete    => Search_Edits.Delete_Forward (V.Search_Edit, Ed);
               when Keys.Left      => Search_Edits.Move (V.Search_Edit, Search_Edits.Move_Left, Has_Shift); Changed := True;
               when Keys.Right     => Search_Edits.Move (V.Search_Edit, Search_Edits.Move_Right, Has_Shift); Changed := True;
               when Keys.Enter | Keys.Down =>
                  V.Focus := Focus_Block;
                  UI_St.keyboardItem := State.NO_ITEM;
                  Changed := True;
               when others => null;
            end case;
            if Ed then
               M.Set_Filter (V.Model, Search_Edits.Content (V.Search_Edit));
               Sync_Block_Editor (V);
               Changed := True;
            end if;
         end;
         return;
      end if;

      --  Direct in-place block editing.
      if V.Focus = Focus_Block and then V.Block_Editing and then M.Has_Selected_Note (V.Model) then
         declare
            Slot : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
            Ed   : Boolean := False;
         begin
            case K is
               when Keys.Backspace =>
                  if Block_Edits.Length (V.Block_Edit) = 0 and then V.Model.Active_Block > 1 then
                     M.Delete_Block (V.Model, Slot, V.Model.Active_Block);
                     Sync_Block_Editor (V);
                     Action := Action_Publish_Todos;
                     Changed := True;
                     return;
                  else
                     Block_Edits.Backspace (V.Block_Edit, Ed);
                  end if;
               when Keys.Delete =>
                  Block_Edits.Delete_Forward (V.Block_Edit, Ed);
               when Keys.Left =>
                  Block_Edits.Move (V.Block_Edit,
                                    (if Has_Ctrl then Block_Edits.Move_Word_Left else Block_Edits.Move_Left),
                                    Has_Shift);
                  Changed := True;
               when Keys.Right =>
                  Block_Edits.Move (V.Block_Edit,
                                    (if Has_Ctrl then Block_Edits.Move_Word_Right else Block_Edits.Move_Right),
                                    Has_Shift);
                  Changed := True;
               when Keys.Home =>
                  Block_Edits.Move (V.Block_Edit, Block_Edits.Move_Start, Has_Shift);
                  Changed := True;
               when Keys.End_Key =>
                  Block_Edits.Move (V.Block_Edit, Block_Edits.Move_End, Has_Shift);
                  Changed := True;
               when Keys.Enter =>
                  --  Auto-continue To-Dos when pressing Enter on a non-empty To-Do!
                  declare
                     Cur_Kind  : constant M.Block_Kind := V.Model.Notes (Slot).Blocks (V.Model.Active_Block).Kind;
                     Next_Kind : constant M.Block_Kind :=
                       (if Cur_Kind = M.Block_Todo and then Block_Edits.Length (V.Block_Edit) > 0
                        then M.Block_Todo else M.Block_Paragraph);
                  begin
                     M.Insert_Block_After (V.Model, Slot, V.Model.Active_Block, Next_Kind, New_Blk);
                     if New_Blk > 0 then
                        Sync_Block_Editor (V);
                        V.Scroll_To_Active := True;
                        if Next_Kind = M.Block_Todo then
                           Action := Action_Publish_Todos;
                        end if;
                        Changed := True;
                     end if;
                  end;
                  return;
               when Keys.Up =>
                  if V.Model.Active_Block > 1 then
                     V.Model.Active_Block := V.Model.Active_Block - 1;
                     Sync_Block_Editor (V);
                     V.Scroll_To_Active := True;
                     Changed := True;
                  end if;
                  return;
               when Keys.Down =>
                  if V.Model.Active_Block < V.Model.Notes (Slot).Block_Total then
                     V.Model.Active_Block := V.Model.Active_Block + 1;
                     Sync_Block_Editor (V);
                     V.Scroll_To_Active := True;
                     Changed := True;
                  end if;
                  return;
               when others =>
                  null;
            end case;
            if Ed and then V.Model.Active_Block in 1 .. V.Model.Notes (Slot).Block_Total then
               M.Update_Block_Text (V.Model, Slot, V.Model.Active_Block, Block_Edits.Content (V.Block_Edit));
               Action := Action_Publish_Todos;
               Changed := True;
            end if;
         end;
         return;
      end if;

      --  Calm navigation mode when not actively typing inside a field.
      case K is
         when Keys.Slash =>
            V.Focus := Focus_Search;
            UI_St.keyboardItem := State.Widget_ID (ID_SEARCH_FIELD);
            Changed := True;
         when Keys.Enter =>
            if M.Has_Selected_Note (V.Model) then
               V.Focus := Focus_Block;
               V.Block_Editing := True;
               Sync_Block_Editor (V);
               Changed := True;
            end if;
         when Keys.Space =>
            if V.Model.Sidebar = M.Mode_Todos and then V.Model.Selected_Todo in 1 .. V.Model.Todo_Total then
               M.Toggle_Todo_By_Index (V.Model, V.Model.Selected_Todo);
               Action := Action_Publish_Todos;
               Changed := True;
            elsif M.Has_Selected_Note (V.Model) and then V.Model.Active_Block > 0 then
               M.Toggle_Block_Checked (V.Model, M.Selected_Note_Slot (V.Model), V.Model.Active_Block);
               Action := Action_Publish_Todos;
               Changed := True;
            end if;
         when Keys.Up =>
            if M.Has_Selected_Note (V.Model) and then V.Model.Active_Block > 1 then
               V.Model.Active_Block := V.Model.Active_Block - 1;
               Sync_Block_Editor (V);
               V.Scroll_To_Active := True;
               Changed := True;
            end if;
         when Keys.Down =>
            if M.Has_Selected_Note (V.Model)
              and then V.Model.Active_Block < V.Model.Notes (M.Selected_Note_Slot (V.Model)).Block_Total
            then
               V.Model.Active_Block := V.Model.Active_Block + 1;
               Sync_Block_Editor (V);
               V.Scroll_To_Active := True;
               Changed := True;
            end if;
         when Keys.Page_Up =>
            declare
               Step : constant Natural := Natural'Max (60, V.Doc_View_H / 2);
            begin
               V.Doc_Scroll := (if V.Doc_Scroll > Step then V.Doc_Scroll - Step else 0);
               Changed := True;
            end;
         when Keys.Page_Down =>
            declare
               Step : constant Natural := Natural'Max (60, V.Doc_View_H / 2);
               MaxS : constant Natural :=
                 (if V.Doc_Content_H > V.Doc_View_H then V.Doc_Content_H - V.Doc_View_H else 0);
            begin
               V.Doc_Scroll := Natural'Min (MaxS, V.Doc_Scroll + Step);
               Changed := True;
            end;
         when others =>
            null;
      end case;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
   begin
      Changed := False;
      Action := Action_None;
      if Dialogs.Is_Open (V.Confirm_Delete) or else Text'Length = 0 then
         return;
      end if;
      if V.Focus = Focus_Search then
         if Text = "/" and then Search_Edits.Length (V.Search_Edit) = 0 then
            return;
         end if;
         Search_Edits.Insert (V.Search_Edit, Text, Changed);
         if Changed then
            M.Set_Filter (V.Model, Search_Edits.Content (V.Search_Edit));
            Sync_Block_Editor (V);
         end if;
      elsif V.Focus = Focus_Block and then V.Block_Editing and then M.Has_Selected_Note (V.Model) then
         declare
            Slot : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
         begin
            Block_Edits.Insert (V.Block_Edit, Text, Changed);
            if Changed and then V.Model.Active_Block in 1 .. V.Model.Notes (Slot).Block_Total then
               declare
                  Old_Kind : constant M.Block_Kind := V.Model.Notes (Slot).Blocks (V.Model.Active_Block).Kind;
               begin
                  M.Update_Block_Text (V.Model, Slot, V.Model.Active_Block, Block_Edits.Content (V.Block_Edit));
                  if V.Model.Notes (Slot).Blocks (V.Model.Active_Block).Kind /= Old_Kind then
                     Sync_Block_Editor (V);
                  end if;
                  if V.Model.Notes (Slot).Blocks (V.Model.Active_Block).Kind = M.Block_Todo then
                     Action := Action_Publish_Todos;
                  end if;
               end;
            end if;
         end;
      end if;
   end Handle_Text;

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action)
   is
      Target    : Controls.Control_ID;
      NB_Def    : constant Combo.Model := Notebook_Combo_Model;
      C_Changed : Boolean := False;
      C_Handled : Boolean := False;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if Dialogs.Is_Open (V.Confirm_Delete) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Confirm_Delete, Action_P, X, Y, Ans);
            if Ans = Dialogs.Accepted then
               M.Delete_Selected_Note (V.Model);
               Sync_Block_Editor (V);
               Set_Notice (V, "Deleted note.");
               Action := Action_Publish_Todos;
            end if;
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Confirm_Delete);
            end if;
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

      Target := Controls.Hit (Map, X, Y);

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            Menu_Def : constant Menus.Model := Build_Menu_Model (V);
            Cmd      : Natural := 0;
            M_Hand   : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, Menu_Def, Map, ID_MENU_BASE, Target, Action_P, Cmd, M_Hand);
            if M_Hand then
               if Cmd /= 0 then
                  Dispatch_Menu_Command (V, Cmd, Action);
               end if;
               Consumed := True;
               Changed := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Due_Combo) or else Combo.Is_Combo_Control (ID_DUE_COMBO, Target) then
         declare
            Due_Def : constant Combo.Model := Due_Combo_Model;
         begin
            if Combo.Is_Open (V.Notebook_Combo) then Combo.Dismiss (V.Notebook_Combo); end if;
            if Combo.Is_Open (V.Template_Combo) then Combo.Dismiss (V.Template_Combo); end if;
            Combo.Handle_Pointer
              (V.Due_Combo, Due_Def, Map, ID_DUE_COMBO, Target, Action_P, C_Changed, C_Handled);
            if C_Changed and then Combo.Selection (V.Due_Combo) in 2 .. 7
              and then M.Has_Selected_Note (V.Model)
            then
               declare
                  Slot : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
                  Blk  : constant M.Block_Count :=
                    (if V.Model.Active_Block in 1 .. V.Model.Notes (Slot).Block_Total
                     then V.Model.Active_Block else 1);
                  Expr : constant String :=
                    (case Combo.Selection (V.Due_Combo) is
                        when 2 => "today",
                        when 3 => "tomorrow",
                        when 4 => "next monday",
                        when 5 => "in 3 days",
                        when 6 => "next week",
                        when others => "");
               begin
                  if Blk in 1 .. V.Model.Notes (Slot).Block_Total then
                     M.Set_Block_Due (V.Model, Slot, Blk, Expr);
                     Sync_Block_Editor (V);
                     declare
                        New_D : constant String := M.Block_Due (V.Model.Notes (Slot).Blocks (Blk));
                     begin
                        Set_Notice
                          (V, (if New_D'Length > 0 then "Anchored due date: " & New_D
                               else "Cleared due date."));
                     end;
                     Action := Action_Publish_Todos;
                  end if;
               end;
               Combo.Set_Selection (V.Due_Combo, Due_Def, 1);
            end if;
            if C_Handled then
               Consumed := True;
               Changed := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Template_Combo) or else Combo.Is_Combo_Control (ID_TMPL_COMBO, Target) then
         declare
            Tmpl_Def : constant Combo.Model := Template_Combo_Model;
         begin
            if Combo.Is_Open (V.Notebook_Combo) then
               Combo.Dismiss (V.Notebook_Combo);
            end if;
            Combo.Handle_Pointer
              (V.Template_Combo, Tmpl_Def, Map, ID_TMPL_COMBO, Target, Action_P, C_Changed, C_Handled);
            if C_Changed and then Combo.Selection (V.Template_Combo) in 2 .. 6 then
               declare
                  Tmpl : constant M.Template_Kind :=
                    M.Template_Kind'Val (Combo.Selection (V.Template_Combo) - 2);
                  Created : M.Note_Count := 0;
               begin
                  M.Create_From_Template (V.Model, Tmpl, Created);
                  Combo.Set_Selection (V.Template_Combo, Tmpl_Def, 1);
                  if Created > 0 then
                     V.Model.Sidebar := M.Mode_Notes;
                     V.Focus := Focus_Block;
                     V.Block_Editing := False;
                     Sync_Block_Editor (V);
                     Set_Notice (V, "Created " & M.Template_Label (Tmpl) & ".");
                     Action := Action_Publish_Todos;
                  end if;
               end;
            end if;
            if C_Handled then
               Consumed := True;
               Changed := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Notebook_Combo) or else Combo.Is_Combo_Control (ID_NB_COMBO, Target) then
         if Combo.Is_Open (V.Template_Combo) then
            Combo.Dismiss (V.Template_Combo);
         end if;
         Combo.Handle_Pointer (V.Notebook_Combo, NB_Def, Map, ID_NB_COMBO, Target, Action_P, C_Changed, C_Handled);
         if C_Changed then
            declare
               Sel : constant Natural := Combo.Selection (V.Notebook_Combo);
            begin
               M.Set_Notebook_Filter (V.Model, (if Sel > 1 then Sel - 1 else 0));
               Sync_Block_Editor (V);
            end;
            Changed := True;
         end if;
         if C_Handled then
            Consumed := True;
            Changed := True;
            return;
         end if;
      end if;

      if Action_P = Controls.Pointer_Press then
         if Target = ID_SEARCH_FIELD then
            V.Focus := Focus_Search;
            V.Block_Editing := False;
            UI_St.keyboardItem := State.Widget_ID (ID_SEARCH_FIELD);
            Changed := True;
            return;
         end if;

         --  Clicking a block on the document page activates in-place editing (unless clicking a checkbox directly).
         if Target < ID_BLOCK_CHK_BASE or else Target >= ID_BLOCK_CHK_BASE + M.Max_Blocks then
            for B_Idx in 1 .. V.Block_Rect_Num loop
               if Point_In (V.Block_Rects (B_Idx), X, Y) then
                  V.Model.Active_Block := B_Idx;
                  V.Focus := Focus_Block;
                  V.Block_Editing := True;
                  Sync_Block_Editor (V);
                  Changed := True;
                  return;
               end if;
            end loop;
         end if;
      end if;

      --  Sidebar Notes / To-Dos row hover & selection.
      if Point_In (V.Sidebar_Rows, X, Y) then
         declare
            Row_Idx : constant Natural := ((Y - V.Sidebar_Rows.y) / ROW_HEIGHT) + 1;
            Max_R   : constant Natural :=
              (if V.Model.Sidebar = M.Mode_Notes then V.Model.Visible_Count else V.Model.Todo_Total);
         begin
            if Row_Idx <= Max_R then
               if V.Hovered_Row /= Row_Idx then
                  V.Hovered_Row := Row_Idx;
                  Changed := True;
               end if;
               if Action_P = Controls.Pointer_Press then
                  V.Block_Editing := False;
                  if V.Model.Sidebar = M.Mode_Notes then
                     M.Select_Note_Row (V.Model, Row_Idx);
                     V.Doc_Scroll := 0;
                  else
                     M.Jump_To_Todo (V.Model, Row_Idx);
                     V.Scroll_To_Active := True;
                  end if;
                  Sync_Block_Editor (V);
                  Clear_Notice (V);
                  Changed := True;
               end if;
            elsif V.Hovered_Row /= 0 then
               V.Hovered_Row := 0;
               Changed := True;
            end if;
         end;
      elsif V.Hovered_Row /= 0 then
         V.Hovered_Row := 0;
         Changed := True;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean)
   is
      Step : constant Natural := 44;
      MaxS : constant Natural :=
        (if V.Doc_Content_H > V.Doc_View_H then V.Doc_Content_H - V.Doc_View_H else 0);
   begin
      Changed := False;
      if Point_In (V.Doc_Viewport, X, Y) and then MaxS > 0 and then Delta_Y /= 0 then
         declare
            Old_S : constant Natural := V.Doc_Scroll;
         begin
            if Delta_Y > 0 then
               V.Doc_Scroll := Natural'Min (MaxS, V.Doc_Scroll + Step);
            else
               V.Doc_Scroll := (if V.Doc_Scroll > Step then V.Doc_Scroll - Step else 0);
            end if;
            Changed := (V.Doc_Scroll /= Old_S);
         end;
      end if;
   end Handle_Wheel;

end Notes_View;
