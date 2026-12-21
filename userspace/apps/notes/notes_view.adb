------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Notes_View: Machined Alloy HIG-compliant 2-pane
--  direct-edit Markdown notebook built on CuBit.UI.Boxes + Boxes.Render,
--  cached CuBit Isometric CVIF icons, contextual help, automatic cross-note
--  To-Do checkboxes, and aligned @due(...) readouts.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Notes_View is
   package A11y     renames CuBit.UI.Accessibility;
   package BR       renames CuBit.UI.Boxes.Render;
   package Catalogs renames CuBit.UI.Icon_Catalogs;
   package Codec    renames CuBit.CVIF.Codec;
   package Icons    renames CuBit.UI.Icons;
   package Keys     renames CuBit.Keys;
   package Metrics  renames CuBit.UI_Metrics;
   package SL       renames CuBit.UI.Status_Lines;
   package Stock    renames CuBit.UI.Stock_Icons;
   package Widgets  renames CuBit.UI.Widgets;
   use type Codec.Decode_Status, Keys.Key, Controls.Pointer_Action, Dialogs.Answer,
            M.Sidebar_Mode, M.Block_Kind, M.Notebook_Kind;

   --  Disjoint Control_IDs and Boxes Widget_Ids.
   ID_BTN_NEW        : constant Controls.Control_ID := 10;
   ID_SEARCH_FIELD   : constant Controls.Control_ID := 11;
   ID_BTN_TODO       : constant Controls.Control_ID := 12;
   ID_BTN_SAVE       : constant Controls.Control_ID := 13;
   ID_BTN_DELETE     : constant Controls.Control_ID := 14;
   ID_BTN_CLEAR_DONE : constant Controls.Control_ID := 15;
   ID_BTN_EMPTY_NEW  : constant Controls.Control_ID := 16;
   ID_BTN_EMPTY_CLR  : constant Controls.Control_ID := 17;
   ID_HELP_NOTES     : constant Controls.Control_ID := 18;
   ID_HELP_DUE       : constant Controls.Control_ID := 19;
   ID_SPLIT_MAIN     : constant Controls.Control_ID := 20;
   ID_BTN_SUMMARIZE  : constant Controls.Control_ID := 21;
   ID_SIDEBAR_SEG    : constant Controls.Control_ID := 25; -- 25..26
   ID_SIDEBAR_SURF   : constant Controls.Control_ID := 28;
   ID_SIDEBAR_SCROLL : constant Controls.Control_ID := 29;
   ID_BLOCK_EDITOR   : constant Controls.Control_ID := 30;
   ID_DOC_SCROLL     : constant Controls.Control_ID := 35;

   ID_TMPL_SLOT      : constant B.Widget_Id := 40;
   ID_NB_SLOT        : constant B.Widget_Id := 41;
   ID_DUE_SLOT       : constant B.Widget_Id := 42;
   ID_SIDEBAR_TABLE  : constant B.Widget_Id := 43;
   ID_DOC_AREA       : constant B.Widget_Id := 44;
   ID_STATUS_BAR     : constant B.Widget_Id := 45;

   ID_NB_COMBO       : constant Combo.ID_Base := 200;         -- 200..266
   ID_TMPL_COMBO     : constant Combo.ID_Base := 300;         -- 300..366
   ID_DUE_COMBO      : constant Combo.ID_Base := 400;         -- 400..466
   ID_MENU_BASE      : constant Menus.ID_Base := 500;         -- 500..572
   ID_BLOCK_CHK_BASE : constant Controls.Control_ID := 600;   -- 600..727 (128 blocks)

   --  Cached CVIF icon slots for CuBit.UI.Boxes.Render.
   Slot_Toolbar_Base  : constant Natural := 1;
   Slot_Notebook_Base : constant Natural := 10;
   Slot_Empty_Hero    : constant Natural := 20;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Notebook_Slot (NB : M.Notebook_Kind) return Natural is
     (Slot_Notebook_Base + M.Notebook_Kind'Pos (NB));

   type View_Access is access all View_State;
   Current_View : View_Access := null;
   Icon_Catalog : Catalogs.Context (1);

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot < Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            K : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Notebook_Base
        and then Slot < Slot_Notebook_Base + Notebook_Icon_Kind'Pos (Notebook_Icon_Kind'Last) + 1
      then
         declare
            K : constant Notebook_Icon_Kind := Notebook_Icon_Kind'Val (Slot - Slot_Notebook_Base);
         begin
            return Current_View.Notebook_Icons (K)'Unchecked_Access;
         end;
      elsif Slot = Slot_Empty_Hero then
         return Current_View.Empty_Icon'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

   MENU_HEIGHT    : constant Positive := 24;
   ROW_HEIGHT     : constant Positive := Metrics.Default_Row_Height;
   CONTROL_HEIGHT : constant Positive := Metrics.Default_Button_Height;

   CMD_NEW        : constant Natural := 1;
   CMD_TODO       : constant Natural := 2;
   CMD_SAVE       : constant Natural := 3;
   CMD_COPY       : constant Natural := 4;
   CMD_SUMMARIZE  : constant Natural := 7;
   CMD_DELETE     : constant Natural := 5;
   CMD_CLOSE      : constant Natural := 6;
   CMD_VIEW_NOTES : constant Natural := 10;
   CMD_VIEW_TODOS : constant Natural := 11;
   CMD_CLEAR_DONE : constant Natural := 12;

   M_FILE_TXT     : aliased constant String := "File";
   M_VIEW_TXT     : aliased constant String := "View";
   MI_NEW_TXT     : aliased constant String := "New Note";
   MI_TODO_TXT    : aliased constant String := "Add To-Do";
   MI_SAVE_TXT    : aliased constant String := "Save All";
   MI_COPY_TXT    : aliased constant String := "Copy as Markdown";
   MI_SUMM_TXT    : aliased constant String := "AI Summarize Note";
   MI_DEL_TXT     : aliased constant String := "Delete Note...";
   MI_CLOSE_TXT   : aliased constant String := "Close";
   MI_CLEAR_TXT   : aliased constant String := "Clear Checked Items";
   SEG_NOTES_TXT  : aliased constant String := "Notes";
   SEG_TODOS_TXT  : aliased constant String := "To-Dos";

   NB_ALL_TXT     : aliased constant String := "All Notebooks";
   NB_PER_TXT     : aliased constant String := "Personal";
   NB_WRK_TXT     : aliased constant String := "Work";
   NB_IDE_TXT     : aliased constant String := "Ideas";
   NB_VLT_TXT     : aliased constant String := "Vault";

   TMPL_HDR_TXT   : aliased constant String := "+ Template";
   TMPL_GROC_TXT  : aliased constant String := "Grocery List";
   TMPL_MEAL_TXT  : aliased constant String := "Weekly Meal Plan";
   TMPL_PACK_TXT  : aliased constant String := "Travel Packing";
   TMPL_ERR_TXT   : aliased constant String := "Errands Checklist";
   TMPL_MTG_TXT   : aliased constant String := "Meeting Notes";

   DUE_HDR_TXT    : aliased constant String := "+ Due";
   DUE_TODAY_TXT  : aliased constant String := "Today";
   DUE_TMRW_TXT   : aliased constant String := "Tomorrow";
   DUE_MON_TXT    : aliased constant String := "Next Monday";
   DUE_3D_TXT     : aliased constant String := "In 3 Days";
   DUE_WEEK_TXT   : aliased constant String := "Next Week";
   DUE_CLEAR_TXT  : aliased constant String := "Clear Due Date";

   CHORD_NEW      : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.N);
   CHORD_TODO     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.T);
   CHORD_SAVE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.S);
   CHORD_FIND     : constant Keys.Chord := Keys."+" (Keys.Slash);
   CHORD_CLOSE    : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   function Plural (Count : Natural; Sing, Plur : String) return String is
     (M.Format_Unsigned (Unsigned_64 (Count)) & " " & (if Count = 1 then Sing else Plur));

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

   procedure Load_Icons (V : in out View_State) is
      procedure Load_TB (Slot : Toolbar_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, V.Toolbar_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Toolbar_Icons (Slot));
         end if;
      end Load_TB;

      procedure Load_NB (Slot : Notebook_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, V.Notebook_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Notebook_Icons (Slot));
         end if;
      end Load_NB;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_TB (Icon_New,    Stock.New_File);
      Load_TB (Icon_Todo,   Stock.Todo);
      Load_TB (Icon_Save,   Stock.Save);
      Load_TB (Icon_Delete, Stock.Trash);

      Load_NB (NB_Icon_Personal, Stock.Notes);
      Load_NB (NB_Icon_Work,     Stock.Docs);
      Load_NB (NB_Icon_Ideas,    Stock.Light);
      Load_NB (NB_Icon_Vault,    Stock.Lock);

      declare
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Stock.Notes, V.Empty_Icon, St);
         if St /= Codec.OK then
            Icons.Clear (V.Empty_Icon);
         end if;
      end;
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      for K in Toolbar_Icon_Kind loop
         if not Icons.Is_Loaded (V.Toolbar_Icons (K)) then
            return False;
         end if;
      end loop;
      for K in Notebook_Icon_Kind loop
         if not Icons.Is_Loaded (V.Notebook_Icons (K)) then
            return False;
         end if;
      end loop;
      return Icons.Is_Loaded (V.Empty_Icon);
   end All_Icons_Loaded;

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

   procedure Initialize (V : in out View_State; Seed_Examples : Boolean := True) is
      Accepted : Boolean := False;
      NB_Def   : constant Combo.Model := Notebook_Combo_Model;
   begin
      M.Initialize (V.Model, Seed_Examples => Seed_Examples);
      Search_Edits.Initialize (V.Search_Edit, "", Accepted);
      Block_Edits.Initialize (V.Block_Edit, "", Accepted);
      pragma Unreferenced (Accepted);

      V.Focus := Focus_Block;
      V.Block_Editing := False;
      V.Split_Pos := 300;
      V.Split_Sized := False;
      V.Sidebar_Rows := (others => 0);
      V.Sidebar_Rect_Num := 0;
      V.Sidebar_Scroll := 0;
      V.Sidebar_Content_H := 0;
      V.Sidebar_View_H := 0;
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
      V.Activate_Help_ID := Controls.NO_CONTROL;
      Tooltips.Clear (V.Tips);
      Dialogs.Close (V.Confirm_Delete);
      Dialogs.Close (V.Help_Dialog);

      Combo.Set_Selection (V.Notebook_Combo, NB_Def, 1);
      Combo.Set_Selection (V.Template_Combo, Template_Combo_Model, 1);
      Combo.Set_Selection (V.Due_Combo, Due_Combo_Model, 1);
      Load_Icons (V);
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

   procedure Create_New_Note (V : in out View_State) is
      Created : M.Note_Count := 0;
   begin
      M.Create_Note (V.Model, "Untitled Note", M.NB_Personal, "Just now", Created);
      if Created > 0 then
         V.Model.Sidebar := M.Mode_Notes;
         V.Focus := Focus_Block;
         V.Block_Editing := True;
         V.Doc_Scroll := 0;
         Sync_Block_Editor (V);
         Set_Notice (V, "Created new note.");
      end if;
   end Create_New_Note;

   procedure Insert_Todo_On_Active (V : in out View_State; Action : out Host_Action) is
   begin
      Action := Action_None;
      if M.Has_Selected_Note (V.Model) then
         declare
            Blk : M.Block_Count := V.Model.Active_Block;
         begin
            M.Convert_Or_Insert_Todo (V.Model, M.Selected_Note_Slot (V.Model), Blk);
            V.Model.Active_Block := Blk;
            V.Focus := Focus_Block;
            V.Block_Editing := True;
            V.Scroll_To_Active := True;
            Sync_Block_Editor (V);
            Action := Action_Publish_Todos;
         end;
      end if;
   end Insert_Todo_On_Active;

   procedure Open_Delete_Confirm (V : in out View_State) is
   begin
      if M.Has_Selected_Note (V.Model) then
         Dialogs.Open
           (V.Confirm_Delete, Dialogs.Confirm,
            "Delete Note?",
            "Delete '" & M.Note_Title (V.Model.Notes (M.Selected_Note_Slot (V.Model))) &
            "' and remove its tasks from To-Dos?");
         if V.Last_Bounds.w > 0 and then V.Last_Bounds.h > 0 then
            Dialogs.Layout (V.Confirm_Delete, V.Last_Bounds);
         end if;
      end if;
   end Open_Delete_Confirm;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 10;
      Mdl.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW, Mnemonic => 'N', Command => CMD_NEW, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_TODO_TXT'Access, Hint => CHORD_TODO, Mnemonic => 'T', Command => CMD_TODO, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_SAVE_TXT'Access, Hint => CHORD_SAVE, Mnemonic => 'S', Command => CMD_SAVE, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_COPY_TXT'Access, Mnemonic => 'C', Command => CMD_COPY, others => <>);
      Mdl.Items (5) := (Parent => 1, Caption => MI_SUMM_TXT'Access, Mnemonic => 'A', Command => CMD_SUMMARIZE, others => <>);
      Mdl.Items (6) := (Parent => 1, Caption => MI_DEL_TXT'Access, Hint => Keys."+" (Keys.Delete), Mnemonic => 'D', Command => CMD_DELETE, Separator => True, others => <>);
      Mdl.Items (7) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => SEG_NOTES_TXT'Access, Mnemonic => 'N', Command => CMD_VIEW_NOTES, Checked => V.Model.Sidebar = M.Mode_Notes, others => <>);
      Mdl.Items (9) := (Parent => 2, Caption => SEG_TODOS_TXT'Access, Mnemonic => 'T', Command => CMD_VIEW_TODOS, Checked => V.Model.Sidebar = M.Mode_Todos, Separator => True, others => <>);
      Mdl.Items (10) := (Parent => 2, Caption => MI_CLEAR_TXT'Access, Mnemonic => 'C', Command => CMD_CLEAR_DONE, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Dispatch_Menu_Command
     (V      : in out View_State;
      Cmd    : Natural;
      Action : out Host_Action)
   is
   begin
      Action := Action_None;
      case Cmd is
         when CMD_NEW =>
            Create_New_Note (V);
         when CMD_TODO =>
            Insert_Todo_On_Active (V, Action);
         when CMD_SAVE =>
            Action := Action_Save_Notes;
         when CMD_COPY =>
            Action := Action_Copy_Note;
         when CMD_SUMMARIZE =>
            Action := Action_Summarize_Note;
         when CMD_DELETE =>
            Open_Delete_Confirm (V);
         when CMD_CLOSE =>
            Action := Action_Close;
         when CMD_VIEW_NOTES =>
            V.Model.Sidebar := M.Mode_Notes;
            V.Hovered_Row := 0;
         when CMD_VIEW_TODOS =>
            V.Model.Sidebar := M.Mode_Todos;
            V.Hovered_Row := 0;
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

   procedure Draw_Sidebar_Table
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Area   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T      : constant UI.Rect :=
        (Area.x + 1, Area.y + 1,
         (if Area.w > 2 then Area.w - 2 else 0),
         (if Area.h > 2 then Area.h - 2 else 0));
      Pad_X     : constant Natural := 10;
      Pad_Y     : constant Natural := 6;
      Line_H    : constant Natural := UI.UI_Text_Height + 3;
      Count     : constant Natural :=
        (if V.Model.Sidebar = M.Mode_Notes then V.Model.Visible_Count else V.Model.Todo_Total);
      Est_W     : constant Natural :=
        (if In_T.w > 2 * Pad_X + 18 then In_T.w - 2 * Pad_X - 18 else 40);
      Row_Tops  : array (1 .. Max_Sidebar_Rows) of Natural := [others => 0];
      Row_Hs    : array (1 .. Max_Sidebar_Rows) of Natural := [others => 0];
      Total_H   : Natural := 0;
      Viewport  : UI.Rect;
      Origin_Y  : Natural := 0;
      Div_Col   : constant UI.Color := UI.Blend (Colors.edge, Colors.field, 120);
      Hover_Bg  : constant UI.Color := UI.Blend (Colors.selection, Colors.field, 28);
      Sel_Meta  : constant UI.Color := UI.Blend (Colors.selectionText, Colors.selection, 200);
   begin
      V.Sidebar_Rect_Num := 0;
      if UI.Is_Empty (Area) then
         V.Sidebar_Rows := (others => 0);
         return;
      end if;

      UI.Fill_Rect (C, Area, Colors.field);
      UI.Stroke_Rect (C, Area, Colors.shadow, Colors.highlight);

      if Count = 0 then
         V.Sidebar_Rows := In_T;
         V.Sidebar_Scroll := 0;
         V.Sidebar_Content_H := 0;
         V.Sidebar_View_H := In_T.h;
         Controls.Add_Surface (Map, ID_SIDEBAR_SURF, In_T);
         Widgets.Label
           (C, (In_T.x + Pad_X, In_T.y + 12,
                (if In_T.w > 2 * Pad_X then In_T.w - 2 * Pad_X else 0),
                UI.UI_Text_Height + 4),
            Colors,
            (if V.Model.Sidebar = M.Mode_Notes then "No matching notes." else "No open to-dos."),
            muted => True);
         return;
      end if;

      --  Pass 1: measure wrapped multi-line height of each sidebar entry (zero truncation).
      for I in 1 .. Natural'Min (Count, Max_Sidebar_Rows) loop
         declare
            Title_Lines : Positive := 1;
            Row_H       : Natural;
         begin
            if V.Model.Sidebar = M.Mode_Notes then
               declare
                  Note : M.Note_Record renames V.Model.Notes (M.Note_Slot_At_Row (V.Model, I));
               begin
                  Title_Lines := Count_Wrapped_Lines (Est_W, M.Note_Title (Note));
               end;
            else
               declare
                  T   : M.Todo_Entry renames V.Model.Todos (I);
                  Txt : constant String := (if T.Checked then "[x] " else "[ ] ") & M.Todo_Text (T);
               begin
                  Title_Lines := Count_Wrapped_Lines (Est_W, Txt);
               end;
            end if;
            Row_H := Pad_Y + Title_Lines * Line_H + 2 + UI.UI_Text_Height + Pad_Y;
            Row_Tops (I) := Total_H;
            Row_Hs (I) := Row_H;
            Total_H := Total_H + Row_H;
         end;
      end loop;

      if Total_H > In_T.h then
         Widgets.Scroll_Area
           (C, UI_St, Map, ID_SIDEBAR_SCROLL, In_T, Damage, Colors,
            contentHeight => Total_H, scrollY => V.Sidebar_Scroll,
            viewport => Viewport, contentOriginY => Origin_Y, padding => 0);
      else
         V.Sidebar_Scroll := 0;
         Viewport := In_T;
      end if;
      V.Sidebar_Rows := Viewport;
      V.Sidebar_Content_H := Total_H;
      V.Sidebar_View_H := Viewport.h;
      V.Sidebar_Rect_Num := Natural'Min (Count, Max_Sidebar_Rows);
      Controls.Add_Surface (Map, ID_SIDEBAR_SURF, Viewport);

      declare
         List_C : constant UI.Canvas := UI.With_Clip (C, Viewport);
         Text_W : constant Natural :=
           (if Viewport.w > 2 * Pad_X then Viewport.w - 2 * Pad_X else 24);
         VP_Top : constant Integer := Integer (Viewport.y);
         VP_Bot : constant Integer := Integer (Viewport.y + Viewport.h);
      begin
         for I in 1 .. V.Sidebar_Rect_Num loop
            V.Sidebar_Rects (I) := (others => 0);
            declare
               RH    : constant Natural := Row_Hs (I);
               Y_Int : constant Integer := VP_Top + Integer (Row_Tops (I)) - Integer (V.Sidebar_Scroll);
               Sel   : constant Boolean :=
                 (if V.Model.Sidebar = M.Mode_Notes
                  then I = V.Model.Selected_Row else I = V.Model.Selected_Todo);
               Hot   : constant Boolean := (I = V.Hovered_Row);
               Lines : Natural := 1;
            begin
               if Y_Int + Integer (RH) > VP_Top and then Y_Int < VP_Bot then
                  declare
                     Hit_Top : constant Integer := Integer'Max (VP_Top, Y_Int);
                     Hit_Bot : constant Integer := Integer'Min (VP_Bot, Y_Int + Integer (RH));
                     Row_Box : constant UI.Rect :=
                       (Viewport.x, Natural (Hit_Top), Viewport.w, Natural (Hit_Bot - Hit_Top));
                  begin
                     if Hit_Bot > Hit_Top and then Hit_Top >= 0 then
                        V.Sidebar_Rects (I) := Row_Box;
                        if Sel then
                           UI.Fill_Rect (List_C, Row_Box, Colors.selection);
                           if Row_Box.w > 3 then
                              UI.Fill_Rect (List_C, (Row_Box.x, Row_Box.y, 3, Row_Box.h), Colors.accent);
                           end if;
                        elsif Hot then
                           UI.Fill_Rect (List_C, Row_Box, Hover_Bg);
                        end if;
                     end if;
                  end;

                  if V.Model.Sidebar = M.Mode_Notes then
                     declare
                        Note : M.Note_Record renames V.Model.Notes (M.Note_Slot_At_Row (V.Model, I));
                        Title_Ink : constant UI.Color :=
                          (if Sel then Colors.selectionText else Colors.text);
                        Meta_Ink  : constant UI.Color :=
                          (if Sel then Sel_Meta else Colors.muted);
                        Meta_Txt  : constant String :=
                          M.Notebook_Label (Note.Notebook) & " · " & M.Note_Updated (Note)
                          & (if Note.Locked then " · Vault" else "");
                        Meta_Y    : Integer;
                     begin
                        Draw_Wrapped_Paragraph
                          (List_C, Viewport.x + Pad_X, Y_Int + Integer (Pad_Y), Text_W,
                           VP_Top, VP_Bot, M.Note_Title (Note), Title_Ink, Lines);
                        Meta_Y := Y_Int + Integer (Pad_Y) + Integer (Lines * Line_H) + 2;
                        if Meta_Y >= VP_Top and then Meta_Y + Integer (UI.UI_Text_Height) <= VP_Bot then
                           UI.Draw_UI_Text_Transparent
                             (List_C, Viewport.x + Pad_X, Natural (Meta_Y), Meta_Txt, Meta_Ink);
                        end if;
                     end;
                  else
                     declare
                        T        : M.Todo_Entry renames V.Model.Todos (I);
                        Task_Txt : constant String :=
                          (if T.Checked then "[x] " else "[ ] ") & M.Todo_Text (T);
                        Task_Ink : constant UI.Color :=
                          (if Sel then Colors.selectionText
                           elsif T.Checked then Colors.muted
                           else Colors.text);
                        Due_Txt  : constant String :=
                          (if T.Due_Len > 0 then "Due: " & M.Todo_Due (T) else "No due date");
                        Due_Ink  : constant UI.Color :=
                          (if Sel then Sel_Meta
                           elsif not T.Checked and then T.Due_Len > 0 then Colors.accent
                           else Colors.muted);
                        Meta_Y   : Integer;
                     begin
                        Draw_Wrapped_Paragraph
                          (List_C, Viewport.x + Pad_X, Y_Int + Integer (Pad_Y), Text_W,
                           VP_Top, VP_Bot, Task_Txt, Task_Ink, Lines);
                        Meta_Y := Y_Int + Integer (Pad_Y) + Integer (Lines * Line_H) + 2;
                        if Meta_Y >= VP_Top and then Meta_Y + Integer (UI.UI_Text_Height) <= VP_Bot then
                           UI.Draw_UI_Text_Transparent
                             (List_C, Viewport.x + Pad_X, Natural (Meta_Y), Due_Txt, Due_Ink);
                        end if;
                     end;
                  end if;

                  if not Sel and then Y_Int + Integer (RH) - 1 >= VP_Top
                    and then Y_Int + Integer (RH) - 1 < VP_Bot
                  then
                     UI.Fill_Rect
                       (List_C, (Viewport.x + Pad_X, Natural (Y_Int + Integer (RH) - 1),
                                 Text_W, 1), Div_Col);
                  end if;
               end if;
            end;
         end loop;
      end;
   end Draw_Sidebar_Table;

   procedure Draw_Document_Pane
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Area   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      Slot     : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
      Note     : M.Note_Record renames V.Model.Notes (Slot);
      Pad_X    : constant Natural := 18;
      Pad_Y    : constant Natural := 14;
      H1_H     : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
      H2_H     : constant Natural := UI.UI_Text_Height + 6;
      Line_H   : constant Natural := UI.UI_Text_Height + 4;
      In_P     : constant UI.Rect :=
        (Area.x + 1, Area.y + 1,
         (if Area.w > 2 then Area.w - 2 else 0),
         (if Area.h > 2 then Area.h - 2 else 0));
      Est_W    : constant Natural :=
        (if In_P.w > 2 * Pad_X + 24 then In_P.w - 2 * Pad_X - 24 else 40);
      Blk_Tops : array (M.Block_Index) of Natural := [others => 0];
      Blk_Hs   : array (M.Block_Index) of Natural := [others => 0];
      Total_H  : Natural := Pad_Y;
      Viewport : UI.Rect;
      Origin_Y : Natural := 0;
   begin
      if UI.Is_Empty (Area) then
         V.Doc_Viewport := (others => 0);
         return;
      end if;

      --  Sunken document well framing the calm writing page.
      UI.Fill_Rect (C, Area, Colors.field);
      UI.Stroke_Rect (C, Area, Colors.shadow, Colors.highlight);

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
                  if Editing then
                     BH := CONTROL_HEIGHT + 2;
                  else
                     declare
                        Due_S  : constant String := M.Block_Due (Blk);
                        Due_Rv : constant Natural :=
                          (if Due_S'Length > 0 then UI.UI_Text_Width (Due_S) + 20 else 0);
                        Chk_Px : constant Natural := Metrics.Default_Checkbox_Size + 10;
                        Txt_W  : constant Natural :=
                          (if Est_W > Chk_Px + Due_Rv then Est_W - Chk_Px - Due_Rv else 40);
                        Lines  : constant Positive := Count_Wrapped_Lines (Txt_W, M.Block_Text (Blk));
                     begin
                        BH := Natural'Max (CONTROL_HEIGHT + 2, Lines * Line_H + 8);
                     end;
                  end if;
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
         Vis_H : constant Natural := (if In_P.h > 8 then In_P.h - 8 else 1);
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

      if Total_H > In_P.h then
         Widgets.Scroll_Area
           (C, UI_St, Map, ID_DOC_SCROLL, In_P, Damage, Colors,
            contentHeight => Total_H, scrollY => V.Doc_Scroll,
            viewport => Viewport, contentOriginY => Origin_Y, padding => 2);
      else
         V.Doc_Scroll := 0;
         Viewport :=
           (In_P.x + 2, In_P.y + 2,
            (if In_P.w > 4 then In_P.w - 4 else 0),
            (if In_P.h > 4 then In_P.h - 4 else 0));
      end if;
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

         procedure Draw_Inline_Editor (ER : UI.Rect) is
            Ed_Txt : constant String := Block_Edits.Content (V.Block_Edit);
         begin
            Controls.Add (Map, ID_BLOCK_EDITOR, ER, Damage, UI.Pointer_Text);
            Controls.Record_Semantic
              (Map, ID_BLOCK_EDITOR, A11y.Role_Text_Field, ER,
               "Note block editor", value => Ed_Txt);
            UI.Draw_Text_Edit_Field
              (Doc_C, ER, Colors, Ed_Txt,
               Block_Edits.Cursor (V.Block_Edit) - 1,
               Block_Edits.Selection_First (V.Block_Edit) - 1,
               Block_Edits.Selection_Last (V.Block_Edit) - 1,
               focused     => True,
               hot         => False,
               placeholder => "Type note text, or '[] ' for a to-do...");
         end Draw_Inline_Editor;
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
                              Draw_Inline_Editor
                                ((Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT));
                           else
                              UI.Draw_Styled_Text_Transparent
                                (Doc_C, Viewport.x + Pad_X, Natural (Y_Int), M.Block_Text (Blk),
                                 Colors.text, UI.Emphasis_Face, UI.Heading_Size);
                           end if;
                        end if;

                     when M.Block_Heading2 =>
                        if Y_Int >= 0 then
                           if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                              Draw_Inline_Editor
                                ((Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT));
                           else
                              UI.Draw_Emphasis_Text_Transparent
                                (Doc_C, Viewport.x + Pad_X, Natural (Y_Int),
                                 M.Block_Text (Blk), Colors.text);
                           end if;
                        end if;

                     when M.Block_Todo =>
                        if Y_Int >= 0 then
                           declare
                              Cur_Y  : constant Natural := Natural (Y_Int);
                              Row_R  : constant UI.Rect :=
                                (Viewport.x + Pad_X - 4, Cur_Y, Doc_W + 8, Blk_H);
                              Chk_ID : constant Controls.Control_ID :=
                                ID_BLOCK_CHK_BASE + Controls.Control_ID (B_Idx - 1);
                              Due_S  : constant String := M.Block_Due (Blk);
                              Due_W  : constant Natural :=
                                (if Due_S'Length > 0 then UI.UI_Text_Width (Due_S) + 4 else 0);
                              Txt_S  : constant String := M.Block_Text (Blk);
                              A11y_N : constant String :=
                                (if Txt_S'Length > 0 then Txt_S else "To-do item");
                           begin
                              if Is_Active then
                                 UI.Fill_Rect
                                   (Doc_C, Row_R,
                                    UI.Blend (Colors.selection, Colors.field, 22));
                              end if;

                              if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                                 declare
                                    Box_R : constant UI.Rect :=
                                      (Viewport.x + Pad_X, Cur_Y + 4,
                                       Metrics.Default_Checkbox_Size + 2,
                                       Metrics.Default_Checkbox_Size + 2);
                                    Hot   : constant Boolean :=
                                      UI_St.pointer.enabled
                                      and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Box_R);
                                    Act   : constant Boolean := Controls.Is_Active (Map, Chk_ID);
                                    FX    : constant Natural :=
                                      Viewport.x + Pad_X + Metrics.Default_Checkbox_Size + 10;
                                    FW    : constant Natural :=
                                      (if Doc_W > Metrics.Default_Checkbox_Size + 10
                                       then Doc_W - Metrics.Default_Checkbox_Size - 10 else 0);
                                 begin
                                    Controls.Add_Button (Map, Chk_ID, Box_R, Damage);
                                    UI.Draw_Checkbox
                                      (Doc_C, Box_R, Colors, Blk.Checked, Hot, Act,
                                       enabled => True, label => "");
                                    Controls.Record_Semantic
                                      (Map, Chk_ID, A11y.Role_Checkbox, Box_R, A11y_N,
                                       state => (Checked => Blk.Checked, others => False));
                                    Draw_Inline_Editor ((FX, Cur_Y + 1, FW, CONTROL_HEIGHT));
                                 end;
                              else
                                 declare
                                    Due_Reserve : constant Natural :=
                                      (if Due_W > 0 then Due_W + 16 else 0);
                                    Chk_Offset  : constant Natural :=
                                      Metrics.Default_Checkbox_Size + 10;
                                    Max_Txt_W   : constant Natural :=
                                      (if Doc_W > Chk_Offset + Due_Reserve
                                       then Doc_W - Chk_Offset - Due_Reserve else 40);
                                    Box_Y       : constant Natural := Cur_Y + 5;
                                    Box_R       : constant UI.Rect :=
                                      (Viewport.x + Pad_X, Box_Y,
                                       Metrics.Default_Checkbox_Size + 2,
                                       Metrics.Default_Checkbox_Size + 2);
                                    Txt_W       : constant Natural :=
                                      Natural'Min (Max_Txt_W, UI.UI_Text_Width (Txt_S));
                                    Chk_R       : constant UI.Rect :=
                                      (Viewport.x + Pad_X, Cur_Y + 2,
                                       Chk_Offset + Txt_W + 4, Blk_H - 4);
                                    Hot         : constant Boolean :=
                                      UI_St.pointer.enabled
                                      and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Chk_R);
                                    Act         : constant Boolean := Controls.Is_Active (Map, Chk_ID);
                                    Txt_Ink     : constant UI.Color :=
                                      (if Blk.Checked then Colors.muted else Colors.text);
                                    Txt_Lines   : Natural := 1;
                                 begin
                                    Controls.Add_Button (Map, Chk_ID, Chk_R, Damage);
                                    UI.Draw_Checkbox
                                      (Doc_C, Box_R, Colors, Blk.Checked, Hot, Act,
                                       enabled => True, label => "");
                                    Draw_Wrapped_Paragraph
                                      (Doc_C, Viewport.x + Pad_X + Chk_Offset,
                                       Integer (Cur_Y + 5), Max_Txt_W,
                                       VP_Top, VP_Bot, Txt_S, Txt_Ink, Txt_Lines);
                                    Controls.Record_Semantic
                                      (Map, Chk_ID, A11y.Role_Checkbox, Chk_R, A11y_N,
                                       state => (Checked => Blk.Checked, others => False));
                                    --  Quiet, aligned due-date readout (no green pill badges!).
                                    if Due_W > 0 and then Doc_W > Due_W then
                                       declare
                                          DX  : constant Natural :=
                                            Viewport.x + Pad_X + Doc_W - UI.UI_Text_Width (Due_S);
                                          DY  : constant Natural := Cur_Y + 5;
                                          Ink : constant UI.Color :=
                                            (if Blk.Checked then Colors.muted else Colors.accent);
                                       begin
                                          UI.Draw_UI_Text_Transparent (Doc_C, DX, DY, Due_S, Ink);
                                       end;
                                    end if;
                                 end;
                              end if;
                           end;
                        end if;

                     when M.Block_Code =>
                        if Y_Int >= 0 then
                           if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block then
                              Draw_Inline_Editor
                                ((Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT));
                           else
                              UI.Fill_Rect
                                (Doc_C, (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, Blk_H),
                                 Colors.panel);
                              UI.Stroke_Rect
                                (Doc_C, (Viewport.x + Pad_X, Natural (Y_Int), Doc_W, Blk_H),
                                 Colors.edge, Colors.edge);
                              UI.Draw_Code_Text_Transparent
                                (Doc_C, Viewport.x + Pad_X + 8, Natural (Y_Int) + 5,
                                 M.Block_Text (Blk), Colors.text);
                           end if;
                        end if;

                     when M.Block_Paragraph =>
                        if Is_Active and then V.Block_Editing and then V.Focus = Focus_Block
                          and then Y_Int >= 0
                        then
                           Draw_Inline_Editor
                             ((Viewport.x + Pad_X, Natural (Y_Int), Doc_W, CONTROL_HEIGHT));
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
   end Draw_Document_Pane;

   procedure Render
     (V       : aliased in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Action  : out Host_Action)
   is
      Menu_Rect   : constant UI.Rect :=
        (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      NB_Def      : constant Combo.Model := Notebook_Combo_Model;
      Tmpl_Def    : constant Combo.Model := Template_Combo_Model;
      Due_Def     : constant Combo.Model := Due_Combo_Model;
      NB_W        : constant Natural := Combo.Preferred_Width (NB_Def, Min_Width => 132);
      Tmpl_W      : constant Natural := 118; -- closed caption is always "+ Template"
      Due_W       : constant Natural := 90;  -- closed caption is always "+ Due"
      Search_Str  : constant String := Search_Edits.Content (V.Search_Edit);
      Split_Avail : constant Natural :=
        (if Body_Bounds.w > 2 * Metrics.Space_M then Body_Bounds.w - 2 * Metrics.Space_M else 0);
      Min_Left    : constant Natural := 210;
      Min_Right   : constant Natural := 360;
      Split_Pos   : Natural;
      Is_Narrow   : constant Boolean := Body_Bounds.w < 920;
      Modal_Now   : Boolean;
   begin
      Action := Action_None;
      V.Last_Bounds := Bounds;
      V.Block_Rect_Num := 0;

      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      --  Pull retained interactions before clearing Map for this frame.
      if BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split_Pos) then
         V.Split_Sized := True;
      end if;
      if BR.Was_Clicked (Map, ID_BTN_DELETE) then
         Open_Delete_Confirm (V);
      end if;
      if BR.Was_Clicked (Map, ID_BTN_SUMMARIZE) and then M.Has_Selected_Note (V.Model) then
         Action := Action_Summarize_Note;
      end if;
      if BR.Was_Clicked (Map, ID_BTN_CLEAR_DONE) and then M.Has_Selected_Note (V.Model) then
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
      if BR.Was_Clicked (Map, ID_BTN_EMPTY_NEW) then
         Create_New_Note (V);
      end if;
      if BR.Was_Clicked (Map, ID_BTN_EMPTY_CLR) then
         Search_Edits.Wipe (V.Search_Edit);
         M.Set_Filter (V.Model, "");
         M.Set_Notebook_Filter (V.Model, 0);
         Combo.Set_Selection (V.Notebook_Combo, NB_Def, 1);
         Sync_Block_Editor (V);
      end if;
      if M.Has_Selected_Note (V.Model) then
         declare
            Slot : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
         begin
            for B_Idx in 1 .. V.Model.Notes (Slot).Block_Total loop
               if Controls.Take_Activated
                    (Map, ID_BLOCK_CHK_BASE + Controls.Control_ID (B_Idx - 1))
               then
                  M.Toggle_Block_Checked (V.Model, Slot, B_Idx);
                  Action := Action_Publish_Todos;
               end if;
            end loop;
         end;
      end if;

      Controls.Clear (Map);
      Tooltips.Clear (V.Tips);
      Combo.Sync_Selection (V.Notebook_Combo, NB_Def, V.Model.Notebook_Filter + 1);

      UI.Fill_Rect (C, Bounds, Colors.face);
      if Bounds.w < 360 or else Bounds.h < 220 then
         return;
      end if;

      if not V.Split_Sized and then Split_Avail > 400 then
         V.Split_Pos := (Split_Avail * 29) / 100;
         V.Split_Sized := True;
      end if;
      Split_Pos := V.Split_Pos;
      if Split_Avail > Min_Right + 7 then
         Split_Pos := Natural'Max (Min_Left, Natural'Min (Split_Pos, Split_Avail - Min_Right - 7));
      end if;

      -------------------------------------------------------------------------
      --  Build declarative CuBit.UI.Boxes layout tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         ----------------------------------------------------------------------
         --  1. Top Toolbar (single expanding row at >=920px; responsive wrap <920px)
         ----------------------------------------------------------------------
         B.Begin_Toolbar (V.Layout, Spacing => Metrics.Space_S);
            if Is_Narrow then
               B.Begin_Flow_Row
                 (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                  Align => B.Align_Center, Width_Growth => B.Fill);
            end if;

            BR.Add_Icon_Button
              (V.Layout, "New", ID_BTN_NEW,
               Icon_Slot => Toolbar_Slot (Icon_New),
               Icon_Size => 16,
               Shortcut  => CHORD_NEW);
            B.Add_Block
              (V.Layout, ID_TMPL_SLOT,
               B.Fixed_Hint (Tmpl_W),
               B.Fixed_Hint (Combo.Default_Height));
            if not Is_Narrow then
               B.Add_Separator (V.Layout);
            end if;
            B.Add_Block
              (V.Layout, ID_SEARCH_FIELD,
               B.Expand_Hint (Minimum => 150, Preferred => 220),
               B.Fixed_Hint (Metrics.Default_Input_Height));
            B.Add_Block
              (V.Layout, ID_NB_SLOT,
               B.Fixed_Hint (NB_W),
               B.Fixed_Hint (Combo.Default_Height));
            if not Is_Narrow then
               B.Add_Separator (V.Layout);
            end if;
            BR.Add_Icon_Button
              (V.Layout, "To-Do", ID_BTN_TODO,
               Icon_Slot => Toolbar_Slot (Icon_Todo),
               Icon_Size => 16,
               Shortcut  => CHORD_TODO);
            BR.Add_Icon_Button
              (V.Layout, "Save", ID_BTN_SAVE,
               Icon_Slot => Toolbar_Slot (Icon_Save),
               Icon_Size => 16,
               Shortcut  => CHORD_SAVE);
            B.Add_Context_Help
              (V.Layout, ID_HELP_NOTES,
               Title => "Markdown Notes & Calendar Sync",
               Text  => "Notes save as plain Markdown (.md) files in @home/Notes/." & ASCII.LF
                        & "Type '[] ' on any line to turn it into a live checklist item, "
                        & "and add @due(tomorrow) or @due(Fri 14:00) to anchor a due date "
                        & "and sync it automatically with Calendar and Alerts.");

            if Is_Narrow then
               B.End_Box (V.Layout);
            end if;
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  2. Main 2-Pane Split (Left: Notes / To-Dos Sidebar | Right: Note Page)
         ----------------------------------------------------------------------
         B.Begin_Split
           (V.Layout, ID_SPLIT_MAIN,
            Position     => Split_Pos,
            Vertical     => True,
            Min_First    => Min_Left,
            Min_Second   => Min_Right,
            Divider_Size => 7);

            --  2A. Left Sidebar Panel (Segmented switcher + Notes / To-Dos table)
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               B.Begin_Row
                 (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                  Width_Growth => B.Fill);
                  B.Add_Segmented
                    (V.Layout, "Notes|To-Dos",
                     M.Sidebar_Mode'Pos (V.Model.Sidebar),
                     ID_SIDEBAR_SEG);
                  B.Add_Glue (V.Layout);
                  B.Add_Label
                    (V.Layout,
                     (if V.Model.Sidebar = M.Mode_Notes
                      then Plural (V.Model.Visible_Count, "note", "notes")
                      else Plural (V.Model.Open_Todo_Total, "open", "open")),
                     B.Muted_Text);
               B.End_Box (V.Layout);

               B.Add_Block
                 (V.Layout, ID_SIDEBAR_TABLE,
                  B.Expand_Hint (Minimum => 160),
                  B.Expand_Hint (Minimum => 120),
                  Scrolls => True);
            B.End_Box (V.Layout);

            --  2B. Right Document Pane
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
               Width_Growth => B.Fill, Height_Growth => B.Fill);

               if not M.Has_Selected_Note (V.Model) then
                  --  Calm isometric empty state with primary next action.
                  B.Add_Glue (V.Layout);
                  B.Begin_Column
                    (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Icon (V.Layout, Slot_Empty_Hero, Edge => 48);
                     B.Add_Label
                       (V.Layout,
                        (if Search_Str'Length > 0 or else V.Model.Notebook_Filter > 0
                         then "No matching notes"
                         else "No notes yet"),
                        B.Heading_Text);
                     B.Add_Wrapping_Label
                       (V.Layout,
                        (if Search_Str'Length > 0 or else V.Model.Notebook_Filter > 0
                         then "Try clearing the active search or notebook filter, or create a new note."
                         else "Press Ctrl+N or click New Note to start writing in Markdown."),
                        B.Muted_Text);
                     B.Begin_Flow_Row
                       (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                        Width_Growth => B.Shrink_Wrap);
                        B.Add_Button
                          (V.Layout, "New Note", ID_BTN_EMPTY_NEW,
                           Tone => B.Button_Accent);
                        if Search_Str'Length > 0 or else V.Model.Notebook_Filter > 0 then
                           B.Add_Button (V.Layout, "Clear Filter", ID_BTN_EMPTY_CLR);
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
                  B.Add_Glue (V.Layout);
               else
                  declare
                     Slot       : constant M.Note_Index := M.Selected_Note_Slot (V.Model);
                     Note       : M.Note_Record renames V.Model.Notes (Slot);
                     Open_Here  : constant Natural := M.Note_Open_Todos (Note);
                     Done_Here  : constant Natural := M.Note_Checked_Todos (Note);
                     Words      : constant Natural := M.Note_Word_Count (Note);
                     NB_Lbl     : constant String := M.Notebook_Label (Note.Notebook);
                     Meta_Str   : constant String :=
                       (if Open_Here > 0
                        then NB_Lbl & " · " & Plural (Open_Here, "open to-do", "open to-dos")
                        else NB_Lbl & " · " & Plural (Words, "word", "words"));
                     Compact_Hdr : constant Boolean := Body_Bounds.w < 860;
                  begin
                     --  Note Header: 24px isometric notebook icon + quiet metadata
                     --  + exception badges ONLY (Unsaved / Vault) + note actions.
                     if Compact_Hdr then
                        B.Begin_Flow_Row
                          (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                           Align => B.Align_Center, Width_Growth => B.Fill);
                     else
                        B.Begin_Row
                          (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                     end if;

                        B.Add_Icon (V.Layout, Notebook_Slot (Note.Notebook), Edge => 24);
                        B.Add_Label (V.Layout, Meta_Str, B.Body_Text);
                        if Note.Modified then
                           B.Add_Badge (V.Layout, "Unsaved", B.Badge_Danger);
                        end if;
                        if Note.Locked then
                           B.Add_Badge (V.Layout, "Vault", B.Badge_Danger);
                        end if;

                        if not Compact_Hdr then
                           B.Add_Glue (V.Layout);
                        end if;

                        B.Add_Button (V.Layout, "Summarize", ID_BTN_SUMMARIZE);
                        B.Add_Block
                          (V.Layout, ID_DUE_SLOT,
                           B.Fixed_Hint (Due_W),
                           B.Fixed_Hint (Combo.Default_Height));
                        if Done_Here > 0 then
                           B.Add_Button (V.Layout, "Clear Done", ID_BTN_CLEAR_DONE);
                        end if;
                        BR.Add_Icon_Button
                          (V.Layout, "Delete", ID_BTN_DELETE,
                           Icon_Slot       => Toolbar_Slot (Icon_Delete),
                           Icon_Size       => 16,
                           Tone            => B.Button_Danger,
                           Accessible_Name => "Delete");
                        B.Add_Context_Help
                          (V.Layout, ID_HELP_DUE,
                           Title => "Due Dates & Checklists",
                           Text  => "Anchor natural due dates to any task line." & ASCII.LF
                                    & "Pick a preset from + Due or type @due(today), @due(23 Dec), "
                                    & "or @due(Monday) directly in a checklist item. Relative dates "
                                    & "anchor to concrete ISO dates so they never drift.");
                     B.End_Box (V.Layout);

                     B.Add_Separator (V.Layout);

                     --  Calm scrollable direct-edit Markdown document block.
                     B.Add_Block
                       (V.Layout, ID_DOC_AREA,
                        B.Expand_Hint (Minimum => 200),
                        B.Expand_Hint (Minimum => 120),
                        Scrolls => True);
                  end;
               end if;
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  3. Quiet Status Bar
         ----------------------------------------------------------------------
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Body_Bounds);

      -------------------------------------------------------------------------
      --  Paint arranged tree & custom blocks
      -------------------------------------------------------------------------
      Modal_Now := Modal_Open (V);
      declare
         Extras  : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Now then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Bounds,
                     Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Bounds,
                     Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      --  Handle immediate-mode activations from Boxes.Render (Icon_Button & Segmented).
      if not Modal_Now then
         if BR.Activated (V.Layout, ID_BTN_NEW) then
            Create_New_Note (V);
         end if;
         if BR.Activated (V.Layout, ID_BTN_TODO) then
            Insert_Todo_On_Active (V, Action);
         end if;
         if BR.Activated (V.Layout, ID_BTN_SAVE) then
            Action := Action_Save_Notes;
         end if;
         if BR.Activated (V.Layout, ID_BTN_DELETE) then
            Open_Delete_Confirm (V);
         end if;
         if BR.Activated (V.Layout, ID_SIDEBAR_SEG) then
            declare
               Idx : constant Natural := BR.Value_Of (V.Layout, ID_SIDEBAR_SEG);
            begin
               if Idx <= M.Sidebar_Mode'Pos (M.Sidebar_Mode'Last) then
                  V.Model.Sidebar := M.Sidebar_Mode'Val (Idx);
                  V.Hovered_Row := 0;
               end if;
            end;
         end if;
      end if;

      --  Toolbar live search text edit field.
      declare
         SR : constant UI.Rect := B.Bounds (V.Layout, ID_SEARCH_FIELD);
      begin
         if not UI.Is_Empty (SR) then
            Controls.Add (Map, ID_SEARCH_FIELD, SR, Bounds, UI.Pointer_Text);
            Controls.Record_Semantic
              (Map, ID_SEARCH_FIELD, A11y.Role_Text_Field, SR,
               "Search notes and to-dos", value => Search_Str);
            UI.Draw_Text_Edit_Field
              (C, SR, Colors, Search_Str,
               Search_Edits.Cursor (V.Search_Edit) - 1,
               Search_Edits.Selection_First (V.Search_Edit) - 1,
               Search_Edits.Selection_Last (V.Search_Edit) - 1,
               focused     => V.Focus = Focus_Search,
               hot         => False,
               placeholder => "Search notes & to-dos... [/]");
         end if;
      end;

      --  Left pane Notes / To-Dos table & Right pane direct-edit document.
      declare
         Side_R  : constant UI.Rect := B.Bounds (V.Layout, ID_SIDEBAR_TABLE);
         Doc_R   : constant UI.Rect := B.Bounds (V.Layout, ID_DOC_AREA);
         Idle_St : State.UI_State;
      begin
         if Modal_Now then
            Draw_Sidebar_Table (V, C, Idle_St, Map, Side_R, Bounds, Colors);
            if M.Has_Selected_Note (V.Model) then
               Draw_Document_Pane (V, C, Idle_St, Map, Doc_R, Bounds, Colors);
            end if;
         else
            Draw_Sidebar_Table (V, C, UI_St, Map, Side_R, Bounds, Colors);
            if M.Has_Selected_Note (V.Model) then
               Draw_Document_Pane (V, C, UI_St, Map, Doc_R, Bounds, Colors);
            end if;
         end if;
      end;

      --  Quiet status bar with raised shortcut keycaps.
      declare
         Line      : SL.Line;
         Lead_Txt  : constant String :=
           (if V.Notice_Len > 0 then V.Notice_Buf (1 .. V.Notice_Len) else "");
         Right_Txt : constant String :=
           Plural (V.Model.Note_Total, "note", "notes") & " · " &
           Plural (V.Model.Open_Todo_Total, "open to-do", "open to-dos");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_NEW, "New");
         SL.Add_Hint (Line, CHORD_TODO, "To-Do");
         SL.Add_Hint (Line, CHORD_FIND, "Search");
         SL.Add_Hint (Line, CHORD_SAVE, "Save");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_Txt, Line, Right_Txt);
      end;

      --  Combo box fields/popups and top menu bar (drawn after content so popups layer on top).
      declare
         NB_R   : constant UI.Rect := B.Bounds (V.Layout, ID_NB_SLOT);
         Tmpl_R : constant UI.Rect := B.Bounds (V.Layout, ID_TMPL_SLOT);
         Due_R  : constant UI.Rect := B.Bounds (V.Layout, ID_DUE_SLOT);
      begin
         if not UI.Is_Empty (NB_R) then
            Combo.Draw (C, Map, V.Notebook_Combo, NB_Def, ID_NB_COMBO, NB_R, Colors,
                        Tips => V.Tips'Unchecked_Access);
         end if;
         if not UI.Is_Empty (Tmpl_R) then
            Combo.Draw (C, Map, V.Template_Combo, Tmpl_Def, ID_TMPL_COMBO, Tmpl_R, Colors,
                        Tips => V.Tips'Unchecked_Access);
         end if;
         if not UI.Is_Empty (Due_R) then
            Combo.Draw (C, Map, V.Due_Combo, Due_Def, ID_DUE_COMBO, Due_R, Colors,
                        Tips => V.Tips'Unchecked_Access);
         end if;
      end;

      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Modal dialogs (clear Map first so background controls never overlap modal in Audit_Layout).
      if Dialogs.Is_Open (V.Confirm_Delete) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Confirm_Delete, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      elsif Dialogs.Is_Open (V.Help_Dialog) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Help_Dialog, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      else
         Tooltips.Draw (C, V.Tip, V.Tips, Bounds, Colors);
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
      New_Blk   : M.Block_Count;
      Tip_Dmg   : UI.Rect;
   begin
      Changed := False;
      Action := Action_None;
      Tooltips.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Help_Dialog, Pressed, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
            end if;
            Changed := True;
            return;
         end;
      end if;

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
         Create_New_Note (V);
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.S then
         Action := Action_Save_Notes;
         Changed := True;
         return;
      elsif Has_Ctrl and then K = Keys.T and then M.Has_Selected_Note (V.Model) then
         Insert_Todo_On_Active (V, Action);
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
      if Modal_Open (V) or else Text'Length = 0 then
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
      Tip_Dmg   : UI.Rect;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if Action_P = Controls.Pointer_Press then
         Tooltips.Dismiss (V.Tip, Tip_Dmg);
         pragma Unreferenced (Tip_Dmg);
      end if;

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Help_Dialog, Action_P, X, Y, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
            end if;
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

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
                  Tmpl    : constant M.Template_Kind :=
                    M.Template_Kind'Val (Combo.Selection (V.Template_Combo) - 2);
                  Created : M.Note_Count := 0;
               begin
                  M.Create_From_Template (V.Model, Tmpl, Created);
                  Combo.Set_Selection (V.Template_Combo, Tmpl_Def, 1);
                  if Created > 0 then
                     V.Model.Sidebar := M.Mode_Notes;
                     V.Focus := Focus_Block;
                     V.Block_Editing := False;
                     V.Doc_Scroll := 0;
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

         --  Clicking a block on the document page activates in-place editing
         --  (unless clicking a checkbox directly).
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

      --  Sidebar Notes / To-Dos row hover & selection (variable-height wrapped rows).
      if Point_In (V.Sidebar_Rows, X, Y) then
         declare
            Row_Idx : Natural := 0;
         begin
            for I in 1 .. V.Sidebar_Rect_Num loop
               if Point_In (V.Sidebar_Rects (I), X, Y) then
                  Row_Idx := I;
                  exit;
               end if;
            end loop;
            if Row_Idx > 0 then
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
      Step    : constant Natural := 44;
      MaxS    : constant Natural :=
        (if V.Doc_Content_H > V.Doc_View_H then V.Doc_Content_H - V.Doc_View_H else 0);
      Handled : Boolean := False;
   begin
      Changed := False;
      if Modal_Open (V) then
         return;
      end if;
      if Combo.Is_Open (V.Due_Combo) then
         Combo.Handle_Wheel (V.Due_Combo, Due_Combo_Model, Delta_Y, Handled);
         Changed := Handled;
         return;
      elsif Combo.Is_Open (V.Template_Combo) then
         Combo.Handle_Wheel (V.Template_Combo, Template_Combo_Model, Delta_Y, Handled);
         Changed := Handled;
         return;
      elsif Combo.Is_Open (V.Notebook_Combo) then
         Combo.Handle_Wheel (V.Notebook_Combo, Notebook_Combo_Model, Delta_Y, Handled);
         Changed := Handled;
         return;
      end if;
      if Point_In (V.Sidebar_Rows, X, Y) and then Delta_Y /= 0 then
         declare
            Max_Side : constant Natural :=
              (if V.Sidebar_Content_H > V.Sidebar_View_H
               then V.Sidebar_Content_H - V.Sidebar_View_H else 0);
            Old_S    : constant Natural := V.Sidebar_Scroll;
         begin
            if Max_Side > 0 then
               if Delta_Y > 0 then
                  V.Sidebar_Scroll := Natural'Min (Max_Side, V.Sidebar_Scroll + Step);
               else
                  V.Sidebar_Scroll := (if V.Sidebar_Scroll > Step then V.Sidebar_Scroll - Step else 0);
               end if;
               Changed := (V.Sidebar_Scroll /= Old_S);
               return;
            end if;
         end;
      end if;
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

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      if Modal_Open (V) then
         Damage := (others => 0);
         return;
      end if;
      Tooltips.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (Tooltips.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      Tooltips.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect) is
   begin
      Tooltips.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;

end Notes_View;
