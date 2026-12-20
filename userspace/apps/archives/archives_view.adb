------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for Archive Manager (archives.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Archive;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Instrument;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Tree_Tables.Rows;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Archives_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package LE      renames Filter_Edits;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package TT      renames CuBit.UI.Tree_Tables;
   package Inst    renames CuBit.UI.Instrument;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package CA      renames CuBit.Archive;
   package AM      renames Archives_Model;

   use type Keys.Key;
   use type Interfaces.Unsigned_64;
   use type CA.Archive_Format;
   use type CA.Entry_Safety;
   use type AM.Work_Kind;
   use type TT.Wish;
   use type Ctrls.Pointer_Action;
   use type UI.State.Widget_ID;

   --  Control IDs (Combo_Boxes reserves Base .. Base + 66)
   ID_BTN_OPEN     : constant Ctrls.Control_ID := 10;
   ID_BTN_NEW      : constant Ctrls.Control_ID := 11;
   ID_BTN_ADD      : constant Ctrls.Control_ID := 12;
   ID_BTN_EXTRACT  : constant Ctrls.Control_ID := 13;
   ID_BTN_TEST     : constant Ctrls.Control_ID := 14;
   ID_FILTER_EDIT  : constant Ctrls.Control_ID := 15;

   ID_SPLIT_MAIN   : constant Ctrls.Control_ID := 20;
   ID_TREE_SURF    : constant Ctrls.Control_ID := 21;

   ID_CHK_TRAVERSE : constant Ctrls.Control_ID := 30;
   ID_CHK_SPECIALS : constant Ctrls.Control_ID := 31;
   ID_CHK_CRC      : constant Ctrls.Control_ID := 32;
   ID_BTN_SAFE_EXT : constant Ctrls.Control_ID := 33;

   ID_FMT_COMBO    : constant Combo.ID_Base    := 200; -- 200..266
   ID_MENU_BASE    : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT     : constant Positive := 24;
   CMD_OPEN        : constant Natural := 1;
   CMD_NEW         : constant Natural := 2;
   CMD_ADD         : constant Natural := 3;
   CMD_EXTRACT     : constant Natural := 4;
   CMD_TEST        : constant Natural := 5;
   CMD_CLOSE       : constant Natural := 6;

   M_FILE_TXT      : aliased constant String := "Archive";
   MI_OPEN_TXT     : aliased constant String := "Open Archive...";
   MI_NEW_TXT      : aliased constant String := "New Archive";
   MI_ADD_TXT      : aliased constant String := "Add Files...";
   MI_EXT_TXT      : aliased constant String := "Extract Safe Entries";
   MI_TEST_TXT     : aliased constant String := "Test Integrity";
   MI_CLOSE_TXT    : aliased constant String := "Close";
   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 1;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'A');
      Mdl.Item_Count := 6;
      Mdl.Items (1) := (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.O), Mnemonic => 'O', Command => CMD_OPEN, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.N), Mnemonic => 'N', Command => CMD_NEW, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_ADD_TXT'Access, Mnemonic => 'A', Command => CMD_ADD, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_EXT_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.E), Mnemonic => 'E', Command => CMD_EXTRACT, others => <>);
      Mdl.Items (5) := (Parent => 1, Caption => MI_TEST_TXT'Access, Hint => Keys."+" (Keys.T), Mnemonic => 'T', Command => CMD_TEST, Separator => True, others => <>);
      Mdl.Items (6) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      return Mdl;
   end Build_Menu_Model;

   Fmt_1 : aliased constant String := "Format: TAR.GZ";
   Fmt_2 : aliased constant String := "Format: ZIP";
   Fmt_3 : aliased constant String := "Format: TAR.ZST";
   Fmt_4 : aliased constant String := "Format: TAR";

   function Format_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 4;
      Def.Choices (1) := (Caption => Fmt_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => Fmt_2'Access, Enabled => True);
      Def.Choices (3) := (Caption => Fmt_3'Access, Enabled => True);
      Def.Choices (4) := (Caption => Fmt_4'Access, Enabled => True);
      return Def;
   end Format_Model;

   --  Raised 3D keycap chords
   Chord_Ctrl_O : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.O);
   Chord_Ctrl_N : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.N);
   Chord_Ctrl_E : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.E);
   Chord_T : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.T);
   Chord_Slash : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Slash);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   ----------------------------------------------------------------------------
   --  CuBit.UI.Tree_Tables.Rows Instantiation over Archives_Model
   ----------------------------------------------------------------------------
   function Tree_Item_Total (M : AM.Studio_Archive) return TT.Item_Count is
     (TT.Item_Count (M.Node_Total));

   function Tree_Depth (M : AM.Studio_Archive; I : TT.Item_Index) return Natural is
     (if I <= M.Node_Total then M.Nodes (I).Depth else 0);

   function Tree_Expandable (M : AM.Studio_Archive; I : TT.Item_Index) return Boolean is
     (I <= M.Node_Total and then M.Nodes (I).Expandable);

   function Tree_Expanded (M : AM.Studio_Archive; I : TT.Item_Index) return Boolean is
     (I <= M.Node_Total and then M.Nodes (I).Expanded);

   function Tree_Is_Pager (M : AM.Studio_Archive; I : TT.Item_Index) return Boolean is
      pragma Unreferenced (M, I);
   begin
      return False;
   end Tree_Is_Pager;

   function Tree_Cell (M : AM.Studio_Archive; I : TT.Item_Index; Col : TT.Column_Index) return String is
   begin
      if I > M.Node_Total then
         return "";
      end if;
      declare
         N : AM.Tree_Node renames M.Nodes (I);
      begin
         case Col is
            when 1 => return AM.Node_Label (N);
            when 2 =>
               if N.Is_Dir and then N.Size_Bytes = 0 then
                  return "--";
               else
                  return AM.Format_Bytes (N.Size_Bytes);
               end if;
            when 3 =>
               if N.Is_Dir and then N.Size_Bytes = 0 then
                  return "--";
               else
                  return AM.Format_Packed (N.Size_Bytes, N.Packed_Bytes);
               end if;
            when 4 =>
               return CA.Safety_Label (N.Safety);
         end case;
      end;
   end Tree_Cell;

   function Tree_Cell_Note (M : AM.Studio_Archive; I : TT.Item_Index; Col : TT.Column_Index) return String is
      pragma Unreferenced (M, I, Col);
   begin
      return "";
   end Tree_Cell_Note;

   function Tree_Cell_Tone (M : AM.Studio_Archive; I : TT.Item_Index; Col : TT.Column_Index) return TT.Tone is
   begin
      if I > M.Node_Total then
         return TT.Normal;
      end if;
      declare
         N : AM.Tree_Node renames M.Nodes (I);
      begin
         if N.Safety /= CA.Safe_OK then
            return TT.Danger;
         elsif Col = 4 then
            return TT.Type_Tone;
         elsif Col in 2 | 3 then
            return TT.Muted_Tone;
         else
            return TT.Normal;
         end if;
      end;
   end Tree_Cell_Tone;

   function Ends_With (S, Suffix : String) return Boolean is
     (S'Length >= Suffix'Length and then S (S'Last - Suffix'Length + 1 .. S'Last) = Suffix);

   function Tree_Square
     (M : AM.Studio_Archive; I : TT.Item_Index; Has_Square : out Boolean) return UI.Color
   is
   begin
      Has_Square := True;
      if I > M.Node_Total then
         Has_Square := False;
         return 0;
      end if;
      declare
         N   : AM.Tree_Node renames M.Nodes (I);
         Lbl : constant String := AM.Node_Label (N);
      begin
         if N.Safety /= CA.Safe_OK then
            return 16#DC2626#; -- Crimson alert square for BLOCKED path
         elsif N.Is_Dir then
            return 16#D99B38#; -- Warm amber folder square
         elsif Ends_With (Lbl, ".adb") or else Ends_With (Lbl, ".ads") or else Ends_With (Lbl, ".ccl") then
            return 16#1D6F7D#; -- Steel-teal code/config square
         else
            return 16#64748B#; -- Cool slate document square
         end if;
      end;
   end Tree_Square;

   function Tree_Marked (M : AM.Studio_Archive; I : TT.Item_Index) return Boolean is
     (I <= M.Node_Total and then M.Nodes (I).Safety /= CA.Safe_OK);

   package Archive_Tree is new TT.Rows
     (Model      => AM.Studio_Archive,
      Item_Total => Tree_Item_Total,
      Depth      => Tree_Depth,
      Expandable => Tree_Expandable,
      Expanded   => Tree_Expanded,
      Is_Pager   => Tree_Is_Pager,
      Cell       => Tree_Cell,
      Cell_Note  => Tree_Cell_Note,
      Cell_Tone  => Tree_Cell_Tone,
      Square     => Tree_Square,
      Marked     => Tree_Marked);

   --  Build an Alloy Light-Theme Instrument Palette from CuBit.UI.Theme (24-bit RGB)
   function To_RGB24 (Col : UI.Color) return Inst.Color is
      use type UI.Color;
   begin
      return Inst.Color (Col and 16#00FF_FFFF#);
   end To_RGB24;

   function Alloy_Tree_Palette (Colors : UI.Theme) return Inst.Palette is
      P : Inst.Palette := Inst.Instrument;
   begin
      P.Workspace      := To_RGB24 (Colors.face);
      P.Pane           := To_RGB24 (Colors.field);
      P.Pane_Alt       := To_RGB24 (Colors.panel);
      P.Header         := To_RGB24 (Colors.panel);
      P.Header_Focus   := To_RGB24 (Colors.panel);
      P.Rule           := To_RGB24 (Colors.edge);
      P.Rule_Focus     := To_RGB24 (Colors.accent);
      P.Text           := To_RGB24 (Colors.text);
      P.Muted          := To_RGB24 (Colors.muted);
      P.Dim            := To_RGB24 (Colors.muted);
      P.Accent         := To_RGB24 (Colors.accent);
      P.Focus_Mark     := To_RGB24 (Colors.accent);
      P.Selection      := 16#C8E3ED#; -- Crisp frosted Alloy steel-teal selection
      P.Selection_Text := To_RGB24 (Colors.text);
      P.Caller_Line    := 16#D9E8EF#;
      P.Changed        := 16#DC2626#; -- Crimson left accent bar on BLOCKED rows
      P.Changed_Fill   := 16#FEE2E2#; -- Soft rose highlight on Status cell
      P.Danger         := 16#B91C1C#;
      P.Good           := 16#15803D#;
      P.Type_Name      := 16#15803D#; -- Crisp green "OK" in Status column
      P.Kind_Enum      := To_RGB24 (Colors.accent);
      P.Edge           := To_RGB24 (Colors.accent);
      return P;
   end Alloy_Tree_Palette;

   function Format_To_Combo (F : CA.Archive_Format) return Positive is
     (case F is
         when CA.Fmt_TAR_GZ             => 1,
         when CA.Fmt_ZIP                => 2,
         when CA.Fmt_TAR_ZST | CA.Fmt_ZST => 3,
         when others                    => 4);

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      AM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      V.Filter_Focus := False;
      V.Demo_Cycle := 0;
      V.Now_Ms := 0;
      Combo.Set_Selection (V.Format_Combo, Format_Model, Format_To_Combo (V.Model.Index.Format));
      LE.Initialize (V.Filter_Edit, "", Acc);
      pragma Unreferenced (Acc);

      V.Tree_View := (others => <>);
      V.Tree_View.Columns := 4;
      V.Tree_View.Starts := [0, 48, 66, 86];
      V.Tree_View.Marked_Column := 4;
      Archive_Tree.Refresh (V.Tree_View, V.Model);
      if V.Model.Selected_Node <= V.Model.Node_Total then
         V.Tree_View.Selected := TT.Item_Index (V.Model.Selected_Node);
      end if;
   end Initialize;

   ----------------------------------------------------------------------------
   --  Multiline Quick Preview Renderer inside sunken box
   ----------------------------------------------------------------------------
   procedure Draw_Preview_Text (C : UI.Canvas; R : UI.Rect; Text : String; Danger : Boolean; Colors : UI.Theme) is
      Line_H : constant Natural := 17;
      Max_L  : constant Natural := (if R.h > 10 then (R.h - 10) / Line_H else 1);
      Max_Ch : constant Natural :=
        (if R.w > 18 then (R.w - 18) / Metrics.Mono_Advance else 12);
      Pos    : Positive := Text'First;
      Row    : Natural := 0;
      Ink    : constant UI.Color := (if Danger then UI.Color (16#FFB9_1C1C#) else Colors.text);
      Clip   : constant UI.Canvas :=
        UI.With_Clip (C, (R.x + 4, R.y + 4, (if R.w > 8 then R.w - 8 else 0),
                          (if R.h > 8 then R.h - 8 else 0)));
   begin
      UI.Fill_Rect (C, R, (if Danger then UI.Color (16#FFFF_F5F5#) else Colors.field));
      UI.Stroke_Rect (C, R, Colors.edge, Colors.highlight);
      while Pos <= Text'Last and then Row < Max_L loop
         declare
            Eol : Natural := Pos;
         begin
            while Eol <= Text'Last and then Text (Eol) /= ASCII.LF loop
               Eol := Eol + 1;
            end loop;
            declare
               Raw_Len : constant Natural := Eol - Pos;
            begin
               if Raw_Len > 0 then
                  if Raw_Len > Max_Ch and then Max_Ch > 3 then
                     UI.Draw_Code_Text_Transparent
                       (Clip, R.x + 8, R.y + 6 + Row * Line_H,
                        Text (Pos .. Pos + Max_Ch - 4) & "...", Ink);
                  else
                     UI.Draw_Code_Text_Transparent
                       (Clip, R.x + 8, R.y + 6 + Row * Line_H,
                        Text (Pos .. Pos + Raw_Len - 1), Ink);
                  end if;
               end if;
            end;
            Row := Row + 1;
            exit when Eol > Text'Last;
            Pos := Eol + 1;
         end;
      end loop;
   end Draw_Preview_Text;

   ----------------------------------------------------------------------------
   --  Main Render
   ----------------------------------------------------------------------------
   procedure Render
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Full   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Pad      : constant Natural := Metrics.Space_M;
      Bar_H    : constant Natural := 38;
      Prog_H   : constant Natural := 44;
      Status_H : constant Natural := 24;
      Status_R : constant UI.Rect :=
        (Full.x,
         (if Full.h > Status_H then Full.y + Full.h - Status_H else Full.y),
         Full.w,
         Natural'Min (Status_H, Full.h));
      Menu_Rect : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Work_H   : constant Natural := (if Full.h > Status_H + Menu_Rect.h then Full.h - Status_H - Menu_Rect.h else 0);
      Root_V   : Stacks.VStack :=
        Stacks.Make_VStack ((X => Stacks.Layout_Coord (Full.x),
                             Y => Stacks.Layout_Coord (Full.y + Menu_Rect.h),
                             W => Stacks.Layout_Coord (Full.w),
                             H => Stacks.Layout_Coord (Work_H)),
                            Gap => 0);
      Menu_Def : constant Menus.Model := Build_Menu_Model;

      Top_Box  : Stacks.Box;
      Prog_Box : Stacks.Box;
      Body_Box : Stacks.Box;
      Fmt_R    : UI.Rect := (0, 0, 0, 0);
      Fmt_Def  : constant Combo.Model := Format_Model;
      Left_Pane, Right_Pane : UI.Rect;
      Btn_R    : UI.Widget_Result;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      --  Keep Tree_View in sync with Model
      Archive_Tree.Refresh (V.Tree_View, V.Model);
      if V.Model.Node_Total > 0 and then V.Model.Selected_Node <= V.Model.Node_Total then
         V.Tree_View.Selected := TT.Item_Index (V.Model.Selected_Node);
      end if;

      -------------------------------------------------------------------------
      --  1. Top Machined 3D Toolbar
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Box);
      declare
         Bar_R : constant UI.Rect := Stacks.To_Rect (Top_Box);
         Inner : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => 7);
         Slot  : Stacks.Box;
         W_Opn : constant Natural := Widgets.Button_Width ("Open", Chord_Ctrl_O);
         W_New : constant Natural := Widgets.Button_Width ("New", Chord_Ctrl_N);
         W_Add : constant Natural := Widgets.Button_Width ("+ Add");
         W_Ext : constant Natural := Widgets.Button_Width ("Extract All", Chord_Ctrl_E);
         W_Tst : constant Natural := Widgets.Button_Width ("Test Integrity");
         W_Fmt : constant Natural := Combo.Preferred_Width (Fmt_Def, Min_Width => 144);
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Opn), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_OPEN, Stacks.To_Rect (Slot), Damage, Colors,
                         "Open", Btn_R, hint => Chord_Ctrl_O);
         if Btn_R.activated then
            Action := Action_Open_Cycle;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_New), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_NEW, Stacks.To_Rect (Slot), Damage, Colors,
                         "New", Btn_R, hint => Chord_Ctrl_N);
         if Btn_R.activated then
            Action := Action_New_Archive;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Add), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ADD, Stacks.To_Rect (Slot), Damage, Colors,
                         "+ Add", Btn_R);
         if Btn_R.activated then
            Action := Action_Add_File;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Ext), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_EXTRACT, Stacks.To_Rect (Slot), Damage, Colors,
                         "Extract All", Btn_R, hint => Chord_Ctrl_E);
         if Btn_R.activated then
            Action := Action_Extract_All;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Tst), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_TEST, Stacks.To_Rect (Slot), Damage, Colors,
                         "Test Integrity", Btn_R);
         if Btn_R.activated then
            Action := Action_Test_Integrity;
         end if;

         --  Right side: Filter Text_Field + Format Combo_Box
         Stacks.Take_Right (Row_H, 184, Slot);
         declare
            FR  : constant UI.Rect := Stacks.To_Rect (Slot);
            Txt : constant String := LE.Content (V.Filter_Edit);
            Disp : constant String :=
              (if Txt'Length > 0 or else V.Filter_Focus then Txt else "Filter files...");
         begin
            if V.Filter_Focus then
               UI_St.keyboardItem := UI.State.Widget_ID (ID_FILTER_EDIT);
               UI_St.textCursor := LE.Cursor (V.Filter_Edit) - 1;
               UI_St.textSelectionStart := LE.Selection_First (V.Filter_Edit) - 1;
               UI_St.textSelectionEnd := LE.Selection_Last (V.Filter_Edit) - 1;
            elsif UI_St.keyboardItem = UI.State.Widget_ID (ID_FILTER_EDIT) then
               UI_St.keyboardItem := UI.State.NO_ITEM;
            end if;
            Widgets.Text_Field (C, UI_St, Map, ID_FILTER_EDIT, FR, Damage, Colors, Disp, Btn_R);
            if Btn_R.activated then
               V.Filter_Focus := True;
            end if;
         end;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (W_Fmt), Slot);
         Fmt_R := Stacks.To_Rect (Slot);
      end;

      -------------------------------------------------------------------------
      --  2. Verification / Extraction Progress & Busy Strip
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Prog_H), Prog_Box);
      declare
         PR   : constant UI.Rect := Stacks.To_Rect (Prog_Box);
         BarR : constant UI.Rect :=
           (PR.x + Pad, PR.y + 6, (if PR.w > 2 * Pad then PR.w - 2 * Pad else 0), 12);
      begin
         if V.Model.Work /= AM.Work_Idle then
            UI.Busy_Bars.Draw (C, (BarR.x, BarR.y, BarR.w, BarR.h),
                               Colors, V.Now_Ms);
         else
            UI.Draw_Progress_Bar (C, BarR, Colors, 0, 100, V.Model.Progress_Pct);
         end if;
         UI.Draw_UI_Text_Transparent
           (C, BarR.x + 2, BarR.y + BarR.h + 5, AM.Banner_Str (V.Model), Colors.text);
      end;

      -------------------------------------------------------------------------
      --  3. Main 65/35 Split Workspace
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Main_R : constant UI.Rect :=
           (Body_R.x + Pad, Body_R.y + 4,
            (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
            (if Body_R.h > 10 then Body_R.h - 10 else 0));
      begin
         if not V.Split_Sized and then Main_R.w > 420 then
            V.Split_Pos := (Main_R.w * 65) / 100;
            V.Split_Sized := True;
         end if;
         Widgets.Split_Pane
           (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Damage, Colors,
            vertical => True, position => V.Split_Pos,
            first => Left_Pane, second => Right_Pane, minFirst => 380, minSecond => 280);
      end;

      -------------------------------------------------------------------------
      --  3A. Left Pane: Archive Contents (Badges + CuBit.UI.Tree_Tables.Rows)
      -------------------------------------------------------------------------
      declare
         Left_In : UI.Rect;
         Title   : constant String := "Archive Contents - " & AM.Name_Str (V.Model);
      begin
         Widgets.Group_Box (C, Left_Pane, Colors, Title, Left_In, padding => 10);
         declare
            Badge_Row_H : constant Natural := 28;
            BX          : Natural := Left_In.x;
            BY          : constant Natural := Left_In.y;
            Safe_Lbl    : constant String :=
              (if V.Model.Index.Blocked_Count = 0 then "Confined Paths: OK"
               else Trim_Nat (V.Model.Index.Blocked_Count) & " Blocked Traversal");
            Safe_Bad    : constant Boolean := V.Model.Index.Blocked_Count > 0;
            Safe_W      : constant Natural :=
              (if Safe_Bad then Widgets.Badge_Width (Safe_Lbl)
               else Widgets.Metadata_Width (Safe_Lbl, with_dot => True));
            Ratio_Lbl   : constant String :=
              CA.Format_Name (V.Model.Index.Format) & "  |  "
              & AM.Format_Ratio_Saved (V.Model.Index.Total_Uncompressed, V.Model.Index.Total_Compressed);
            Ratio_W     : constant Natural := Widgets.Metadata_Width (Ratio_Lbl);
            Tree_R      : constant UI.Rect :=
              (Left_In.x, Left_In.y + Badge_Row_H, Left_In.w,
               (if Left_In.h > Badge_Row_H then Left_In.h - Badge_Row_H else 0));
            Inner_Tree  : constant UI.Rect :=
              (Tree_R.x + 1, Tree_R.y + 1,
               (if Tree_R.w > 2 then Tree_R.w - 2 else 0),
               (if Tree_R.h > 2 then Tree_R.h - 2 else 0));
         begin
            if Safe_Bad then
               Widgets.Badge (C, (BX, BY, Safe_W, 22), Colors, Safe_Lbl, Widgets.Badge_Danger);
            else
               Widgets.Metadata_Item
                 (C, (BX, BY, Safe_W, 22), Colors, Safe_Lbl,
                  dot_color => Colors.good, with_dot => True, muted => False);
            end if;
            BX := BX + Safe_W + 12;
            Widgets.Metadata_Item (C, (BX, BY, Ratio_W, 22), Colors, Ratio_Lbl, muted => True);

            V.Tree_Area := Inner_Tree;
            UI.Fill_Rect (C, Tree_R, Colors.field);
            UI.Stroke_Rect (C, Tree_R, Colors.edge, Colors.highlight);
            Ctrls.Add_Surface (Map, ID_TREE_SURF, Inner_Tree);
            Archive_Tree.Draw
              (C, Inner_Tree, V.Model, V.Tree_View, "Name|Size|Packed|Status",
               Focused => not V.Filter_Focus, Colors => Alloy_Tree_Palette (Colors));
         end;
      end;

      -------------------------------------------------------------------------
      --  3B. Right Pane: Archive Summary + Quick Preview + Safety Guard
      -------------------------------------------------------------------------
      declare
         RV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Right_Pane), Gap => Metrics.Space_M);
         Sum_Box : Stacks.Box;
         Prv_Box : Stacks.Box;
         Saf_Box : Stacks.Box;
         Sum_In, Prv_In, Saf_In : UI.Rect;
      begin
         --  1) Archive Summary
         Stacks.Take_Top (RV, 154, Sum_Box);
         Widgets.Group_Box (C, Stacks.To_Rect (Sum_Box), Colors, "Archive Summary", Sum_In, padding => 10);
         declare
            Row_H : constant Natural := 22;
            Ent_S : constant String :=
              Trim_Nat (V.Model.Index.File_Count) & " files, "
              & Trim_Nat (V.Model.Index.Dir_Count) & " folders";
            Lim_S : constant String :=
              AM.Format_Bytes (V.Model.Policy.Max_Total_Bytes) & " max";
         begin
            Widgets.Key_Value (C, (Sum_In.x, Sum_In.y, Sum_In.w, Row_H), Colors,
                               "Format:", CA.Format_Name (V.Model.Index.Format));
            Widgets.Key_Value (C, (Sum_In.x, Sum_In.y + Row_H, Sum_In.w, Row_H), Colors,
                               "Entries:", Ent_S);
            Widgets.Key_Value (C, (Sum_In.x, Sum_In.y + Row_H * 2, Sum_In.w, Row_H), Colors,
                               "Uncompressed:", AM.Format_Bytes (V.Model.Index.Total_Uncompressed));
            Widgets.Key_Value (C, (Sum_In.x, Sum_In.y + Row_H * 3, Sum_In.w, Row_H), Colors,
                               "Compressed:", AM.Format_Bytes (V.Model.Index.Total_Compressed));
            Widgets.Key_Value (C, (Sum_In.x, Sum_In.y + Row_H * 4, Sum_In.w, Row_H), Colors,
                               "Safety Limit:", Lim_S);
         end;

         --  2) Middle Quick Preview (flexible height above 152px Safety Guard)
         declare
            Rem_H : constant Natural := Natural (Stacks.Remaining_V (RV).H);
            Saf_H : constant Natural := 152;
            Prv_H : constant Natural :=
              (if Rem_H > Saf_H + Metrics.Space_M + 80
               then Rem_H - Saf_H - Metrics.Space_M
               else 100);
            Sel_Path : constant String :=
              (if V.Model.Node_Total > 0 and then V.Model.Selected_Node <= V.Model.Node_Total
               then AM.Node_Label (V.Model.Nodes (V.Model.Selected_Node))
               else "none");
            Sel_Danger : constant Boolean :=
              V.Model.Node_Total > 0 and then V.Model.Selected_Node <= V.Model.Node_Total
              and then V.Model.Nodes (V.Model.Selected_Node).Safety /= CA.Safe_OK;
            Meta_S : constant String :=
              (if V.Model.Node_Total > 0 and then V.Model.Selected_Node <= V.Model.Node_Total
               then "CRC-32: " & AM.Format_Hex32 (V.Model.Nodes (V.Model.Selected_Node).CRC32)
                    & "  |  Method: " & CA.Method_Name (V.Model.Nodes (V.Model.Selected_Node).Method)
               else "");
         begin
            Stacks.Take_Top (RV, Stacks.Layout_Coord (Prv_H), Prv_Box);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Prv_Box), Colors, "Quick Preview - " & Sel_Path, Prv_In, padding => 10);
            declare
               Text_R : constant UI.Rect :=
                 (Prv_In.x, Prv_In.y, Prv_In.w,
                  (if Prv_In.h > 24 then Prv_In.h - 24 else Prv_In.h));
            begin
               Draw_Preview_Text (C, Text_R, AM.Selected_Preview (V.Model), Sel_Danger, Colors);
               if Prv_In.h >= 24 then
                  UI.Draw_UI_Text_Transparent
                    (C, Prv_In.x + 2, Text_R.y + Text_R.h + 6, Meta_S, Colors.muted);
               end if;
            end;
         end;

         --  3) Bottom Extraction Safety Guard
         Saf_Box := Stacks.Remaining_V (RV);
         Widgets.Group_Box (C, Stacks.To_Rect (Saf_Box), Colors, "Extraction Safety Guard", Saf_In, padding => 10);
         declare
            Blk_V : Boolean := V.Model.Policy.Block_Traversal;
            Spc_V : Boolean := V.Model.Policy.Skip_Specials;
            CRC_V : Boolean := V.Model.Policy.Verify_Checksums;
            EW    : constant Natural := Widgets.Button_Width ("Extract Safe Entries");
         begin
            Widgets.Checkbox
              (C, UI_St, Map, ID_CHK_TRAVERSE, (Saf_In.x, Saf_In.y, Saf_In.w, 22),
               Damage, Colors, Blk_V, Btn_R, label => "Block path traversal (../, /abs)");
            if Blk_V /= V.Model.Policy.Block_Traversal then
               V.Model.Policy.Block_Traversal := Blk_V;
               AM.Rebuild_Tree (V.Model);
            end if;

            Widgets.Checkbox
              (C, UI_St, Map, ID_CHK_SPECIALS, (Saf_In.x, Saf_In.y + 26, Saf_In.w, 22),
               Damage, Colors, Spc_V, Btn_R, label => "Skip symlinks & device nodes");
            if Spc_V /= V.Model.Policy.Skip_Specials then
               V.Model.Policy.Skip_Specials := Spc_V;
               AM.Rebuild_Tree (V.Model);
            end if;

            Widgets.Checkbox
              (C, UI_St, Map, ID_CHK_CRC, (Saf_In.x, Saf_In.y + 52, Saf_In.w, 22),
               Damage, Colors, CRC_V, Btn_R, label => "Verify CRC-32 checksums");
            if CRC_V /= V.Model.Policy.Verify_Checksums then
               V.Model.Policy.Verify_Checksums := CRC_V;
               AM.Rebuild_Tree (V.Model);
            end if;

            Widgets.Button
              (C, UI_St, Map, ID_BTN_SAFE_EXT, (Saf_In.x, Saf_In.y + 82, EW, 28),
               Damage, Colors, "Extract Safe Entries", Btn_R);
            if Btn_R.activated then
               Action := Action_Extract_All;
            end if;
         end;
      end;

      -------------------------------------------------------------------------
      --  4. Bottom Status Line (CuBit.UI.Status_Lines with raised keycaps)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String :=
           Trim_Nat (V.Model.Index.Entry_Count) & " entries ("
           & Trim_Nat (V.Model.Index.Blocked_Count) & " blocked)  |  "
           & CA.Format_Name (V.Model.Index.Format);
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Ctrl_O, "open");
         SL.Add_Hint (Line, Chord_Ctrl_E, "extract");
         SL.Add_Hint (Line, Chord_T, "test");
         SL.Add_Hint (Line, Chord_Slash, "find");
         SL.Draw (C, Status_R, Colors, Lead, Line, "Safe Extraction");
      end;

      -------------------------------------------------------------------------
      --  5. Top-Layer Format Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      Combo.Sync_Selection (V.Format_Combo, Fmt_Def, Format_To_Combo (V.Model.Index.Format));
      Combo.Draw (C, Map, V.Format_Combo, Fmt_Def, ID_FMT_COMBO, Fmt_R, Colors,
                  Focused => False, Enabled => True);
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));
   end Render;

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out Ctrls.Control_Map;
      Target  : Ctrls.Control_ID;
      PAction : Ctrls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Fmt_Def : constant Combo.Model := Format_Model;
      Chg     : Boolean := False;
      Hnd     : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model;
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_OPEN    => Action := Action_Open_Cycle;
                  when CMD_NEW     => Action := Action_New_Archive;
                  when CMD_ADD     => Action := Action_Add_File;
                  when CMD_EXTRACT => Action := Action_Extract_All;
                  when CMD_TEST    => Action := Action_Test_Integrity;
                  when CMD_CLOSE   => Action := Action_Close;
                  when others      => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Format_Combo) or else Combo.Is_Combo_Control (ID_FMT_COMBO, Target) then
         Combo.Handle_Pointer (V.Format_Combo, Fmt_Def, Map, ID_FMT_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Format_Combo);
               Ok  : Boolean := False;
            begin
               case Sel is
                  when 1 => AM.Create_Sample_Archive (V.Model, "cubit-bundle.tar.gz", CA.Fmt_TAR_GZ, Ok);
                  when 2 => AM.Create_Sample_Archive (V.Model, "cubit-bundle.zip", CA.Fmt_ZIP, Ok);
                  when 3 => AM.Create_Sample_Archive (V.Model, "cubit-bundle.tar.zst", CA.Fmt_TAR_ZST, Ok);
                  when 4 => AM.Create_Sample_Archive (V.Model, "cubit-bundle.tar", CA.Fmt_TAR, Ok);
                  when others => null;
               end case;
               if Ok then
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
                  Action := Action_Progress_Changed;
               end if;
            end;
         end if;
         Handled := Hnd;
         return;
      end if;

      if PAction = Ctrls.Pointer_Press then
         if Target = ID_FILTER_EDIT then
            V.Filter_Focus := True;
            Handled := True;
            return;
         else
            V.Filter_Focus := False;
         end if;

         if UI.Point_In_Rect (X, Y, V.Tree_Area) and then V.Model.Node_Total > 0 then
            declare
               W    : TT.Wish := TT.No_Wish;
               Item : TT.Item_Index := 1;
            begin
               Archive_Tree.Click (V.Tree_View, V.Model, V.Tree_Area, X, Y, W, Item);
               if W = TT.Toggle then
                  AM.Toggle_Node (V.Model, AM.Node_Index (Item));
                  V.Model.Selected_Node := AM.Node_Index (Item);
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
                  Handled := True;
               elsif W = TT.Moved then
                  V.Model.Selected_Node := AM.Node_Index (Item);
                  Handled := True;
               end if;
            end;
         end if;
      end if;
   end Handle_Pointer;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      K    : constant Keys.Key := Key;
      Ctrl : constant Boolean := Mods (Keys.Ctrl);
   begin
      Handled := False;
      Action := Action_None;

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) then
         case K is
            when Keys.O => Action := Action_Open_Cycle; Handled := True; return;
            when Keys.N => Action := Action_New_Archive; Handled := True; return;
            when Keys.E => Action := Action_Extract_All; Handled := True; return;
            when Keys.F => V.Filter_Focus := True; Handled := True; return;
            when Keys.Q => Action := Action_Close; Handled := True; return;
            when others => null;
         end case;
      end if;

      if not V.Filter_Focus then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model;
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_OPEN    => Action := Action_Open_Cycle;
                  when CMD_NEW     => Action := Action_New_Archive;
                  when CMD_ADD     => Action := Action_Add_File;
                  when CMD_EXTRACT => Action := Action_Extract_All;
                  when CMD_TEST    => Action := Action_Test_Integrity;
                  when CMD_CLOSE   => Action := Action_Close;
                  when others      => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if V.Filter_Focus then
         if K = Keys.Escape then
            declare
               Acc : Boolean := False;
            begin
               V.Filter_Focus := False;
               LE.Initialize (V.Filter_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            AM.Set_Filter (V.Model, "");
            Archive_Tree.Refresh (V.Tree_View, V.Model);
            Handled := True;
            return;
         elsif K = Keys.Enter then
            V.Filter_Focus := False;
            Handled := True;
            return;
         elsif K = Keys.Backspace then
            declare
               Mod_E : Boolean := False;
            begin
               LE.Backspace (V.Filter_Edit, Mod_E);
               if Mod_E then
                  AM.Set_Filter (V.Model, LE.Content (V.Filter_Edit));
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
               end if;
            end;
            Handled := True;
            return;
         elsif K = Keys.Delete then
            declare
               Mod_E : Boolean := False;
            begin
               LE.Delete_Forward (V.Filter_Edit, Mod_E);
               if Mod_E then
                  AM.Set_Filter (V.Model, LE.Content (V.Filter_Edit));
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
               end if;
            end;
            Handled := True;
            return;
         else
            Handled := True;
            return;
         end if;
      end if;

      if K = Keys.Slash then
         V.Filter_Focus := True;
         Handled := True;
         return;
      elsif K = Keys.T then
         Action := Action_Test_Integrity;
         Handled := True;
         return;
      end if;

      if V.Model.Node_Total > 0 then
         declare
            W    : TT.Wish := TT.No_Wish;
            Item : TT.Item_Index := 1;
         begin
            Archive_Tree.Key (V.Tree_View, V.Model, V.Tree_Area, K, W, Item);
            case W is
               when TT.Moved =>
                  V.Model.Selected_Node := AM.Node_Index (Item);
                  Handled := True;
               when TT.Expand =>
                  AM.Expand_Node (V.Model, AM.Node_Index (Item), True);
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
                  Handled := True;
               when TT.Collapse =>
                  AM.Expand_Node (V.Model, AM.Node_Index (Item), False);
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
                  Handled := True;
               when TT.Toggle =>
                  AM.Toggle_Node (V.Model, AM.Node_Index (Item));
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
                  Handled := True;
               when others => null;
            end case;
         end;
      end if;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Mod_E : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;
      if V.Filter_Focus and then Text'Length > 0 then
         LE.Insert (V.Filter_Edit, Text, Mod_E);
         if Mod_E then
            AM.Set_Filter (V.Model, LE.Content (V.Filter_Edit));
            Archive_Tree.Refresh (V.Tree_View, V.Model);
         end if;
         Handled := True;
      end if;
   end Handle_Text;
end Archives_View;
