------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit.UI Alloy View implementation for Document & PDF Viewer (docs.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Document;
with CuBit.Keys;
with CuBit.UI.Icons;
with CuBit.UI.Instrument;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Tree_Tables.Rows;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Docs_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package LE      renames Search_Edits;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package TT      renames CuBit.UI.Tree_Tables;
   package Inst    renames CuBit.UI.Instrument;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package CD      renames CuBit.Document;
   package DM      renames Docs_Model;

   use type Keys.Key;
   use type CD.Document_Ptr, CD.Element_Kind;
   use type DM.Sidebar_Mode, DM.Zoom_Mode;
   use type TT.Wish, Ctrls.Pointer_Action, UI.State.Widget_ID;

   --  Control IDs (Combo_Boxes reserves 200..266)
   ID_BTN_OPEN    : constant Ctrls.Control_ID := 10;
   ID_BTN_OUTLINE : constant Ctrls.Control_ID := 11;
   ID_BTN_PREV    : constant Ctrls.Control_ID := 12;
   ID_BTN_NEXT    : constant Ctrls.Control_ID := 13;
   ID_BTN_ZOUT    : constant Ctrls.Control_ID := 14;
   ID_BTN_ZIN     : constant Ctrls.Control_ID := 15;
   ID_BTN_BKM     : constant Ctrls.Control_ID := 16;
   ID_SEARCH_EDIT : constant Ctrls.Control_ID := 17;

   ID_SPLIT_MAIN  : constant Ctrls.Control_ID := 20;
   ID_SIDE_SEG    : constant Ctrls.Control_ID := 22; -- 22..24
   ID_OUTL_SURF   : constant Ctrls.Control_ID := 26;
   ID_BKM_SURF    : constant Ctrls.Control_ID := 27;

   ID_ZOOM_COMBO  : constant Combo.ID_Base    := 200; -- 200..266
   ID_MENU_BASE   : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT    : constant Positive := 24;
   CMD_OPEN       : constant Natural := 1;
   CMD_CLOSE      : constant Natural := 2;
   CMD_SIDEBAR    : constant Natural := 10;
   CMD_BOOKMARK   : constant Natural := 11;
   CMD_ZIN        : constant Natural := 12;
   CMD_ZOUT       : constant Natural := 13;
   CMD_PREV       : constant Natural := 20;
   CMD_NEXT       : constant Natural := 21;
   CMD_FIND       : constant Natural := 22;

   M_FILE_TXT     : aliased constant String := "File";
   M_VIEW_TXT     : aliased constant String := "View";
   M_GO_TXT       : aliased constant String := "Go";
   MI_OPEN_TXT    : aliased constant String := "Open Document...";
   MI_CLOSE_TXT   : aliased constant String := "Close";
   MI_SIDE_TXT    : aliased constant String := "Show Sidebar";
   MI_BKM_TXT     : aliased constant String := "Toggle Bookmark";
   MI_ZIN_TXT     : aliased constant String := "Zoom In";
   MI_ZOUT_TXT    : aliased constant String := "Zoom Out";
   MI_PREV_TXT    : aliased constant String := "Previous Page";
   MI_NEXT_TXT    : aliased constant String := "Next Page";
   MI_FIND_TXT    : aliased constant String := "Find in Document";
   CHORD_CLOSE    : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Menus (3) := (Caption => M_GO_TXT'Access, Mnemonic => 'G');
      Mdl.Item_Count := 9;
      Mdl.Items (1) := (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.O), Mnemonic => 'O', Command => CMD_OPEN, Separator => True, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (3) := (Parent => 2, Caption => MI_SIDE_TXT'Access, Mnemonic => 'S', Command => CMD_SIDEBAR, Checked => V.Model.Sidebar_Open, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_BKM_TXT'Access, Hint => Keys."+" (Keys.B), Mnemonic => 'B', Command => CMD_BOOKMARK, Separator => True, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_ZIN_TXT'Access, Mnemonic => 'I', Command => CMD_ZIN, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_ZOUT_TXT'Access, Mnemonic => 'O', Command => CMD_ZOUT, others => <>);
      Mdl.Items (7) := (Parent => 3, Caption => MI_PREV_TXT'Access, Hint => Keys."+" (Keys.Left), Mnemonic => 'P', Command => CMD_PREV, others => <>);
      Mdl.Items (8) := (Parent => 3, Caption => MI_NEXT_TXT'Access, Hint => Keys."+" (Keys.Right), Mnemonic => 'N', Command => CMD_NEXT, Separator => True, others => <>);
      Mdl.Items (9) := (Parent => 3, Caption => MI_FIND_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.F), Mnemonic => 'F', Command => CMD_FIND, others => <>);
      return Mdl;
   end Build_Menu_Model;

   Z_1 : aliased constant String := "Fit Width";
   Z_2 : aliased constant String := "Fit Page";
   Z_3 : aliased constant String := "100%";
   Z_4 : aliased constant String := "125%";
   Z_5 : aliased constant String := "150%";

   S_0 : aliased constant String := "Outline";
   S_1 : aliased constant String := "Bookmarks";
   S_2 : aliased constant String := "Info";
   Side_Labels : constant Widgets.Tab_Title_List := [S_0'Access, S_1'Access, S_2'Access];

   Chord_Ctrl_O : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.O);
   Chord_Left  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Left);
   Chord_Right : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Right);
   Chord_Slash : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Slash);
   Chord_B     : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.B);

   function Zoom_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 5;
      Def.Choices (1) := (Caption => Z_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => Z_2'Access, Enabled => True);
      Def.Choices (3) := (Caption => Z_3'Access, Enabled => True);
      Def.Choices (4) := (Caption => Z_4'Access, Enabled => True);
      Def.Choices (5) := (Caption => Z_5'Access, Enabled => True);
      return Def;
   end Zoom_Model;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Find_CI (Hay, Needle : String; Start : Positive) return Natural is
   begin
      if Needle'Length = 0 or else Start > Hay'Last or else Needle'Length > Hay'Last - Start + 1 then
         return 0;
      end if;
      for I in Start .. Hay'Last - Needle'Length + 1 loop
         declare
            Ok : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Hay (I + J)) /= To_Lower (Needle (Needle'First + J)) then
                  Ok := False;
                  exit;
               end if;
            end loop;
            if Ok then return I; end if;
         end;
      end loop;
      return 0;
   end Find_CI;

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
      P.Selection      := 16#C8E3ED#;
      P.Selection_Text := To_RGB24 (Colors.text);
      P.Caller_Line    := 16#D9E8EF#;
      P.Changed        := To_RGB24 (Colors.accent);
      P.Changed_Fill   := 16#E0F2FE#;
      P.Danger         := 16#B91C1C#;
      P.Good           := 16#15803D#;
      P.Type_Name      := 16#1D6F7D#;
      P.Kind_Enum      := To_RGB24 (Colors.accent);
      P.Edge           := To_RGB24 (Colors.accent);
      return P;
   end Alloy_Tree_Palette;

   ----------------------------------------------------------------------------
   --  Outline TOC Tree_Tables.Rows Instantiation
   ----------------------------------------------------------------------------
   function O_Total (M : DM.Reader_State) return TT.Item_Count is
     (if M.Doc /= null then TT.Item_Count (M.Doc.Outline_Count) else 0);
   function O_Depth (M : DM.Reader_State; I : TT.Item_Index) return Natural is
     (if M.Doc /= null and then I <= M.Doc.Outline_Count then M.Doc.Outline (I).Depth else 0);
   function O_Expable (M : DM.Reader_State; I : TT.Item_Index) return Boolean is
     (M.Doc /= null and then I <= M.Doc.Outline_Count and then M.Doc.Outline (I).Expandable);
   function O_Exped (M : DM.Reader_State; I : TT.Item_Index) return Boolean is
     (M.Doc /= null and then I <= M.Doc.Outline_Count and then M.Doc.Outline (I).Expanded);
   function O_Pager (M : DM.Reader_State; I : TT.Item_Index) return Boolean is
      pragma Unreferenced (M, I);
   begin
      return False;
   end O_Pager;

   function O_Cell (M : DM.Reader_State; I : TT.Item_Index; Col : TT.Column_Index) return String is
   begin
      if M.Doc = null or else I > M.Doc.Outline_Count then return ""; end if;
      case Col is
         when 1 => return CD.Outline_Title (M.Doc.Outline (I));
         when 2 => return Trim_Nat (M.Doc.Outline (I).Target_Page);
         when others => return "";
      end case;
   end O_Cell;

   function O_Note (M : DM.Reader_State; I : TT.Item_Index; Col : TT.Column_Index) return String is
      pragma Unreferenced (M, I, Col);
   begin
      return "";
   end O_Note;

   function O_Tone (M : DM.Reader_State; I : TT.Item_Index; Col : TT.Column_Index) return TT.Tone is
      pragma Unreferenced (M, I);
   begin
      return (if Col = 2 then TT.Muted_Tone else TT.Normal);
   end O_Tone;

   function O_Square (M : DM.Reader_State; I : TT.Item_Index; Has_Square : out Boolean) return UI.Color is
      pragma Unreferenced (M, I);
   begin
      Has_Square := False;
      return 0;
   end O_Square;

   function O_Marked (M : DM.Reader_State; I : TT.Item_Index) return Boolean is
      pragma Unreferenced (M, I);
   begin
      return False;
   end O_Marked;

   package Outline_Rows is new TT.Rows
     (Model      => DM.Reader_State,
      Item_Total => O_Total,
      Depth      => O_Depth,
      Expandable => O_Expable,
      Expanded   => O_Exped,
      Is_Pager   => O_Pager,
      Cell       => O_Cell,
      Cell_Note  => O_Note,
      Cell_Tone  => O_Tone,
      Square     => O_Square,
      Marked     => O_Marked);

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      DM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Sized := False;
      V.Search_Focus := False;
      Combo.Set_Selection (V.Zoom_Combo, Zoom_Model, DM.Zoom_Mode'Pos (V.Model.Zoom) + 1);
      LE.Initialize (V.Search_Edit, "", Acc);
      pragma Unreferenced (Acc);

      V.Outline_Tree := (others => <>);
      V.Outline_Tree.Columns := 2;
      V.Outline_Tree.Starts := [0, 86, 100, 100];
      Outline_Rows.Refresh (V.Outline_Tree, V.Model);
      if V.Model.Doc /= null and then V.Model.Selected_Outl <= V.Model.Doc.Outline_Count then
         V.Outline_Tree.Selected := TT.Item_Index (V.Model.Selected_Outl);
      end if;
   end Initialize;

   ----------------------------------------------------------------------------
   --  Paper Page Renderer (Text Wrap + Highlighted Search Hits + Diagram + Table)
   ----------------------------------------------------------------------------
   procedure Draw_Highlighted_Line
     (C      : UI.Canvas;
      X, Y   : Natural;
      Text   : String;
      Query  : String;
      Ink    : UI.Color)
   is
      Pos : Natural := Text'First;
   begin
      if Query'Length > 0 then
         while Pos <= Text'Last loop
            declare
               Hit : constant Natural := Find_CI (Text, Query, Pos);
            begin
               exit when Hit = 0;
               declare
                  Prefix_W : constant Natural :=
                    (if Hit > Text'First then UI.UI_Text_Width (Text (Text'First .. Hit - 1)) else 0);
                  Match_W  : constant Natural := UI.UI_Text_Width (Text (Hit .. Hit + Query'Length - 1));
               begin
                  UI.Fill_Rect (C, (X + Prefix_W - 1, Y - 1, Match_W + 2, 17), UI.Color (16#FFFE_F08A#));
               end;
               Pos := Hit + Query'Length;
            end;
         end loop;
      end if;
      UI.Draw_UI_Text_Transparent (C, X, Y, Text, Ink);
   end Draw_Highlighted_Line;

   procedure Draw_Wrapped_Paragraph
     (C     : UI.Canvas;
      X     : Natural;
      Y     : in out Natural;
      Max_W : Natural;
      Max_Y : Natural;
      Text  : String;
      Query : String;
      Ink   : UI.Color)
   is
      Line_H : constant Natural := 19;
      Pos    : Natural := Text'First;
   begin
      while Pos <= Text'Last and then Y + Line_H <= Max_Y loop
         while Pos <= Text'Last and then Text (Pos) = ' ' loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Text'Last;

         declare
            Best_End : Natural := Pos;
            Cur      : Natural := Pos;
         begin
            while Cur <= Text'Last loop
               declare
                  Word_End : Natural := Cur;
               begin
                  while Word_End <= Text'Last and then Text (Word_End) /= ' ' loop
                     Word_End := Word_End + 1;
                  end loop;
                  declare
                     Cand : constant Natural := Word_End - 1;
                  begin
                     if UI.UI_Text_Width (Text (Pos .. Cand)) <= Max_W then
                        Best_End := Cand;
                        Cur := Word_End + 1;
                     else
                        if Best_End = Pos then
                           --  Single long token: fit characters cleanly
                           while Best_End < Cand
                             and then UI.UI_Text_Width (Text (Pos .. Best_End + 1)) <= Max_W
                           loop
                              Best_End := Best_End + 1;
                           end loop;
                        end if;
                        exit;
                     end if;
                  end;
               end;
            end loop;

            Draw_Highlighted_Line (C, X, Y, Text (Pos .. Best_End), Query, Ink);
            Y := Y + Line_H;
            Pos := Best_End + 1;
         end;
      end loop;
      Y := Y + 8;
   end Draw_Wrapped_Paragraph;

   procedure Draw_Diagram_Block
     (C      : UI.Canvas;
      X      : Natural;
      Y      : in out Natural;
      Max_W  : Natural;
      Max_Y  : Natural;
      Spec   : String;
      Colors : UI.Theme)
   is
      Box_H : constant Natural := 82;
      Pipe  : Natural := 0;
   begin
      if Y + Box_H > Max_Y then return; end if;
      for I in Spec'Range loop
         if Spec (I) = '|' then
            Pipe := I;
            exit;
         end if;
      end loop;

      declare
         Title : constant String := (if Pipe > Spec'First then Spec (Spec'First .. Pipe - 1) else "Pipeline");
         Flow  : constant String := (if Pipe > 0 and then Pipe < Spec'Last then Spec (Pipe + 1 .. Spec'Last) else Spec);
         TW    : constant Natural := UI.Emphasis_Text_Width (Title);
         BW    : constant Natural := Natural'Min (Max_W, 500);
         BX    : constant Natural := X + (if Max_W > BW then (Max_W - BW) / 2 else 0);
         Nodes : array (1 .. 3) of String (1 .. 32) := [others => [others => ' ']];
         NLens : array (1 .. 3) of Natural := [others => 0];
         NCnt  : Natural := 0;
         P     : Natural := Flow'First;
      begin
         --  Split stages on "->"
         while P <= Flow'Last and then NCnt < 3 loop
            while P <= Flow'Last and then Flow (P) = ' ' loop P := P + 1; end loop;
            declare
               Stop : Natural := Flow'Last + 1;
            begin
               for K in P .. Flow'Last - 1 loop
                  if Flow (K) = '-' and then Flow (K + 1) = '>' then
                     Stop := K;
                     exit;
                  end if;
               end loop;
               declare
                  Last_C : Natural := Stop - 1;
               begin
                  while Last_C >= P and then Flow (Last_C) = ' ' loop Last_C := Last_C - 1; end loop;
                  if Last_C >= P then
                     NCnt := NCnt + 1;
                     declare
                        L : constant Natural := Natural'Min (Last_C - P + 1, 32);
                     begin
                        Nodes (NCnt) (1 .. L) := Flow (P .. P + L - 1);
                        NLens (NCnt) := L;
                     end;
                  end if;
               end;
               P := Stop + 2;
            end;
         end loop;

         --  Outer container
         UI.Fill_Rect (C, (BX, Y, BW, Box_H), UI.Color (16#FFF8_FAFC#));
         UI.Stroke_Rect (C, (BX, Y, BW, Box_H), UI.Color (16#FF94_A3B8#), Colors.highlight);
         UI.Draw_Emphasis_Text_Transparent
           (C, BX + (if BW > TW then (BW - TW) / 2 else 8), Y + 10, Title, Colors.text);

         --  Draw connected stage pills + arrows
         if NCnt > 0 then
            declare
               Arrow_W : constant Natural := 28;
               Slot_W  : constant Natural :=
                 (BW - 28 - (NCnt - 1) * Arrow_W) / NCnt;
               SY      : constant Natural := Y + 38;
               SH      : constant Natural := 30;
            begin
               for I in 1 .. NCnt loop
                  declare
                     SX  : constant Natural := BX + 14 + (I - 1) * (Slot_W + Arrow_W);
                     Lbl : constant String := Nodes (I) (1 .. NLens (I));
                     LW  : constant Natural := UI.UI_Text_Width (Lbl);
                  begin
                     UI.Fill_Rect (C, (SX, SY, Slot_W, SH), UI.Color (16#FFFF_FFFF#));
                     UI.Stroke_Rect (C, (SX, SY, Slot_W, SH), UI.Color (16#FF64_748B#), Colors.highlight);
                     UI.Draw_UI_Text_Transparent
                       (C, SX + (if Slot_W > LW then (Slot_W - LW) / 2 else 4), SY + 7, Lbl, Colors.text);
                     if I < NCnt then
                        declare
                           AX : constant Natural := SX + Slot_W + 3;
                           AY : constant Natural := SY + SH / 2;
                        begin
                           UI.Fill_Rect (C, (AX, AY, Arrow_W - 8, 2), UI.Color (16#FF47_5569#));
                           UI.Fill_Rect (C, (AX + Arrow_W - 10, AY - 3, 2, 8), UI.Color (16#FF47_5569#));
                           UI.Fill_Rect (C, (AX + Arrow_W - 8, AY - 2, 2, 6), UI.Color (16#FF47_5569#));
                           UI.Fill_Rect (C, (AX + Arrow_W - 6, AY - 1, 2, 4), UI.Color (16#FF47_5569#));
                        end;
                     end if;
                  end;
               end loop;
            end;
         end if;
      end;
      Y := Y + Box_H + 14;
   end Draw_Diagram_Block;

   procedure Draw_Table_Line
     (C         : UI.Canvas;
      X         : Natural;
      Y         : in out Natural;
      Max_W     : Natural;
      Max_Y     : Natural;
      Spec      : String;
      Is_Header : Boolean;
      Query     : String;
      Colors    : UI.Theme)
   is
      Row_H : constant Natural := 24;
      TW    : constant Natural := Natural'Min (Max_W, 500);
      TX    : constant Natural := X + (if Max_W > TW then (Max_W - TW) / 2 else 0);
      Cols  : array (1 .. 3) of String (1 .. 48) := [others => [others => ' ']];
      CLens : array (1 .. 3) of Natural := [others => 0];
      CCnt  : Natural := 0;
      P     : Natural := Spec'First;
   begin
      if Y + Row_H > Max_Y then return; end if;
      while P <= Spec'Last and then CCnt < 3 loop
         if Spec (P) = '|' then P := P + 1; end if;
         while P <= Spec'Last and then Spec (P) = ' ' loop P := P + 1; end loop;
         exit when P > Spec'Last;
         declare
            Stop : Natural := Spec'Last + 1;
         begin
            for K in P .. Spec'Last loop
               if Spec (K) = '|' then Stop := K; exit; end if;
            end loop;
            declare
               Last_C : Natural := Stop - 1;
            begin
               while Last_C >= P and then Spec (Last_C) = ' ' loop Last_C := Last_C - 1; end loop;
               if Last_C >= P then
                  CCnt := CCnt + 1;
                  declare
                     L : constant Natural := Natural'Min (Last_C - P + 1, 48);
                  begin
                     Cols (CCnt) (1 .. L) := Spec (P .. P + L - 1);
                     CLens (CCnt) := L;
                  end;
               end if;
            end;
            P := Stop + 1;
         end;
      end loop;
      if CCnt = 0 then return; end if;

      UI.Fill_Rect (C, (TX, Y, TW, Row_H),
                    (if Is_Header then UI.Color (16#FFEE_F2F6#) else UI.Color (16#FFFF_FFFF#)));
      UI.Stroke_Rect (C, (TX, Y, TW, Row_H), UI.Color (16#FF94_A3B8#), UI.Color (16#FF94_A3B8#));
      declare
         CW : constant Natural := TW / CCnt;
      begin
         for I in 1 .. CCnt loop
            declare
               CX  : constant Natural := TX + (I - 1) * CW;
               Txt : constant String := Cols (I) (1 .. CLens (I));
            begin
               if I > 1 then
                  UI.Fill_Rect (C, (CX, Y, 1, Row_H), UI.Color (16#FFCB_D5E1#));
               end if;
               if Is_Header then
                  UI.Draw_Emphasis_Text_Transparent (C, CX + 8, Y + 4, Txt, Colors.text);
               else
                  Draw_Highlighted_Line (C, CX + 8, Y + 4, Txt, Query, Colors.text);
               end if;
            end;
         end loop;
      end;
      Y := Y + Row_H - 1;
   end Draw_Table_Line;

   procedure Draw_Paper_Stage
     (C      : UI.Canvas;
      Stage  : UI.Rect;
      M      : DM.Reader_State;
      Colors : UI.Theme)
   is
      Paper_W : Natural;
      Paper_H : Natural;
      Paper_X : Natural;
      Paper_Y : Natural;
      Query   : constant String := DM.Search_Str (M);
   begin
      --  Recessed cool-slate desk mat
      UI.Fill_Rect (C, Stage, UI.Color (16#FFC9_D2DC#));
      UI.Stroke_Rect (C, Stage, Colors.edge, Colors.highlight);

      if M.Doc = null or else M.Doc.Page_Count = 0 then
         UI.Draw_UI_Text_Transparent (C, Stage.x + 24, Stage.y + 24, "No document loaded.", Colors.muted);
         return;
      end if;

      declare
         Avail_W : constant Natural := (if Stage.w > 40 then Stage.w - 40 else Stage.w);
         Avail_H : constant Natural := (if Stage.h > 28 then Stage.h - 28 else Stage.h);
         Base_W  : constant Natural := Natural'Min (Avail_W, 640);
      begin
         Paper_W := (case M.Zoom is
                        when DM.Zoom_Fit_Width => Natural'Min (Avail_W, 660),
                        when DM.Zoom_Fit_Page  => Natural'Min (Avail_W, 560),
                        when DM.Zoom_100       => Base_W,
                        when DM.Zoom_125       => Natural'Min (Avail_W, (Base_W * 112) / 100),
                        when DM.Zoom_150       => Avail_W);
         Paper_H := Natural'Min (Avail_H, (Paper_W * 115) / 100);
         if Paper_H < Avail_H and then Paper_H < 520 then
            Paper_H := Natural'Min (Avail_H, 540);
         end if;
         Paper_X := Stage.x + (if Stage.w > Paper_W then (Stage.w - Paper_W) / 2 else 0);
         Paper_Y := Stage.y + (if Stage.h > Paper_H then (Stage.h - Paper_H) / 2 else 8);
      end;

      --  Soft 3D drop shadow behind paper sheet
      UI.Fill_Rect (C, (Paper_X + 5, Paper_Y + 6, Paper_W, Paper_H), UI.Color (16#FFB0_BCC8#));
      UI.Fill_Rect (C, (Paper_X + 3, Paper_Y + 3, Paper_W, Paper_H), UI.Color (16#FFA2_B0BE#));
      --  Crisp white paper sheet
      UI.Fill_Rect (C, (Paper_X, Paper_Y, Paper_W, Paper_H), UI.Color (16#FFFF_FFFF#));
      UI.Stroke_Rect (C, (Paper_X, Paper_Y, Paper_W, Paper_H), UI.Color (16#FF94_A3B8#), UI.Color (16#FFE2_E8F0#));

      --  Render current page display list inside clipped paper bounds
      declare
         P     : CD.Page_Data renames M.Doc.Pages (M.Current_Page);
         Pad_X : constant Natural := 48;
         Cur_X : constant Natural := Paper_X + Pad_X;
         Max_W : constant Natural := (if Paper_W > 2 * Pad_X then Paper_W - 2 * Pad_X else Paper_W - 16);
         Cur_Y : Natural := Paper_Y + 26;
         Max_Y : constant Natural := Paper_Y + Paper_H - 36;
         Clip  : constant UI.Canvas :=
           UI.With_Clip (C, (Paper_X + 4, Paper_Y + 4, Paper_W - 8, Paper_H - 8));
         Prev_Was_Table : Boolean := False;
      begin
         for I in 1 .. P.Elem_Count loop
            exit when Cur_Y >= Max_Y;
            declare
               E   : CD.Page_Element renames P.Elems (I);
               Txt : constant String := CD.Elem_Text (E);
            begin
               if Prev_Was_Table and then E.Kind not in CD.Elem_Table_Header | CD.Elem_Table_Row then
                  Cur_Y := Cur_Y + 12;
                  Prev_Was_Table := False;
               end if;
               case E.Kind is
                  when CD.Elem_Running_Header =>
                     declare
                        TW : constant Natural := UI.UI_Text_Width (Txt);
                     begin
                        UI.Draw_UI_Text_Transparent
                          (Clip, Paper_X + (if Paper_W > TW then (Paper_W - TW) / 2 else 12),
                           Cur_Y, Txt, Colors.muted);
                        Cur_Y := Cur_Y + 28;
                     end;
                  when CD.Elem_Heading =>
                     UI.Draw_Styled_Text_Transparent
                       (Clip, Cur_X, Cur_Y, Txt, UI.Color (16#FF0F_172A#),
                        UI.Emphasis_Face, UI.Heading_Size);
                     Cur_Y := Cur_Y + UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size) + 10;
                  when CD.Elem_Subheading =>
                     UI.Draw_Emphasis_Text_Transparent (Clip, Cur_X, Cur_Y, Txt, UI.Color (16#FF1D_4E5C#));
                     Cur_Y := Cur_Y + 24;
                  when CD.Elem_Paragraph =>
                     Draw_Wrapped_Paragraph (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, Query, UI.Color (16#FF1E_293B#));
                  when CD.Elem_Code =>
                     UI.Fill_Rect (Clip, (Cur_X, Cur_Y, Max_W, 26), UI.Color (16#FFF1_F5F9#));
                     UI.Stroke_Rect (Clip, (Cur_X, Cur_Y, Max_W, 26), UI.Color (16#FFCB_D5E1#), Colors.highlight);
                     UI.Draw_Code_Text_Transparent (Clip, Cur_X + 10, Cur_Y + 5, Txt, UI.Color (16#FF0F_172A#));
                     Cur_Y := Cur_Y + 34;
                  when CD.Elem_Diagram_Box =>
                     Draw_Diagram_Block (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, Colors);
                  when CD.Elem_Table_Header =>
                     Draw_Table_Line (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, True, Query, Colors);
                     Prev_Was_Table := True;
                  when CD.Elem_Table_Row =>
                     Draw_Table_Line (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, False, Query, Colors);
                     Prev_Was_Table := True;
                  when CD.Elem_Box | CD.Elem_Line =>
                     null;
               end case;
            end;
         end loop;

         --  Centered page number footer
         declare
            Foot : constant String := "- " & Trim_Nat (M.Current_Page) & " -";
            FW   : constant Natural := UI.UI_Text_Width (Foot);
         begin
            UI.Draw_UI_Text_Transparent
              (Clip, Paper_X + (Paper_W - FW) / 2, Paper_Y + Paper_H - 26, Foot, Colors.muted);
         end;
      end;
   end Draw_Paper_Stage;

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
      Menu_Def : constant Menus.Model := Build_Menu_Model (V);

      Top_Box  : Stacks.Box;
      Body_Box : Stacks.Box;
      Zoom_R   : UI.Rect := (0, 0, 0, 0);
      Zoom_Def : constant Combo.Model := Zoom_Model;
      Left_Pane, Right_Pane : UI.Rect;
      Btn_R    : UI.Widget_Result;
      Total_P  : constant Natural := (if V.Model.Doc /= null then V.Model.Doc.Page_Count else 1);
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      -------------------------------------------------------------------------
      --  1. Top Machined 3D Toolbar
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Box);
      declare
         Bar_R : constant UI.Rect := Stacks.To_Rect (Top_Box);
         Inner : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => 6);
         Slot  : Stacks.Box;
         W_Opn : constant Natural := Widgets.Button_Width ("Open", Chord_Ctrl_O);
         W_Out : constant Natural := Widgets.Button_Width ("Outline");
         Pg_S  : constant String :=
           (if V.Model.Doc = null then "Page 0 / 0"
            else "Page " & Trim_Nat (V.Model.Current_Page) & " / " & Trim_Nat (Total_P));
         W_Pg  : constant Natural := UI.UI_Text_Width (Pg_S) + 12;
         W_Bkm : constant Natural := Widgets.Button_Width
           ((if DM.Is_Page_Bookmarked (V.Model, V.Model.Current_Page) then "Saved" else "Bookmark"), Chord_B);
         Bdg_S : constant String :=
           (if V.Model.Doc /= null then CD.Format_Name (V.Model.Doc.Format) & " Document"
            else "No Document");
         W_Bdg : constant Natural := Widgets.Badge_Width (Bdg_S);
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Opn), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_OPEN, Stacks.To_Rect (Slot), Damage, Colors,
                         "Open", Btn_R, hint => Chord_Ctrl_O);
         if Btn_R.activated then
            Action := Action_Open_File;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Out), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_OUTLINE, Stacks.To_Rect (Slot), Damage, Colors,
                         "Outline", Btn_R);
         if Btn_R.activated then
            V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
         end if;

         --  Page Stepper: <  Page X / N  >
         Stacks.Take_Left (Row_H, 28, Slot);
         declare
            PR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_PREV, PR, Damage, Colors, "", Btn_R);
            CuBit.UI.Icons.Draw
              (C, PR.x + (if PR.w > 16 then (PR.w - 16) / 2 else 0),
               PR.y + (if PR.h > 16 then (PR.h - 16) / 2 else 0), CuBit.UI.Icons.Go_Back);
         end;
         if Btn_R.activated then
            DM.Prev_Page (V.Model);
            Action := Action_Reading_Changed;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Pg), Slot);
         declare
            PR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            UI.Draw_UI_Text_Transparent (C, PR.x + 6, PR.y + 6, Pg_S, Colors.text);
         end;

         Stacks.Take_Left (Row_H, 28, Slot);
         declare
            NR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_NEXT, NR, Damage, Colors, "", Btn_R);
            CuBit.UI.Icons.Draw
              (C, NR.x + (if NR.w > 16 then (NR.w - 16) / 2 else 0),
               NR.y + (if NR.h > 16 then (NR.h - 16) / 2 else 0), CuBit.UI.Icons.Go_Forward);
         end;
         if Btn_R.activated then
            DM.Next_Page (V.Model);
            Action := Action_Reading_Changed;
         end if;

         --  Zoom Stepper: - [Fit Width v] +
         Stacks.Take_Left (Row_H, 28, Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ZOUT, Stacks.To_Rect (Slot), Damage, Colors, "-", Btn_R);
         if Btn_R.activated then
            DM.Step_Zoom (V.Model, -1);
            Action := Action_Reading_Changed;
         end if;

         Stacks.Take_Left (Row_H, 102, Slot);
         Zoom_R := Stacks.To_Rect (Slot);

         Stacks.Take_Left (Row_H, 28, Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ZIN, Stacks.To_Rect (Slot), Damage, Colors, "+", Btn_R);
         if Btn_R.activated then
            DM.Step_Zoom (V.Model, 1);
            Action := Action_Reading_Changed;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Bkm), Slot);
         Widgets.Button
           (C, UI_St, Map, ID_BTN_BKM, Stacks.To_Rect (Slot), Damage, Colors,
            (if DM.Is_Page_Bookmarked (V.Model, V.Model.Current_Page) then "Saved" else "Bookmark"),
            Btn_R, hint => Chord_B);
         if Btn_R.activated then
            DM.Toggle_Bookmark (V.Model);
            Action := Action_Reading_Changed;
         end if;

         --  Right side: Search field + optional match badge + format badge (when wide enough)
         Stacks.Take_Right (Row_H, 152, Slot);
         declare
            SR   : constant UI.Rect := Stacks.To_Rect (Slot);
            Txt  : constant String := LE.Content (V.Search_Edit);
            Disp : constant String :=
              (if Txt'Length > 0 or else V.Search_Focus then Txt
               elsif V.Model.Search_Len > 0 then DM.Search_Str (V.Model)
               else "Search document...");
         begin
            if V.Search_Focus then
               UI_St.keyboardItem := UI.State.Widget_ID (ID_SEARCH_EDIT);
               UI_St.textCursor := LE.Cursor (V.Search_Edit) - 1;
               UI_St.textSelectionStart := LE.Selection_First (V.Search_Edit) - 1;
               UI_St.textSelectionEnd := LE.Selection_Last (V.Search_Edit) - 1;
            elsif UI_St.keyboardItem = UI.State.Widget_ID (ID_SEARCH_EDIT) then
               UI_St.keyboardItem := UI.State.NO_ITEM;
            end if;
            Widgets.Text_Field (C, UI_St, Map, ID_SEARCH_EDIT, SR, Damage, Colors, Disp, Btn_R);
            if Btn_R.activated then
               V.Search_Focus := True;
            end if;
            --  Subtle match count pill inside right edge of search box
            if V.Model.Search_Len > 0 then
               declare
                  MS : constant String :=
                    Trim_Nat (V.Model.Current_Hit) & "/" & Trim_Nat (V.Model.Hit_Count);
                  MW : constant Natural := UI.UI_Text_Width (MS) + 10;
               begin
                  UI.Fill_Rect (C, (SR.x + SR.w - MW - 4, SR.y + 4, MW, 20), UI.Color (16#FFFE_F08A#));
                  UI.Draw_UI_Text_Transparent (C, SR.x + SR.w - MW + 1, SR.y + 6, MS, Colors.text);
               end;
            end if;
         end;

         if Natural (Stacks.Remaining_H (Row_H).W) >= W_Bdg + 8 then
            Stacks.Take_Right (Row_H, Stacks.Layout_Coord (W_Bdg), Slot);
            declare
               BR : constant UI.Rect := Stacks.To_Rect (Slot);
            begin
               Widgets.Badge
                 (C, (BR.x, BR.y + 3, BR.w, 22), Colors, Bdg_S,
                  (if V.Model.Doc = null then Widgets.Badge_Neutral else Widgets.Badge_Good));
            end;
         end if;
      end;

      -------------------------------------------------------------------------
      --  2. Main Split Workspace (26% Left Sidebar | 74% Document Paper Stage)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Main_R : constant UI.Rect :=
           (Body_R.x + Pad, Body_R.y + 8,
            (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
            (if Body_R.h > 14 then Body_R.h - 14 else 0));
      begin
         if V.Model.Sidebar_Open then
            if not V.Split_Sized and then Main_R.w > 420 then
               V.Split_Pos := (Main_R.w * 29) / 100;
               V.Split_Sized := True;
            end if;
            Widgets.Split_Pane
              (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Damage, Colors,
               vertical => True, position => V.Split_Pos,
               first => Left_Pane, second => Right_Pane, minFirst => 200, minSecond => 420);

            --  Left Sidebar: Segmented Control + Active Panel + Document Info Card
            declare
               LV       : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Left_Pane), Gap => 8);
               Seg_B    : Stacks.Box;
               Mid_B    : Stacks.Box;
               Info_B   : Stacks.Box;
               Side_Idx : Natural := DM.Sidebar_Mode'Pos (V.Model.Sidebar_Tab);
               Side_Chg : Boolean := False;
               Info_In  : UI.Rect;
            begin
               Stacks.Take_Top (LV, 28, Seg_B);
               Widgets.Segmented_Control
                 (C, UI_St, Map, ID_SIDE_SEG, Stacks.To_Rect (Seg_B), Damage, Colors,
                  Side_Labels, Side_Idx, Side_Chg);
               if Side_Chg or else Side_Idx /= DM.Sidebar_Mode'Pos (V.Model.Sidebar_Tab) then
                  V.Model.Sidebar_Tab := DM.Sidebar_Mode'Val (Side_Idx);
               end if;

               declare
                  Rem_H : constant Natural := Natural (Stacks.Remaining_V (LV).H);
                  Inf_H : constant Natural := 112;
                  Mid_H : constant Natural := (if Rem_H > Inf_H + 60 then Rem_H - Inf_H - 8 else 100);
               begin
                  Stacks.Take_Top (LV, Stacks.Layout_Coord (Mid_H), Mid_B);
                  declare
                     MR : constant UI.Rect := Stacks.To_Rect (Mid_B);
                  begin
                     UI.Fill_Rect (C, MR, Colors.field);
                     UI.Stroke_Rect (C, MR, Colors.edge, Colors.highlight);
                     if V.Model.Sidebar_Tab = DM.Side_Outline then
                        Outline_Rows.Refresh (V.Outline_Tree, V.Model);
                        if V.Model.Doc /= null and then V.Model.Selected_Outl <= V.Model.Doc.Outline_Count then
                           V.Outline_Tree.Selected := TT.Item_Index (V.Model.Selected_Outl);
                        end if;
                        V.Outline_Area := (MR.x + 1, MR.y + 1, UI.Sub_Clamp (MR.w, 2), UI.Sub_Clamp (MR.h, 2));
                        Ctrls.Add_Surface (Map, ID_OUTL_SURF, V.Outline_Area);
                        Outline_Rows.Draw
                          (C, V.Outline_Area, V.Model, V.Outline_Tree, "Section|Pg",
                           Focused => not V.Search_Focus, Colors => Alloy_Tree_Palette (Colors));
                     elsif V.Model.Sidebar_Tab = DM.Side_Bookmarks then
                        V.Bookmark_Area := (MR.x + 1, MR.y + 1, UI.Sub_Clamp (MR.w, 2), UI.Sub_Clamp (MR.h, 2));
                        Ctrls.Add_Surface (Map, ID_BKM_SURF, V.Bookmark_Area);
                        if V.Model.Bookmark_Count = 0 then
                           UI.Draw_UI_Text_Transparent (C, MR.x + 12, MR.y + 14, "No bookmarks yet (press B)", Colors.muted);
                        else
                           for I in 1 .. V.Model.Bookmark_Count loop
                              declare
                                 BY  : constant Natural := MR.y + 6 + (I - 1) * 26;
                                 B   : DM.Bookmark_Entry renames V.Model.Bookmarks (I);
                                 Sel : constant Boolean := (B.Page_Num = V.Model.Current_Page);
                              begin
                                 exit when BY + 24 > MR.y + MR.h;
                                 if Sel then
                                    UI.Fill_Rect (C, (MR.x + 2, BY, UI.Sub_Clamp (MR.w, 4), 24), UI.Color (16#FFC8_E3ED#));
                                 end if;
                                 UI.Draw_UI_Text_Transparent
                                   (C, MR.x + 10, BY + 4,
                                    UI.Fit_UI_Text (DM.Bookmark_Label (B), (if MR.w > 20 then MR.w - 20 else 80)),
                                    Colors.text);
                              end;
                           end loop;
                        end if;
                     else
                        --  Detailed Info tab
                        if V.Model.Doc /= null then
                           declare
                              Y : constant Natural := MR.y + 10;
                           begin
                              Widgets.Key_Value (C, (MR.x + 8, Y, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                                 "Title:", CD.Doc_Title (V.Model.Doc.all));
                              Widgets.Key_Value (C, (MR.x + 8, Y + 24, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                                 "Author:", CD.Doc_Author (V.Model.Doc.all));
                              Widgets.Key_Value (C, (MR.x + 8, Y + 48, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                                 "Access:", "Read-Only");
                              Widgets.Key_Value (C, (MR.x + 8, Y + 72, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                                 "Pages:", Trim_Nat (Total_P));
                              Widgets.Key_Value (C, (MR.x + 8, Y + 96, UI.Sub_Clamp (MR.w, 16), 22), Colors,
                                                 "Bookmarks:", Trim_Nat (V.Model.Bookmark_Count));
                           end;
                        end if;
                     end if;
                  end;

                  --  Compact bottom Document Info Group_Box
                  Info_B := Stacks.Remaining_V (LV);
                  Widgets.Group_Box (C, Stacks.To_Rect (Info_B), Colors, "Document Info", Info_In, padding => 8);
                  if V.Model.Doc /= null then
                     Widgets.Key_Value
                       (C, (Info_In.x, Info_In.y, Info_In.w, 20), Colors,
                        "Format:", CD.Format_Name (V.Model.Doc.Format));
                     Widgets.Key_Value
                       (C, (Info_In.x, Info_In.y + 22, Info_In.w, 20), Colors,
                        "Size:", DM.Format_Size (V.Model.Doc.Source_Bytes) & " (" & Trim_Nat (Total_P) & " pages)");
                     Widgets.Key_Value
                       (C, (Info_In.x, Info_In.y + 44, Info_In.w, 20), Colors,
                        "Signature:", (if V.Model.Doc.Has_Signature then "Signed" else "Unsigned"));
                  end if;
               end;
            end;

            --  Right: Shadowed Paper Page Stage
            Draw_Paper_Stage (C, Right_Pane, V.Model, Colors);
         else
            Draw_Paper_Stage (C, Main_R, V.Model, Colors);
         end if;
      end;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines with com.cubit-os.docs.reading)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Left, "prev");
         SL.Add_Hint (Line, Chord_Right, "next");
         SL.Add_Hint (Line, Chord_Slash, "find");
         SL.Add_Hint (Line, Chord_B, "bookmark");
         SL.Draw (C, Status_R, Colors, DM.Status_Str (V.Model), Line,
                  "Page " & Trim_Nat (V.Model.Current_Page) & " of " & Trim_Nat (Total_P));
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer Zoom Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      Combo.Sync_Selection (V.Zoom_Combo, Zoom_Def, DM.Zoom_Mode'Pos (V.Model.Zoom) + 1);
      Combo.Draw (C, Map, V.Zoom_Combo, Zoom_Def, ID_ZOOM_COMBO, Zoom_R, Colors,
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
      Zoom_Def : constant Combo.Model := Zoom_Model;
      Chg      : Boolean := False;
      Hnd      : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_OPEN     => Action := Action_Open_File;
                  when CMD_CLOSE    => Action := Action_Close;
                  when CMD_SIDEBAR  => V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                  when CMD_BOOKMARK => DM.Toggle_Bookmark (V.Model); Action := Action_Reading_Changed;
                  when CMD_ZIN      => DM.Step_Zoom (V.Model, 1); Action := Action_Reading_Changed;
                  when CMD_ZOUT     => DM.Step_Zoom (V.Model, -1); Action := Action_Reading_Changed;
                  when CMD_PREV     => DM.Prev_Page (V.Model); Action := Action_Reading_Changed;
                  when CMD_NEXT     => DM.Next_Page (V.Model); Action := Action_Reading_Changed;
                  when CMD_FIND     => V.Search_Focus := True;
                  when others       => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Zoom_Combo) or else Combo.Is_Combo_Control (ID_ZOOM_COMBO, Target) then
         Combo.Handle_Pointer (V.Zoom_Combo, Zoom_Def, Map, ID_ZOOM_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Zoom_Combo);
            begin
               if Sel in 1 .. 5 then
                  DM.Set_Zoom (V.Model, DM.Zoom_Mode'Val (Sel - 1));
                  Action := Action_Reading_Changed;
               end if;
            end;
         end if;
         Handled := Hnd;
         return;
      end if;

      if PAction = Ctrls.Pointer_Press then
         if Target = ID_SEARCH_EDIT then
            V.Search_Focus := True;
            Handled := True;
            return;
         else
            V.Search_Focus := False;
         end if;

         if V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Outline
           and then UI.Point_In_Rect (X, Y, V.Outline_Area)
           and then V.Model.Doc /= null and then V.Model.Doc.Outline_Count > 0
         then
            declare
               W    : TT.Wish := TT.No_Wish;
               Item : TT.Item_Index := 1;
            begin
               Outline_Rows.Click (V.Outline_Tree, V.Model, V.Outline_Area, X, Y, W, Item);
               if W = TT.Toggle then
                  V.Model.Doc.Outline (Item).Expanded := not V.Model.Doc.Outline (Item).Expanded;
                  Outline_Rows.Refresh (V.Outline_Tree, V.Model);
                  Handled := True;
               elsif W = TT.Moved then
                  V.Model.Selected_Outl := Positive (Item);
                  DM.Goto_Page (V.Model, V.Model.Doc.Outline (Item).Target_Page);
                  Action := Action_Reading_Changed;
                  Handled := True;
               end if;
            end;
         elsif V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Bookmarks
           and then UI.Point_In_Rect (X, Y, V.Bookmark_Area)
           and then Y >= V.Bookmark_Area.y + 6
         then
            declare
               Idx : constant Natural := ((Y - V.Bookmark_Area.y - 6) / 26) + 1;
            begin
               if Idx in 1 .. V.Model.Bookmark_Count then
                  DM.Goto_Page (V.Model, V.Model.Bookmarks (Idx).Page_Num);
                  Action := Action_Reading_Changed;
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
            when Keys.O =>
               Action := Action_Open_File;
               Handled := True;
               return;
            when Keys.F =>
               V.Search_Focus := True;
               Handled := True;
               return;
            when Keys.Q =>
               Action := Action_Close;
               Handled := True;
               return;
            when others => null;
         end case;
      end if;

      if not V.Search_Focus then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_OPEN     => Action := Action_Open_File;
                  when CMD_CLOSE    => Action := Action_Close;
                  when CMD_SIDEBAR  => V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                  when CMD_BOOKMARK => DM.Toggle_Bookmark (V.Model); Action := Action_Reading_Changed;
                  when CMD_ZIN      => DM.Step_Zoom (V.Model, 1); Action := Action_Reading_Changed;
                  when CMD_ZOUT     => DM.Step_Zoom (V.Model, -1); Action := Action_Reading_Changed;
                  when CMD_PREV     => DM.Prev_Page (V.Model); Action := Action_Reading_Changed;
                  when CMD_NEXT     => DM.Next_Page (V.Model); Action := Action_Reading_Changed;
                  when CMD_FIND     => V.Search_Focus := True;
                  when others       => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if V.Search_Focus then
         if K = Keys.Escape then
            declare
               Acc : Boolean := False;
            begin
               V.Search_Focus := False;
               LE.Initialize (V.Search_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            DM.Set_Search (V.Model, "");
            Action := Action_Reading_Changed;
            Handled := True;
            return;
         elsif K = Keys.Enter then
            DM.Next_Hit (V.Model);
            Action := Action_Reading_Changed;
            Handled := True;
            return;
         elsif K = Keys.Backspace then
            declare
               Mod_E : Boolean := False;
            begin
               LE.Backspace (V.Search_Edit, Mod_E);
               if Mod_E then
                  DM.Set_Search (V.Model, LE.Content (V.Search_Edit));
                  Action := Action_Reading_Changed;
               end if;
            end;
            Handled := True;
            return;
         else
            Handled := True;
            return;
         end if;
      end if;

      case K is
         when Keys.Left | Keys.Page_Up =>
            DM.Prev_Page (V.Model); Action := Action_Reading_Changed; Handled := True;
         when Keys.Right | Keys.Page_Down | Keys.Space =>
            DM.Next_Page (V.Model); Action := Action_Reading_Changed; Handled := True;
         when Keys.Equals =>
            DM.Step_Zoom (V.Model, 1); Action := Action_Reading_Changed; Handled := True;
         when Keys.Minus =>
            DM.Step_Zoom (V.Model, -1); Action := Action_Reading_Changed; Handled := True;
         when Keys.Slash =>
            V.Search_Focus := True; Handled := True;
         when Keys.B =>
            DM.Toggle_Bookmark (V.Model); Action := Action_Reading_Changed; Handled := True;
         when Keys.N =>
            DM.Next_Hit (V.Model); Action := Action_Reading_Changed; Handled := True;
         when others =>
            null;
      end case;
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
      if V.Search_Focus and then Text'Length > 0 then
         LE.Insert (V.Search_Edit, Text, Mod_E);
         if Mod_E then
            DM.Set_Search (V.Model, LE.Content (V.Search_Edit));
            Action := Action_Reading_Changed;
         end if;
         Handled := True;
      end if;
   end Handle_Text;
end Docs_View;
