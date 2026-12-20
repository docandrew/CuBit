------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  3-Tab CuBit.UI Alloy View implementation for storage.app (APP-010.12).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Icons;
with CuBit.UI.Instrument;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Tree_Tables.Rows;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Storehouse.Profiles;
with System_Snapshots;
with System_Snapshots.Diff;

package body Storage_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package Menus   renames CuBit.UI.Menus;
   package LE      renames Pkg_Filter_Edits;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package Tables  renames CuBit.UI.Tables;
   package SL      renames CuBit.UI.Status_Lines;
   package TT      renames CuBit.UI.Tree_Tables;
   package Inst    renames CuBit.UI.Instrument;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package SM      renames Storage_Model;
   package SS      renames System_Snapshots;
   package SSD     renames System_Snapshots.Diff;
   package SP      renames Storehouse.Profiles;

   use type Keys.Key;
   use type Interfaces.Unsigned_64;
   use type SM.Active_Tab, SM.Dir_Category, SM.Pkg_GC_State, SM.Detail_Mode;
   use type TT.Wish, Ctrls.Pointer_Action, UI.State.Widget_ID;

   --  Control IDs (Combo_Boxes reserves 200..266)
   ID_BTN_SCAN      : constant Ctrls.Control_ID := 10;
   ID_BTN_RECORD    : constant Ctrls.Control_ID := 11;
   ID_BTN_GC_TOP    : constant Ctrls.Control_ID := 12;
   ID_TABS_MAIN     : constant Ctrls.Control_ID := 15; -- 15..18

   ID_SPLIT_DISK    : constant Ctrls.Control_ID := 20;
   ID_DIR_SURF      : constant Ctrls.Control_ID := 21;
   ID_BTN_Q_GC      : constant Ctrls.Control_ID := 22;
   ID_BTN_Q_DIFF    : constant Ctrls.Control_ID := 23;
   ID_BTN_Q_EXPORT  : constant Ctrls.Control_ID := 24;

   ID_SPLIT_SNAP    : constant Ctrls.Control_ID := 30;
   ID_SNAP_COLS     : constant Ctrls.Control_ID := 100; -- 100..115
   ID_SNAP_SURF     : constant Ctrls.Control_ID := 38;
   ID_BTN_S_REC     : constant Ctrls.Control_ID := 40;
   ID_BTN_S_TRY     : constant Ctrls.Control_ID := 41;
   ID_BTN_S_SWITCH  : constant Ctrls.Control_ID := 42;
   ID_BTN_S_STAR    : constant Ctrls.Control_ID := 43;
   ID_BTN_S_DIFF    : constant Ctrls.Control_ID := 44;
   ID_BTN_S_CCL     : constant Ctrls.Control_ID := 45;
   ID_BTN_TRY_KEEP  : constant Ctrls.Control_ID := 46;
   ID_BTN_TRY_REV   : constant Ctrls.Control_ID := 47;

   ID_PROF_SEG      : constant Ctrls.Control_ID := 50; -- 50..53
   ID_PKG_FILTER    : constant Ctrls.Control_ID := 55;
   ID_BTN_VERIFY    : constant Ctrls.Control_ID := 56;
   ID_BTN_PKG_GC    : constant Ctrls.Control_ID := 57;
   ID_SPLIT_STORE   : constant Ctrls.Control_ID := 60;
   ID_PKG_COLS      : constant Ctrls.Control_ID := 120; -- 120..135
   ID_PKG_SURF      : constant Ctrls.Control_ID := 68;
   ID_MENU_BASE     : constant Menus.ID_Base    := 500;

   MENU_HEIGHT      : constant Positive := 24;
   CMD_SCAN         : constant Natural := 1;
   CMD_SNAP         : constant Natural := 2;
   CMD_GC           : constant Natural := 3;
   CMD_CLOSE        : constant Natural := 4;
   CMD_TAB_DISK     : constant Natural := 10;
   CMD_TAB_SNAPS    : constant Natural := 11;
   CMD_TAB_STORE    : constant Natural := 12;

   M_FILE_TXT       : aliased constant String := "Storage";
   M_VIEW_TXT       : aliased constant String := "View";
   MI_SCAN_TXT      : aliased constant String := "Scan Disk";
   MI_SNAP_TXT      : aliased constant String := "Record Snapshot";
   MI_GC_TXT        : aliased constant String := "Clean Unused Space";
   MI_CLOSE_TXT     : aliased constant String := "Close";
   MI_DISK_TXT      : aliased constant String := "Disk Usage";
   MI_SNAPS_TXT     : aliased constant String := "System Snapshots";
   MI_STORE_TXT     : aliased constant String := "Packages & Storehouse";
   CHORD_CLOSE      : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'S');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 7;
      Mdl.Items (1) := (Parent => 1, Caption => MI_SCAN_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.R), Mnemonic => 'S', Command => CMD_SCAN, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_SNAP_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.S), Mnemonic => 'R', Command => CMD_SNAP, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_GC_TXT'Access, Hint => Keys."+" (Keys.G), Mnemonic => 'C', Command => CMD_GC, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_DISK_TXT'Access, Hint => Keys."+" (Keys.Digit_1), Mnemonic => 'D', Command => CMD_TAB_DISK, Checked => V.Model.Tab = SM.Tab_Disk_Usage, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_SNAPS_TXT'Access, Hint => Keys."+" (Keys.Digit_2), Mnemonic => 'S', Command => CMD_TAB_SNAPS, Checked => V.Model.Tab = SM.Tab_Snapshots, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_STORE_TXT'Access, Hint => Keys."+" (Keys.Digit_3), Mnemonic => 'P', Command => CMD_TAB_STORE, Checked => V.Model.Tab = SM.Tab_Storehouse, others => <>);
      return Mdl;
   end Build_Menu_Model;
   ID_BTN_PIN_TOG   : constant Ctrls.Control_ID := 70;
   ID_BTN_GC_SIDE   : constant Ctrls.Control_ID := 71;

   ID_VOL_COMBO     : constant Combo.ID_Base    := 200; -- 200..266

   --  Static captions
   Vol_1 : aliased constant String := "NVMe0 - @system & @home (256 GB)";
   Vol_2 : aliased constant String := "NVMe1 - Media Scratch (1.0 TB)";

   Tab_1 : aliased constant String := "Disk Usage";
   Tab_2 : aliased constant String := "System Snapshots";
   Tab_3 : aliased constant String := "Storehouse & Packages";
   Tab_Titles : constant Widgets.Tab_Title_List := [Tab_1'Access, Tab_2'Access, Tab_3'Access];

   Prof_0 : aliased constant String := "All";
   Prof_1 : aliased constant String := "system";
   Prof_2 : aliased constant String := "desktop";
   Prof_3 : aliased constant String := "user-apps";
   Prof_Labels : constant Widgets.Tab_Title_List :=
     [Prof_0'Access, Prof_1'Access, Prof_2'Access, Prof_3'Access];

   Chord_Ctrl_R : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.R);
   Chord_Ctrl_S : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.S);
   Chord_1 : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Digit_1);
   Chord_2 : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Digit_2);
   Chord_3 : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Digit_3);
   Chord_G : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.G);

   function Vol_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 2;
      Def.Choices (1) := (Caption => Vol_1'Access, Enabled => True);
      Def.Choices (2) := (Caption => Vol_2'Access, Enabled => True);
      return Def;
   end Vol_Model;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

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
      P.Changed        := 16#D97706#; -- Warm amber left bar on GC-reclaimable row
      P.Changed_Fill   := 16#FEF3C7#; -- Soft amber highlight on GC-able size cell
      P.Danger         := 16#B45309#;
      P.Good           := 16#15803D#;
      P.Type_Name      := 16#1D6F7D#;
      P.Kind_Enum      := To_RGB24 (Colors.accent);
      P.Edge           := To_RGB24 (Colors.accent);
      return P;
   end Alloy_Tree_Palette;

   ----------------------------------------------------------------------------
   --  Tab 1: CuBit.UI.Tree_Tables.Rows over Storage_Model Directory Breakdown
   ----------------------------------------------------------------------------
   function D_Total (M : SM.Storage_State) return TT.Item_Count is (TT.Item_Count (M.Dir_Total));
   function D_Depth (M : SM.Storage_State; I : TT.Item_Index) return Natural is
     (if I <= M.Dir_Total then M.Dirs (I).Depth else 0);
   function D_Expable (M : SM.Storage_State; I : TT.Item_Index) return Boolean is
     (I <= M.Dir_Total and then M.Dirs (I).Expandable);
   function D_Exped (M : SM.Storage_State; I : TT.Item_Index) return Boolean is
     (I <= M.Dir_Total and then M.Dirs (I).Expanded);
   function D_Pager (M : SM.Storage_State; I : TT.Item_Index) return Boolean is
      pragma Unreferenced (M, I);
   begin
      return False;
   end D_Pager;

   function D_Cell (M : SM.Storage_State; I : TT.Item_Index; Col : TT.Column_Index) return String is
   begin
      if I > M.Dir_Total then return ""; end if;
      declare
         D : SM.Dir_Node renames M.Dirs (I);
         Used : constant Natural := Natural'Max (1, SM.Total_Used_MB (M));
      begin
         case Col is
            when 1 => return SM.Dir_Label (D);
            when 2 => return SM.Format_MB_GB (D.Size_MB);
            when 3 => return SM.Format_Share_Pct (D.Size_MB, Used);
            when 4 => return SM.Format_Count (D.Items);
         end case;
      end;
   end D_Cell;

   function D_Note (M : SM.Storage_State; I : TT.Item_Index; Col : TT.Column_Index) return String is
      pragma Unreferenced (M, I, Col);
   begin
      return "";
   end D_Note;

   function D_Tone (M : SM.Storage_State; I : TT.Item_Index; Col : TT.Column_Index) return TT.Tone is
   begin
      if I > M.Dir_Total then return TT.Normal; end if;
      if M.Dirs (I).Category = SM.Cat_Reclaimable and then M.Dirs (I).Size_MB > 0 then
         return TT.Danger;
      elsif Col = 1 then
         return TT.Normal;
      else
         return TT.Muted_Tone;
      end if;
   end D_Tone;

   function D_Square (M : SM.Storage_State; I : TT.Item_Index; Has_Square : out Boolean) return UI.Color is
   begin
      Has_Square := True;
      if I > M.Dir_Total then
         Has_Square := False;
         return 0;
      end if;
      return (case M.Dirs (I).Category is
                 when SM.Cat_Storehouse  => 16#1D6F7D#,
                 when SM.Cat_Snapshots   => 16#D97706#,
                 when SM.Cat_User_Zone   => 16#2B6CB0#,
                 when SM.Cat_Apps_Cache  => 16#7C3AED#,
                 when SM.Cat_Reclaimable => 16#EA580C#);
   end D_Square;

   function D_Marked (M : SM.Storage_State; I : TT.Item_Index) return Boolean is
     (I <= M.Dir_Total and then M.Dirs (I).Category = SM.Cat_Reclaimable and then M.Dirs (I).Size_MB > 0);

   package Dir_Tree_Rows is new TT.Rows
     (Model      => SM.Storage_State,
      Item_Total => D_Total,
      Depth      => D_Depth,
      Expandable => D_Expable,
      Expanded   => D_Exped,
      Is_Pager   => D_Pager,
      Cell       => D_Cell,
      Cell_Note  => D_Note,
      Cell_Tone  => D_Tone,
      Square     => D_Square,
      Marked     => D_Marked);

   procedure Initialize (V : in out View_State) is
      Acc : Boolean := False;
   begin
      SM.Initialize (V.Model);
      Combo.Set_Selection (V.Vol_Combo, Vol_Model, 1);
      LE.Initialize (V.Filter_Edit, "", Acc);
      pragma Unreferenced (Acc);
      V.Filter_Focus := False;
      V.Disk_Sized := False;
      V.Snap_Sized := False;
      V.Store_Sized := False;
      V.Snap_Hover := 0;
      V.Pkg_Hover := 0;
      V.Now_Ms := 0;

      V.Dir_Tree := (others => <>);
      V.Dir_Tree.Columns := 4;
      V.Dir_Tree.Starts := [0, 54, 72, 86];
      V.Dir_Tree.Marked_Column := 2;
      Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
      V.Dir_Tree.Selected := TT.Item_Index (V.Model.Selected_Dir);

      --  Tab 2 Snapshots table columns: # | Label | Origin | Pins | GC
      V.Snap_Cols := (others => <>);
      V.Snap_Cols.Count := 5;
      V.Snap_Cols.Flexible := 2;
      V.Snap_Cols.Cell_Padding := 7;
      V.Snap_Cols.Width (1) := 40;
      V.Snap_Cols.Width (2) := 215;
      V.Snap_Cols.Width (3) := 114;
      V.Snap_Cols.Width (4) := 50;
      V.Snap_Cols.Width (5) := 90;
      V.Snap_Cols.Minimum (1) := 36;
      V.Snap_Cols.Minimum (2) := 120;
      V.Snap_Cols.Minimum (3) := 104;
      V.Snap_Cols.Minimum (4) := 44;
      V.Snap_Cols.Minimum (5) := 78;

      --  Tab 3 Storehouse packages table columns: Component | Profile | SHA-256 Pin | Size | GC State
      V.Pkg_Cols := (others => <>);
      V.Pkg_Cols.Count := 5;
      V.Pkg_Cols.Flexible := 1;
      V.Pkg_Cols.Cell_Padding := 7;
      V.Pkg_Cols.Width (1) := 162;
      V.Pkg_Cols.Width (2) := 100;
      V.Pkg_Cols.Width (3) := 108;
      V.Pkg_Cols.Width (4) := 72;
      V.Pkg_Cols.Width (5) := 124;
      V.Pkg_Cols.Minimum (1) := 115;
      V.Pkg_Cols.Minimum (2) := 92;
      V.Pkg_Cols.Minimum (3) := 96;
      V.Pkg_Cols.Minimum (4) := 64;
      V.Pkg_Cols.Minimum (5) := 116;
   end Initialize;

   ----------------------------------------------------------------------------
   --  Stacked 3D Volume Allocation Bar + Legend (Tab 1)
   ----------------------------------------------------------------------------
   procedure Draw_Allocation_Bar (C : UI.Canvas; R : UI.Rect; M : SM.Storage_State; Colors : UI.Theme) is
      Tot   : constant Natural := Natural'Max (1, M.Total_MB);
      Bar_R : constant UI.Rect := (R.x, R.y, R.w, 28);
      In_X  : constant Natural := Bar_R.x + 2;
      In_Y  : constant Natural := Bar_R.y + 2;
      In_W  : constant Natural := (if Bar_R.w > 4 then Bar_R.w - 4 else 1);
      In_H  : constant Natural := 24;

      S_MB  : constant Natural := SM.Storehouse_Used_MB (M);
      N_MB  : constant Natural := SM.Snapshots_Used_MB (M);
      U_MB  : constant Natural := SM.User_Zone_Used_MB (M);
      A_MB  : constant Natural := SM.Apps_Cache_Used_MB (M);
      F_MB  : constant Natural := SM.Free_MB (M);

      W_S : constant Natural := Natural ((Interfaces.Unsigned_64 (S_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      W_N : constant Natural := Natural ((Interfaces.Unsigned_64 (N_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      W_U : constant Natural := Natural ((Interfaces.Unsigned_64 (U_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      W_A : constant Natural := Natural ((Interfaces.Unsigned_64 (A_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      Used_W : constant Natural := Natural'Min (In_W, W_S + W_N + W_U + W_A);
      W_F : constant Natural := In_W - Used_W;

      X : Natural := In_X;
      procedure Seg (W : Natural; Top_Col, Bot_Col : UI.Color; Label : String; Light_Text : Boolean) is
      begin
         if W = 0 then return; end if;
         UI.Fill_Rect (C, (X, In_Y, W, In_H / 2), Top_Col);
         UI.Fill_Rect (C, (X, In_Y + In_H / 2, W, In_H - In_H / 2), Bot_Col);
         UI.Fill_Rect (C, (X + W - 1, In_Y, 1, In_H), Colors.edge);
         declare
            TW : constant Natural := UI.Emphasis_Text_Width (Label);
         begin
            if W >= TW + 10 then
               UI.Draw_Emphasis_Text_Transparent
                 (C, X + (W - TW) / 2, In_Y + 4, Label,
                  (if Light_Text then UI.Color (16#FFFF_FFFF#) else Colors.text));
            end if;
         end;
         X := X + W;
      end Seg;
   begin
      UI.Draw_Sunken_Box (C, Bar_R, Colors.panel, Colors);
      Seg (W_S, UI.Color (16#FF27_8798#), UI.Color (16#FF1B_6876#), SM.Format_MB_GB (S_MB), True);
      Seg (W_N, UI.Color (16#FFEA_8C25#), UI.Color (16#FFD0_7212#), SM.Format_MB_GB (N_MB), True);
      Seg (W_U, UI.Color (16#FF3B_82C8#), UI.Color (16#FF28_66A8#), SM.Format_MB_GB (U_MB), True);
      Seg (W_A, UI.Color (16#FF8E_54E9#), UI.Color (16#FF74_38CE#), SM.Format_MB_GB (A_MB), True);
      Seg (W_F, UI.Color (16#FFE4_EAEF#), UI.Color (16#FFD4_DCE4#), SM.Format_MB_GB (F_MB) & " Free", False);

      --  Clean color-swatch legend directly beneath bar
      declare
         LY : constant Natural := Bar_R.y + Bar_R.h + 10;
         LX : Natural := R.x + 2;
         procedure Item (Col : UI.Color; Txt : String) is
            TW : constant Natural := UI.UI_Text_Width (Txt);
         begin
            exit_check : begin
               if LX + 18 + TW > R.x + R.w then
                  return;
               end if;
               UI.Fill_Rect (C, (LX, LY + 2, 11, 11), Col);
               UI.Stroke_Rect (C, (LX, LY + 2, 11, 11), Colors.edge, Colors.highlight);
               UI.Draw_UI_Text_Transparent (C, LX + 16, LY, Txt, Colors.text);
               LX := LX + 16 + TW + 20;
            end exit_check;
         end Item;
      begin
         Item (UI.Color (16#FF1D_6F7D#), "@system/storehouse (" & SM.Format_MB_GB (S_MB) & ")");
         Item (UI.Color (16#FFD9_7706#), "Snapshots (" & SM.Format_MB_GB (N_MB) & ")");
         Item (UI.Color (16#FF2B_6CB0#), "@home Media & Docs (" & SM.Format_MB_GB (U_MB) & ")");
         Item (UI.Color (16#FF7C_3AED#), "Apps & Cache (" & SM.Format_MB_GB (A_MB) & ")");
         Item (UI.Color (16#FFD4_DCE4#), "Free (" & SM.Format_MB_GB (F_MB) & ")");
      end;
   end Draw_Allocation_Bar;

   ----------------------------------------------------------------------------
   --  Clipped Color-Coded Monospace Viewer (Diff / Declarative GitOps CCL)
   ----------------------------------------------------------------------------
   procedure Draw_Monospace_Panel (C : UI.Canvas; R : UI.Rect; Text : String; Colors : UI.Theme) is
      Line_H : constant Natural := 17;
      Max_L  : constant Natural := (if R.h > 10 then (R.h - 10) / Line_H else 1);
      Max_Ch : constant Natural := (if R.w > 18 then (R.w - 18) / Metrics.Mono_Advance else 12);
      Pos    : Positive := Text'First;
      Row    : Natural := 0;
      Clip   : constant UI.Canvas :=
        UI.With_Clip (C, (R.x + 4, R.y + 4, (if R.w > 8 then R.w - 8 else 0),
                          (if R.h > 8 then R.h - 8 else 0)));
   begin
      UI.Fill_Rect (C, R, Colors.field);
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
               First_C : Character := ' ';
               Ink     : UI.Color := Colors.text;
            begin
               if Raw_Len > 0 then
                  --  Find first non-space character for diff coloring
                  for K in Pos .. Eol - 1 loop
                     if Text (K) /= ' ' then
                        First_C := Text (K);
                        exit;
                     end if;
                  end loop;
                  if First_C = '+' then
                     Ink := UI.Color (16#FF15_803D#);
                  elsif First_C = '-' then
                     Ink := UI.Color (16#FFB9_1C1C#);
                  elsif First_C = '~' then
                     Ink := UI.Color (16#FFB4_5309#);
                  elsif First_C = '#' or else First_C = ';' then
                     Ink := Colors.muted;
                  end if;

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
   end Draw_Monospace_Panel;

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
      Vol_R    : UI.Rect := (0, 0, 0, 0);
      Vol_Def  : constant Combo.Model := Vol_Model;
      Pop_Open : constant Boolean := Combo.Is_Open (V.Vol_Combo);
      Tab_Sel  : Positive := SM.Active_Tab'Pos (V.Model.Tab) + 1;
      Tab_Chg  : Boolean := False;
      Tab_In   : UI.Rect;
      Btn_R    : UI.Widget_Result;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Full, Colors.face);

      -------------------------------------------------------------------------
      --  1. Top Machined 3D Toolbar
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (Bar_H), Top_Box);
      declare
         Bar_R  : constant UI.Rect := Stacks.To_Rect (Top_Box);
         Inner  : constant UI.Rect :=
           (Bar_R.x + Pad, Bar_R.y + 5,
            (if Bar_R.w > 2 * Pad then Bar_R.w - 2 * Pad else 0), 28);
         Row_H  : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Inner), Gap => 8);
         Slot   : Stacks.Box;
         W_Scn  : constant Natural := Widgets.Button_Width ("     Scan Disk", Chord_Ctrl_R);
         W_Rec  : constant Natural := Widgets.Button_Width ("Record Snapshot", Chord_Ctrl_S);
         W_GC   : constant Natural := Widgets.Button_Width ("Clean Up");
         Hlth_S : constant String := "NVMe Health: Good (" & Trim_Nat (V.Model.Temp_C) & " C)";
         W_Hlth : constant Natural := Widgets.Metadata_Width (Hlth_S, with_dot => True) + 4;
         W_Vol  : constant Natural := Combo.Preferred_Width (Vol_Def, Min_Width => 230);
      begin
         Widgets.Toolbar (C, Bar_R, Colors);

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Scn), Slot);
         declare
            SR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_SCAN, SR, Damage, Colors,
                            "     Scan Disk", Btn_R, hint => Chord_Ctrl_R);
            CuBit.UI.Icons.Draw
              (C, SR.x + 6, SR.y + (if SR.h > 16 then (SR.h - 16) / 2 else 0), CuBit.UI.Icons.Refresh);
         end;
         if Btn_R.activated then
            SM.Start_Scan (V.Model);
            Action := Action_Usage_Changed;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_Rec), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_RECORD, Stacks.To_Rect (Slot), Damage, Colors,
                         "Record Snapshot", Btn_R, hint => Chord_Ctrl_S);
         if Btn_R.activated then
            SM.Record_Snapshot (V.Model, "Manual Snapshot");
            Action := Action_Usage_Changed;
         end if;

         Stacks.Take_Left (Row_H, Stacks.Layout_Coord (W_GC), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_GC_TOP, Stacks.To_Rect (Slot), Damage, Colors,
                         "Clean Up", Btn_R);
         if Btn_R.activated then
            declare
               Freed, Rem_N : Natural;
            begin
               SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
               pragma Unreferenced (Freed, Rem_N);
               Action := Action_Usage_Changed;
            end;
         end if;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (W_Hlth), Slot);
         declare
            BR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Metadata_Item
              (C, BR, Colors, Hlth_S,
               dot_color => Colors.good, with_dot => True, muted => False);
         end;

         Stacks.Take_Right (Row_H, Stacks.Layout_Coord (W_Vol), Slot);
         Vol_R := Stacks.To_Rect (Slot);
      end;

      -------------------------------------------------------------------------
      --  2. Main 3-Tab Panel (1-based: 1=Disk Usage, 2=Snapshots, 3=Storehouse)
      -------------------------------------------------------------------------
      Body_Box := Stacks.Remaining_V (Root_V);
      declare
         Body_R : constant UI.Rect := Stacks.To_Rect (Body_Box);
         Main_R : constant UI.Rect :=
           (Body_R.x + Pad, Body_R.y + 8,
            (if Body_R.w > 2 * Pad then Body_R.w - 2 * Pad else 0),
            (if Body_R.h > 14 then Body_R.h - 14 else 0));
      begin
         Widgets.Tab_Panel
           (C, UI_St, Map, ID_TABS_MAIN, Main_R, Damage, Colors, Tab_Titles, Tab_Sel, Tab_In, Tab_Chg);
         if Tab_Chg then
            V.Model.Tab := SM.Active_Tab'Val (Tab_Sel - 1);
         end if;
      end;

      -------------------------------------------------------------------------
      --  TAB 1: DISK USAGE
      -------------------------------------------------------------------------
      if V.Model.Tab = SM.Tab_Disk_Usage then
         declare
            DV       : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Tab_In), Gap => Metrics.Space_M);
            Alloc_B  : Stacks.Box;
            Split_B  : Stacks.Box;
            Alloc_In : UI.Rect;
            Left_P, Right_P : UI.Rect;
            Used_MB  : constant Natural := SM.Total_Used_MB (V.Model);
            Used_Pct : constant Natural :=
              Natural ((Interfaces.Unsigned_64 (Used_MB) * 100)
                       / Interfaces.Unsigned_64 (Natural'Max (1, V.Model.Total_MB)));
            Alloc_Title : constant String :=
              "Volume Allocation - " & SM.Format_MB_GB (Used_MB) & " / "
              & SM.Format_MB_GB (V.Model.Total_MB) & " Used (" & Trim_Nat (Used_Pct) & "%)";
         begin
            --  Top Volume Allocation Box
            Stacks.Take_Top (DV, 96, Alloc_B);
            Widgets.Group_Box (C, Stacks.To_Rect (Alloc_B), Colors, Alloc_Title, Alloc_In, padding => 10);
            Draw_Allocation_Bar (C, Alloc_In, V.Model, Colors);
            if V.Model.Scanning then
               UI.Busy_Bars.Draw
                 (C, (Alloc_In.x, Alloc_In.y + Alloc_In.h - UI.Busy_Bars.HEIGHT, Alloc_In.w, UI.Busy_Bars.HEIGHT),
                  Colors, V.Now_Ms);
            end if;

            --  Bottom 64/36 Split Pane: Directory Breakdown | Summary + Maintenance
            Split_B := Stacks.Remaining_V (DV);
            declare
               SR : constant UI.Rect := Stacks.To_Rect (Split_B);
            begin
               if not V.Disk_Sized and then SR.w > 420 then
                  V.Disk_Split := (SR.w * 63) / 100;
                  V.Disk_Sized := True;
               end if;
               Widgets.Split_Pane
                 (C, UI_St, Map, ID_SPLIT_DISK, SR, Damage, Colors,
                  vertical => True, position => V.Disk_Split,
                  first => Left_P, second => Right_P, minFirst => 500, minSecond => 320);
            end;

            --  Left: Directory Breakdown Tree-Table
            declare
               Dir_In : UI.Rect;
            begin
               Widgets.Group_Box (C, Left_P, Colors, "Directory Breakdown", Dir_In, padding => 8);
               Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
               if V.Model.Selected_Dir <= V.Model.Dir_Total then
                  V.Dir_Tree.Selected := TT.Item_Index (V.Model.Selected_Dir);
               end if;
               V.Dir_Area := (Dir_In.x + 1, Dir_In.y + 1,
                              (if Dir_In.w > 2 then Dir_In.w - 2 else 0),
                              (if Dir_In.h > 2 then Dir_In.h - 2 else 0));
               UI.Fill_Rect (C, Dir_In, Colors.field);
               UI.Stroke_Rect (C, Dir_In, Colors.edge, Colors.highlight);
               Ctrls.Add_Surface (Map, ID_DIR_SURF, V.Dir_Area);
               Dir_Tree_Rows.Draw
                 (C, V.Dir_Area, V.Model, V.Dir_Tree, "Path|Size|Share|Items",
                  Focused => True, Colors => Alloy_Tree_Palette (Colors));
            end;

            --  Right: Volume & Storehouse Summary + Quick Maintenance
            declare
               RV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Right_P), Gap => Metrics.Space_M);
               Sum_B   : Stacks.Box;
               Mnt_B   : Stacks.Box;
               Sum_In, Mnt_In : UI.Rect;
               Row_H   : constant Natural := 22;
               Act_S   : SS.Snapshot_Value renames V.Model.Snaps (V.Model.Active_Snap);
               Rec_MB  : constant Natural := SM.Reclaimable_MB (V.Model);
               Rec_N   : constant Natural := SM.Reclaimable_Count (V.Model);
            begin
               Stacks.Take_Top (RV, 156, Sum_B);
               Widgets.Group_Box (C, Stacks.To_Rect (Sum_B), Colors, "Volume Summary", Sum_In, padding => 10);
               Widgets.Key_Value
                 (C, (Sum_In.x, Sum_In.y, Sum_In.w, Row_H), Colors,
                  "Active Snapshot:", "Snapshot #" & Trim_Nat (Natural (Act_S.Number)));
               Widgets.Key_Value
                 (C, (Sum_In.x, Sum_In.y + Row_H, Sum_In.w, Row_H), Colors,
                  "Pinned Packages:", Trim_Nat (SM.Pinned_Pkg_Count (V.Model)) & " Verified");
               Widgets.Key_Value
                 (C, (Sum_In.x, Sum_In.y + Row_H * 2, Sum_In.w, Row_H), Colors,
                  "Reclaimable:", SM.Format_MB_GB (Rec_MB) & " (" & Trim_Nat (Rec_N) & " unused)");
               Widgets.Key_Value
                 (C, (Sum_In.x, Sum_In.y + Row_H * 3, Sum_In.w, Row_H), Colors,
                  "Filesystem:", (if V.Model.Volume_Idx = 1 then "CuBit UFS (NVMe0n1)" else "CuBit UFS (NVMe1n1)"));
               Widgets.Key_Value
                 (C, (Sum_In.x, Sum_In.y + Row_H * 4, Sum_In.w, Row_H), Colors,
                  "Vault Encryption:", "AES-256-GCM");

               Mnt_B := Stacks.Remaining_V (RV);
               Widgets.Group_Box (C, Stacks.To_Rect (Mnt_B), Colors, "Quick Maintenance", Mnt_In, padding => 10);
               declare
                  GC_Lbl : constant String :=
                    (if Rec_MB > 0 then "Clean Unused Space (Free " & SM.Format_MB_GB (Rec_MB) & ")"
                     else "Clean Unused Space (Clean)");
               begin
                  Widgets.Button
                    (C, UI_St, Map, ID_BTN_Q_GC, (Mnt_In.x, Mnt_In.y, Mnt_In.w, 30),
                     Damage, Colors, GC_Lbl, Btn_R);
                  if Btn_R.activated then
                     declare
                        Freed, Rem_N : Natural;
                     begin
                        SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
                        pragma Unreferenced (Freed, Rem_N);
                        Action := Action_Usage_Changed;
                     end;
                  end if;

                  Widgets.Button
                    (C, UI_St, Map, ID_BTN_Q_DIFF, (Mnt_In.x, Mnt_In.y + 38, Mnt_In.w, 30),
                     Damage, Colors, "Compare Snapshots", Btn_R);
                  if Btn_R.activated then
                     V.Model.Tab := SM.Tab_Snapshots;
                     V.Model.Snap_Detail := SM.Detail_Diff;
                  end if;

                  Widgets.Button
                    (C, UI_St, Map, ID_BTN_Q_EXPORT, (Mnt_In.x, Mnt_In.y + 76, Mnt_In.w, 30),
                     Damage, Colors, "Export System Config", Btn_R);
                  if Btn_R.activated then
                     V.Model.Tab := SM.Tab_Snapshots;
                     V.Model.Snap_Detail := SM.Detail_Declarative_CCL;
                  end if;
               end;
            end;
         end;

      -------------------------------------------------------------------------
      --  TAB 2: SYSTEM SNAPSHOTS (Real System_Snapshots + Diff + Try-It)
      -------------------------------------------------------------------------
      elsif V.Model.Tab = SM.Tab_Snapshots then
         declare
            SV       : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Tab_In), Gap => 8);
            Try_Box  : Stacks.Box;
            Sp_Box   : Stacks.Box;
            Left_P, Right_P : UI.Rect;
         begin
            --  Optional Try-It Auto-Revert Countdown Banner
            if V.Model.Try_Active then
               Stacks.Take_Top (SV, 38, Try_Box);
               declare
                  TR : constant UI.Rect := Stacks.To_Rect (Try_Box);
                  KW : constant Natural := Widgets.Button_Width ("Keep Permanently");
                  RW : constant Natural := Widgets.Button_Width ("Revert Now");
                  Msg : constant String :=
                    "TRY-IT ACTIVE on Snapshot #"
                    & Trim_Nat (Natural (V.Model.Snaps (V.Model.Active_Snap).Number))
                    & "  -  Auto-reverting in " & Trim_Nat (V.Model.Try_Remain_Sec) & "s unless confirmed!";
               begin
                  UI.Fill_Rect (C, TR, UI.Color (16#FFFE_F3C7#));
                  UI.Stroke_Rect (C, TR, UI.Color (16#FFD9_7706#), Colors.highlight);
                  UI.Draw_Emphasis_Text_Transparent (C, TR.x + 10, TR.y + 10, Msg, UI.Color (16#FF92_400E#));
                  Widgets.Button
                    (C, UI_St, Map, ID_BTN_TRY_REV, (TR.x + TR.w - RW - 6, TR.y + 5, RW, 28),
                     Damage, Colors, "Revert Now", Btn_R);
                  if Btn_R.activated then
                     SM.Revert_Try_It (V.Model);
                     Action := Action_Usage_Changed;
                  end if;
                  Widgets.Button
                    (C, UI_St, Map, ID_BTN_TRY_KEEP, (TR.x + TR.w - RW - KW - 14, TR.y + 5, KW, 28),
                     Damage, Colors, "Keep Permanently", Btn_R);
                  if Btn_R.activated then
                     SM.Keep_Try_It (V.Model);
                     Action := Action_Usage_Changed;
                  end if;
               end;
            end if;

            Sp_Box := Stacks.Remaining_V (SV);
            declare
               SR : constant UI.Rect := Stacks.To_Rect (Sp_Box);
            begin
               if not V.Snap_Sized and then SR.w > 420 then
                  V.Snap_Split := (SR.w * 56) / 100;
                  V.Snap_Sized := True;
               end if;
               Widgets.Split_Pane
                 (C, UI_St, Map, ID_SPLIT_SNAP, SR, Damage, Colors,
                  vertical => True, position => V.Snap_Split,
                  first => Left_P, second => Right_P, minFirst => 480, minSecond => 360);
            end;

            --  Left: Snapshots Timeline Table + Action Buttons
            declare
               L_In    : UI.Rect;
               Act_H   : constant Natural := 34;
               Tbl_R   : UI.Rect;
               HeaderH : constant Natural := 24;
               Row_H   : constant Natural := 26;
               Right_F : constant Tables.Column_Flags := [4 => True, others => False];
               function Col_Title (Col : Tables.Column_Index) return String is
                 (case Col is
                     when 1 => "#",
                     when 2 => "Snapshot Label",
                     when 3 => "Origin",
                     when 4 => "Pins",
                     when others => "Status");
               procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
            begin
               Widgets.Group_Box (C, Left_P, Colors, "System Snapshots", L_In, padding => 8);
               Tbl_R := (L_In.x, L_In.y, L_In.w, (if L_In.h > Act_H + 8 then L_In.h - Act_H - 8 else L_In.h));
               declare
                  H_Rect : constant UI.Rect := (Tbl_R.x, Tbl_R.y, Tbl_R.w, Natural'Min (HeaderH, Tbl_R.h));
                  R_Area : constant UI.Rect :=
                    (Tbl_R.x, Tbl_R.y + H_Rect.h, Tbl_R.w,
                     (if Tbl_R.h > H_Rect.h then Tbl_R.h - H_Rect.h else 0));
               begin
                  UI.Fill_Rect (C, Tbl_R, Colors.field);
                  UI.Stroke_Rect (C, Tbl_R, Colors.edge, Colors.highlight);
                  Draw_Hdr (C, UI_St, Map, ID_SNAP_COLS, H_Rect, Damage, Colors, V.Snap_Cols, Right_Aligned => Right_F);
                  Ctrls.Add_Surface (Map, ID_SNAP_SURF, R_Area);

                  V.Snap_Hover := 0;
                  if UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area) and then UI_St.pointer.y >= R_Area.y then
                     declare
                        Row_I : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
                     begin
                        if Row_I >= 1 and then Row_I <= V.Model.Snap_Total then
                           V.Snap_Hover := Row_I;
                           if not Pop_Open and then UI_St.pointer.pressed then
                              V.Model.Selected_Snap := SM.Snap_Index (V.Model.Snap_Total - Row_I + 1);
                           end if;
                        end if;
                     end;
                  end if;

                  --  Display newest snapshot first (standard timeline order)
                  for Row in 1 .. V.Model.Snap_Total loop
                     exit when (Row - 1) * Row_H + Row_H > R_Area.h;
                     declare
                        Idx  : constant SM.Snap_Index := SM.Snap_Index (V.Model.Snap_Total - Row + 1);
                        S    : SS.Snapshot_Value renames V.Model.Snaps (Idx);
                        RBox : constant UI.Rect := (R_Area.x, R_Area.y + (Row - 1) * Row_H, R_Area.w, Row_H);
                        Sel  : constant Boolean := (Idx = V.Model.Selected_Snap);
                        Is_A : constant Boolean := (Idx = V.Model.Active_Snap);
                        St_S : constant String :=
                          (if Is_A and then S.Starred then "* Active"
                           elsif Is_A then "Active"
                           elsif S.Starred then "* Starred"
                           else "Ready");
                        function Cell (Col : Tables.Column_Index) return String is
                          (case Col is
                              when 1 => "#" & Trim_Nat (Natural (S.Number)),
                              when 2 => SS.Label_Text (S),
                              when 3 => SS.Origin_Label (S.Origin),
                              when 4 => Trim_Nat (S.Count),
                              when others => St_S);
                        function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                          (if Sel then Default
                           elsif Col = 5 and then Is_A then UI.Color (16#FF15_803D#)
                           elsif Col = 5 and then S.Starred then UI.Color (16#FFB4_5309#)
                           elsif Col in 1 | 3 then Colors.muted
                           else Default);
                        procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                     begin
                        Draw_Row (C, RBox, Colors, V.Snap_Cols, Sel, Row = V.Snap_Hover, Right_Aligned => Right_F);
                     end;
                  end loop;
               end;

               --  Bottom Snapshot Action Buttons
               declare
                  AY : constant Natural := Tbl_R.y + Tbl_R.h + 8;
                  BH : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box ((L_In.x, AY, L_In.w, 28)), Gap => 6);
                  Sl : Stacks.Box;
                  procedure Add_Btn (ID : Ctrls.Control_ID; Lbl : String; Clicked : out Boolean) is
                     W : constant Natural := Widgets.Button_Width (Lbl);
                  begin
                     Stacks.Take_Left (BH, Stacks.Layout_Coord (W), Sl);
                     Widgets.Button (C, UI_St, Map, ID, Stacks.To_Rect (Sl), Damage, Colors, Lbl, Btn_R);
                     Clicked := Btn_R.activated;
                  end Add_Btn;
                  Hit : Boolean := False;
               begin
                  Add_Btn (ID_BTN_S_REC, "Record", Hit);
                  if Hit then SM.Record_Snapshot (V.Model, "Manual Snapshot"); Action := Action_Usage_Changed; end if;

                  Add_Btn (ID_BTN_S_TRY, "Try-It (60s)", Hit);
                  if Hit then SM.Start_Try_It (V.Model, V.Model.Selected_Snap, 60); Action := Action_Usage_Changed; end if;

                  Add_Btn (ID_BTN_S_SWITCH, "Switch", Hit);
                  if Hit then SM.Switch_Snapshot (V.Model, V.Model.Selected_Snap); Action := Action_Usage_Changed; end if;

                  Add_Btn (ID_BTN_S_STAR, "Star", Hit);
                  if Hit then SM.Toggle_Star (V.Model, V.Model.Selected_Snap); Action := Action_Usage_Changed; end if;

                  Add_Btn (ID_BTN_S_DIFF, "Diff", Hit);
                  if Hit then V.Model.Snap_Detail := SM.Detail_Diff; end if;

                  Add_Btn (ID_BTN_S_CCL, "Export Config", Hit);
                  if Hit then V.Model.Snap_Detail := SM.Detail_Declarative_CCL; end if;
               end;
            end;

            --  Right: Snapshot Changes or Declarative System Config
            declare
               R_In  : UI.Rect;
               Title : constant String :=
                 (if V.Model.Snap_Detail = SM.Detail_Diff
                  then "Snapshot Changes"
                  else "Declarative System Config");
               Body_Text : constant String :=
                 (if V.Model.Snap_Detail = SM.Detail_Diff
                  then SSD.Format_Diff (SM.Compute_Selected_Diff (V.Model))
                  else SM.Export_Selected_Declarative (V.Model));
               Foot_S : constant String :=
                 (if V.Model.Snap_Detail = SM.Detail_Diff
                  then "Compares service digests, system settings & vault state"
                  else "Excludes personal settings and encrypted vault keys");
            begin
               Widgets.Group_Box (C, Right_P, Colors, Title, R_In, padding => 10);
               declare
                  TR : constant UI.Rect := (R_In.x, R_In.y, R_In.w, (if R_In.h > 26 then R_In.h - 26 else R_In.h));
               begin
                  Draw_Monospace_Panel (C, TR, Body_Text, Colors);
                  if R_In.h >= 26 then
                     UI.Draw_UI_Text_Transparent (C, R_In.x + 2, TR.y + TR.h + 7, Foot_S, Colors.muted);
                  end if;
               end;
            end;
         end;

      -------------------------------------------------------------------------
      --  TAB 3: STOREHOUSE & PACKAGES (Storehouse.Profiles + SIGN-001 + GC)
      -------------------------------------------------------------------------
      else
         declare
            TV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Tab_In), Gap => 8);
            Sub_Bar : Stacks.Box;
            Sp_Box  : Stacks.Box;
            Left_P, Right_P : UI.Rect;
            Prof_I  : Natural := V.Model.Profile_Filter;
         begin
            --  Sub-toolbar: Profile filter Segmented_Control + Search + Verify + GC
            Stacks.Take_Top (TV, 30, Sub_Bar);
            declare
               SH       : Stacks.HStack := Stacks.Make_HStack (Sub_Bar, Gap => 8);
               Slot     : Stacks.Box;
               Prof_Chg : Boolean := False;
               W_Ver    : constant Natural := Widgets.Button_Width ("Verify Signatures");
               W_GC     : constant Natural := Widgets.Button_Width ("Clean Up");
            begin
               Stacks.Take_Left (SH, 344, Slot);
               Widgets.Segmented_Control
                 (C, UI_St, Map, ID_PROF_SEG, Stacks.To_Rect (Slot), Damage, Colors, Prof_Labels, Prof_I, Prof_Chg);
               if Prof_Chg or else Prof_I /= V.Model.Profile_Filter then
                  SM.Set_Profile_Filter (V.Model, Prof_I);
               end if;

               Stacks.Take_Left (SH, 220, Slot);
               declare
                  FR   : constant UI.Rect := Stacks.To_Rect (Slot);
                  Txt  : constant String := LE.Content (V.Filter_Edit);
                  Disp : constant String :=
                    (if Txt'Length > 0 or else V.Filter_Focus then Txt else "Filter packages / SHA-256...");
               begin
                  if V.Filter_Focus then
                     UI_St.keyboardItem := UI.State.Widget_ID (ID_PKG_FILTER);
                     UI_St.textCursor := LE.Cursor (V.Filter_Edit) - 1;
                     UI_St.textSelectionStart := LE.Selection_First (V.Filter_Edit) - 1;
                     UI_St.textSelectionEnd := LE.Selection_Last (V.Filter_Edit) - 1;
                  elsif UI_St.keyboardItem = UI.State.Widget_ID (ID_PKG_FILTER) then
                     UI_St.keyboardItem := UI.State.NO_ITEM;
                  end if;
                  Widgets.Text_Field (C, UI_St, Map, ID_PKG_FILTER, FR, Damage, Colors, Disp, Btn_R);
                  if Btn_R.activated then
                     V.Filter_Focus := True;
                  end if;
               end;

               Stacks.Take_Right (SH, Stacks.Layout_Coord (W_GC), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_PKG_GC, Stacks.To_Rect (Slot), Damage, Colors, "Clean Up", Btn_R);
               if Btn_R.activated then
                  declare
                     Freed, Rem_N : Natural;
                  begin
                     SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
                     pragma Unreferenced (Freed, Rem_N);
                     Action := Action_Usage_Changed;
                  end;
               end if;

               Stacks.Take_Right (SH, Stacks.Layout_Coord (W_Ver), Slot);
               Widgets.Button
                 (C, UI_St, Map, ID_BTN_VERIFY, Stacks.To_Rect (Slot), Damage, Colors, "Verify Signatures", Btn_R);
               if Btn_R.activated then
                  declare
                     Ver_N : Natural;
                  begin
                     SM.Verify_All_Signatures (V.Model, Ver_N);
                     pragma Unreferenced (Ver_N);
                  end;
               end if;
            end;

            --  Split Pane: Storehouse Package Table | Package & SIGN-001 Inspector
            Sp_Box := Stacks.Remaining_V (TV);
            declare
               SR : constant UI.Rect := Stacks.To_Rect (Sp_Box);
            begin
               if not V.Store_Sized and then SR.w > 420 then
                  V.Store_Split := (SR.w * 64) / 100;
                  V.Store_Sized := True;
               end if;
               Widgets.Split_Pane
                 (C, UI_St, Map, ID_SPLIT_STORE, SR, Damage, Colors,
                  vertical => True, position => V.Store_Split,
                  first => Left_P, second => Right_P, minFirst => 500, minSecond => 320);
            end;

            --  Left: Storehouse Content-Addressed Objects Table
            declare
               L_In    : UI.Rect;
               HeaderH : constant Natural := 24;
               Row_H   : constant Natural := 26;
               Right_F : constant Tables.Column_Flags := [4 => True, others => False];
               Vis_Map : array (1 .. SM.MAX_PACKAGES) of SM.Pkg_Index := [others => 1];
               Vis_Cnt : Natural := 0;

               function Col_Title (Col : Tables.Column_Index) return String is
                 (case Col is
                     when 1 => "Component",
                     when 2 => "Profile",
                     when 3 => "SHA-256 Pin",
                     when 4 => "Size",
                     when others => "GC State");
               procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
            begin
               Widgets.Group_Box
                 (C, Left_P, Colors, "Content-Addressed Storehouse (@system/storehouse)", L_In, padding => 8);
               for I in 1 .. V.Model.Pkg_Total loop
                  if SM.Pkg_Matches_Filter (V.Model, SM.Pkg_Index (I)) then
                     Vis_Cnt := Vis_Cnt + 1;
                     Vis_Map (Vis_Cnt) := SM.Pkg_Index (I);
                  end if;
               end loop;

               declare
                  H_Rect : constant UI.Rect := (L_In.x, L_In.y, L_In.w, Natural'Min (HeaderH, L_In.h));
                  R_Area : constant UI.Rect :=
                    (L_In.x, L_In.y + H_Rect.h, L_In.w,
                     (if L_In.h > H_Rect.h then L_In.h - H_Rect.h else 0));
               begin
                  UI.Fill_Rect (C, L_In, Colors.field);
                  UI.Stroke_Rect (C, L_In, Colors.edge, Colors.highlight);
                  Draw_Hdr (C, UI_St, Map, ID_PKG_COLS, H_Rect, Damage, Colors, V.Pkg_Cols, Right_Aligned => Right_F);
                  Ctrls.Add_Surface (Map, ID_PKG_SURF, R_Area);

                  V.Pkg_Hover := 0;
                  if UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area) and then UI_St.pointer.y >= R_Area.y then
                     declare
                        Row_I : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
                     begin
                        if Row_I >= 1 and then Row_I <= Vis_Cnt then
                           V.Pkg_Hover := Row_I;
                           if not Pop_Open and then UI_St.pointer.pressed then
                              V.Model.Selected_Pkg := Vis_Map (Row_I);
                           end if;
                        end if;
                     end;
                  end if;

                  for Row in 1 .. Vis_Cnt loop
                     exit when (Row - 1) * Row_H + Row_H > R_Area.h;
                     declare
                        Idx  : constant SM.Pkg_Index := Vis_Map (Row);
                        P    : SM.Storehouse_Pkg renames V.Model.Pkgs (Idx);
                        RBox : constant UI.Rect := (R_Area.x, R_Area.y + (Row - 1) * Row_H, R_Area.w, Row_H);
                        Sel  : constant Boolean := (Idx = V.Model.Selected_Pkg);
                        function Cell (Col : Tables.Column_Index) return String is
                          (case Col is
                              when 1 => SM.Pkg_Name (P),
                              when 2 => SM.Pkg_Profile (P),
                              when 3 => SM.Short_Digest (P.Digest),
                              when 4 => SM.Format_MB_GB (P.Size_MB),
                              when others => SM.Pkg_GC_Label (P.GC_State));
                        function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                          (if Sel then Default
                           elsif Col = 5 and then P.GC_State = SM.GC_Active_Pin then UI.Color (16#FF15_803D#)
                           elsif Col = 5 and then P.GC_State = SM.GC_Unreferenced then UI.Color (16#FFB4_5309#)
                           elsif Col = 5 then UI.Color (16#FF1D_4ED8#)
                           elsif Col in 2 | 3 then Colors.muted
                           else Default);
                        procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                     begin
                        Draw_Row (C, RBox, Colors, V.Pkg_Cols, Sel, Row = V.Pkg_Hover, Right_Aligned => Right_F);
                     end;
                  end loop;
               end;
            end;

            --  Right: Package & SIGN-001 Trust Inspector
            declare
               R_In  : UI.Rect;
               Row_H : constant Natural := 22;
            begin
               Widgets.Group_Box (C, Right_P, Colors, "Package Details", R_In, padding => 10);
               if V.Model.Pkg_Total > 0 and then V.Model.Selected_Pkg <= V.Model.Pkg_Total then
                  declare
                     P     : SM.Storehouse_Pkg renames V.Model.Pkgs (V.Model.Selected_Pkg);
                     FullH : constant String := SS.Hex (P.Digest);
                     Dig_Text : constant String :=
                       "SHA-256 Content Digest:" & ASCII.LF
                       & FullH (1 .. 32) & ASCII.LF
                       & FullH (33 .. 64) & ASCII.LF & ASCII.LF
                       & "Path: @system/storehouse/executables/" & ASCII.LF
                       & "Trust: Local Builder CA";
                     Pin_Lbl : constant String :=
                       (if P.GC_State = SM.GC_Active_Pin then "Allow Cleanup"
                        else "Pin to Active Profile");
                     GC_Lbl : constant String :=
                       "Clean Unused Space (Free " & SM.Format_MB_GB (SM.Reclaimable_MB (V.Model)) & ")";
                  begin
                     Widgets.Key_Value (C, (R_In.x, R_In.y, R_In.w, Row_H), Colors,
                                        "Component:", SM.Pkg_Name (P));
                     Widgets.Key_Value (C, (R_In.x, R_In.y + Row_H, R_In.w, Row_H), Colors,
                                        "Profile / Gen:", SM.Pkg_Profile (P) & " (gen " & SP.Image (P.Generation) & ")");
                     Widgets.Key_Value (C, (R_In.x, R_In.y + Row_H * 2, R_In.w, Row_H), Colors,
                                        "Kind:", SM.Pkg_Kind_Label (P.Kind));
                     Widgets.Key_Value (C, (R_In.x, R_In.y + Row_H * 3, R_In.w, Row_H), Colors,
                                        "Size:", SM.Format_MB_GB (P.Size_MB));
                     Widgets.Key_Value (C, (R_In.x, R_In.y + Row_H * 4, R_In.w, Row_H), Colors,
                                        "Status:", SM.Pkg_GC_Label (P.GC_State));
                     Widgets.Key_Value (C, (R_In.x, R_In.y + Row_H * 5, R_In.w, Row_H), Colors,
                                        "Signature:", "Verified (ECDSA-P384)");

                     declare
                        Dig_Y : constant Natural := R_In.y + Row_H * 6 + 8;
                        Dig_H : constant Natural :=
                          (if R_In.h > Row_H * 6 + 96 then R_In.h - (Row_H * 6 + 96) else 92);
                     begin
                        Draw_Monospace_Panel (C, (R_In.x, Dig_Y, R_In.w, Dig_H), Dig_Text, Colors);

                        Widgets.Button
                          (C, UI_St, Map, ID_BTN_PIN_TOG, (R_In.x, Dig_Y + Dig_H + 10, R_In.w, 30),
                           Damage, Colors, Pin_Lbl, Btn_R);
                        if Btn_R.activated then
                           SM.Toggle_Pkg_Pin (V.Model, V.Model.Selected_Pkg);
                           Action := Action_Usage_Changed;
                        end if;

                        Widgets.Button
                          (C, UI_St, Map, ID_BTN_GC_SIDE, (R_In.x, Dig_Y + Dig_H + 46, R_In.w, 30),
                           Damage, Colors, GC_Lbl, Btn_R);
                        if Btn_R.activated then
                           declare
                              Freed, Rem_N : Natural;
                           begin
                              SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
                              pragma Unreferenced (Freed, Rem_N);
                              Action := Action_Usage_Changed;
                           end;
                        end if;
                     end;
                  end;
               end if;
            end;
         end;
      end if;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines with raised keycaps)
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Ctrl_R, "scan");
         SL.Add_Hint (Line, Chord_Ctrl_S, "snap");
         SL.Add_Hint (Line, Chord_1, "disk");
         SL.Add_Hint (Line, Chord_2, "snaps");
         SL.Add_Hint (Line, Chord_3, "store");
         SL.Add_Hint (Line, Chord_G, "clean");
         SL.Draw (C, Status_R, Colors, SM.Status_Str (V.Model), Line,
                  (if V.Model.Volume_Idx = 1 then "NVMe0" else "NVMe1") & " · "
                  & SM.Format_Share_Pct (SM.Total_Used_MB (V.Model), V.Model.Total_MB) & " Used");
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer Volume Combo & Menu Bar Overlays
      -------------------------------------------------------------------------
      Combo.Sync_Selection (V.Vol_Combo, Vol_Def, V.Model.Volume_Idx);
      Combo.Draw (C, Map, V.Vol_Combo, Vol_Def, ID_VOL_COMBO, Vol_R, Colors,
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
      Vol_Def : constant Combo.Model := Vol_Model;
      Chg     : Boolean := False;
      Hnd     : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
            Freed, Rem_N : Natural;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_SCAN      => SM.Start_Scan (V.Model); Action := Action_Usage_Changed;
                  when CMD_SNAP      => SM.Record_Snapshot (V.Model, "Manual Snapshot"); Action := Action_Usage_Changed;
                  when CMD_GC        => SM.Run_Storehouse_GC (V.Model, Freed, Rem_N); pragma Unreferenced (Freed, Rem_N); Action := Action_Usage_Changed;
                  when CMD_CLOSE     => Action := Action_Close;
                  when CMD_TAB_DISK  => V.Model.Tab := SM.Tab_Disk_Usage;
                  when CMD_TAB_SNAPS => V.Model.Tab := SM.Tab_Snapshots;
                  when CMD_TAB_STORE => V.Model.Tab := SM.Tab_Storehouse;
                  when others        => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.Vol_Combo) or else Combo.Is_Combo_Control (ID_VOL_COMBO, Target) then
         Combo.Handle_Pointer (V.Vol_Combo, Vol_Def, Map, ID_VOL_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Vol_Combo);
            begin
               if Sel in 1 .. 2 then
                  SM.Select_Volume (V.Model, Sel);
                  Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
                  Action := Action_Usage_Changed;
               end if;
            end;
         end if;
         Handled := Hnd;
         return;
      end if;

      if PAction = Ctrls.Pointer_Press then
         if Target = ID_PKG_FILTER then
            V.Filter_Focus := True;
            Handled := True;
            return;
         else
            V.Filter_Focus := False;
         end if;

         if V.Model.Tab = SM.Tab_Disk_Usage and then UI.Point_In_Rect (X, Y, V.Dir_Area)
           and then V.Model.Dir_Total > 0
         then
            declare
               W    : TT.Wish := TT.No_Wish;
               Item : TT.Item_Index := 1;
            begin
               Dir_Tree_Rows.Click (V.Dir_Tree, V.Model, V.Dir_Area, X, Y, W, Item);
               if W = TT.Toggle then
                  SM.Toggle_Dir (V.Model, SM.Dir_Index (Item));
                  V.Model.Selected_Dir := SM.Dir_Index (Item);
                  Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
                  Handled := True;
               elsif W = TT.Moved then
                  V.Model.Selected_Dir := SM.Dir_Index (Item);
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

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) and then K = Keys.Q then
         Action := Action_Close;
         Handled := True;
         return;
      end if;

      if not V.Filter_Focus then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
            Freed, Rem_N : Natural;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_SCAN      => SM.Start_Scan (V.Model); Action := Action_Usage_Changed;
                  when CMD_SNAP      => SM.Record_Snapshot (V.Model, "Manual Snapshot"); Action := Action_Usage_Changed;
                  when CMD_GC        => SM.Run_Storehouse_GC (V.Model, Freed, Rem_N); pragma Unreferenced (Freed, Rem_N); Action := Action_Usage_Changed;
                  when CMD_CLOSE     => Action := Action_Close;
                  when CMD_TAB_DISK  => V.Model.Tab := SM.Tab_Disk_Usage;
                  when CMD_TAB_SNAPS => V.Model.Tab := SM.Tab_Snapshots;
                  when CMD_TAB_STORE => V.Model.Tab := SM.Tab_Storehouse;
                  when others        => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Ctrl then
         case K is
            when Keys.R =>
               SM.Start_Scan (V.Model);
               Action := Action_Usage_Changed;
               Handled := True;
               return;
            when Keys.S =>
               SM.Record_Snapshot (V.Model, "Manual Snapshot");
               Action := Action_Usage_Changed;
               Handled := True;
               return;
            when others => null;
         end case;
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
            SM.Set_Pkg_Filter (V.Model, "");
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
                  SM.Set_Pkg_Filter (V.Model, LE.Content (V.Filter_Edit));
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
                  SM.Set_Pkg_Filter (V.Model, LE.Content (V.Filter_Edit));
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
         when Keys.Digit_1 => V.Model.Tab := SM.Tab_Disk_Usage; Handled := True; return;
         when Keys.Digit_2 => V.Model.Tab := SM.Tab_Snapshots;  Handled := True; return;
         when Keys.Digit_3 => V.Model.Tab := SM.Tab_Storehouse; Handled := True; return;
         when Keys.G =>
            declare
               Freed, Rem_N : Natural;
            begin
               SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
               pragma Unreferenced (Freed, Rem_N);
               Action := Action_Usage_Changed;
               Handled := True;
               return;
            end;
         when others => null;
      end case;

      if V.Model.Tab = SM.Tab_Disk_Usage and then V.Model.Dir_Total > 0 then
         declare
            W    : TT.Wish := TT.No_Wish;
            Item : TT.Item_Index := 1;
         begin
            Dir_Tree_Rows.Key (V.Dir_Tree, V.Model, V.Dir_Area, K, W, Item);
            case W is
               when TT.Moved =>
                  V.Model.Selected_Dir := SM.Dir_Index (Item);
                  Handled := True;
               when TT.Expand =>
                  SM.Expand_Dir (V.Model, SM.Dir_Index (Item), True);
                  Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
                  Handled := True;
               when TT.Collapse =>
                  SM.Expand_Dir (V.Model, SM.Dir_Index (Item), False);
                  Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
                  Handled := True;
               when TT.Toggle =>
                  SM.Toggle_Dir (V.Model, SM.Dir_Index (Item));
                  Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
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
            SM.Set_Pkg_Filter (V.Model, LE.Content (V.Filter_Edit));
         end if;
         Handled := True;
      end if;
   end Handle_Text;
end Storage_View;
