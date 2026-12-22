------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view implementation for storage.app
--  (APP-010.12): CuBit.UI.Boxes layout engine, cached CuBit Isometric icons,
--  aligned Precision Forms, contextual help, dark-theme-aware custom charts &
--  tables, quiet status bar at rest, and destructive action confirmations.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Instrument;
with CuBit.UI.Labels;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Tree_Tables.Rows;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Storehouse.Profiles;
with System_Snapshots;
with System_Snapshots.Diff;

package body Storage_View is
   package UI      renames CuBit.UI;
   package A11y    renames CuBit.UI.Accessibility;
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Ctrls   renames CuBit.UI.Controls;
   package Combo   renames CuBit.UI.Combo_Boxes;
   package I       renames CuBit.UI.Icons;
   package LE      renames Pkg_Filter_Edits;
   package MD      renames CuBit.UI.Message_Dialogs;
   package Widgets renames CuBit.UI.Widgets;
   package Tables  renames CuBit.UI.Tables;
   package SL      renames CuBit.UI.Status_Lines;
   package Tips_Pk renames CuBit.UI.Tooltips;
   package TT      renames CuBit.UI.Tree_Tables;
   package Inst    renames CuBit.UI.Instrument;
   package M       renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package SM      renames Storage_Model;
   package SS      renames System_Snapshots;
   package SSD     renames System_Snapshots.Diff;
   package SP      renames Storehouse.Profiles;

   use type Keys.Key;
   use type Interfaces.Unsigned_64;
   use type Codec.Decode_Status;
   use type SM.Active_Tab, SM.Dir_Category, SM.Pkg_Kind, SM.Pkg_GC_State, SM.Detail_Mode;
   use type TT.Wish, Ctrls.Pointer_Action;

   --  Control IDs (ID_BTN_SCAN = 10, ID_TABS_MAIN = 15..17 in spec; Combo_Boxes reserves 200..266)
   ID_BTN_RECORD    : constant Ctrls.Control_ID := 11;
   ID_HELP_MAIN     : constant Ctrls.Control_ID := 12;
   ID_VOL_SLOT      : constant B.Widget_Id      := 13;
   ID_STATUS_BAR    : constant B.Widget_Id      := 19;

   --  Tab 1 (Disk Usage)
   ID_ALLOC_BAR     : constant B.Widget_Id      := 20;
   ID_SPLIT_DISK    : constant Ctrls.Control_ID := 21;
   ID_DIR_SURF      : constant Ctrls.Control_ID := 22;
   ID_DISK_SCROLL   : constant Ctrls.Control_ID := 23;
   ID_HELP_GC       : constant Ctrls.Control_ID := 24;
   ID_HELP_VAULT    : constant Ctrls.Control_ID := 25;
   ID_BTN_Q_GC      : constant Ctrls.Control_ID := 26;
   ID_BTN_Q_DIFF    : constant Ctrls.Control_ID := 27;
   ID_BTN_Q_EXPORT  : constant Ctrls.Control_ID := 28;

   --  Tab 2 (System Snapshots)
   ID_SPLIT_SNAP    : constant Ctrls.Control_ID := 30;
   ID_SNAP_SURF     : constant Ctrls.Control_ID := 31;
   ID_SNAP_MONO     : constant B.Widget_Id      := 32;
   ID_SNAP_SCROLL   : constant Ctrls.Control_ID := 33;
   ID_SNAP_MODE     : constant Ctrls.Control_ID := 34; -- 34..35
   ID_HELP_SNAPS    : constant Ctrls.Control_ID := 36;
   ID_BTN_S_REC     : constant Ctrls.Control_ID := 40;
   ID_BTN_S_TRY     : constant Ctrls.Control_ID := 41;
   ID_BTN_S_SWITCH  : constant Ctrls.Control_ID := 42;
   ID_BTN_S_STAR    : constant Ctrls.Control_ID := 43;
   ID_BTN_TRY_KEEP  : constant Ctrls.Control_ID := 46;
   ID_BTN_TRY_REV   : constant Ctrls.Control_ID := 47;
   ID_SNAP_COLS     : constant Tables.Column_ID_Base := 100; -- 100..115

   --  Tab 3 (Storehouse & Packages)
   ID_PROF_SEG      : constant Ctrls.Control_ID := 50; -- 50..53
   ID_PKG_FILTER    : constant Ctrls.Control_ID := 55;
   ID_BTN_CLEAR_FLT : constant Ctrls.Control_ID := 56;
   ID_BTN_VERIFY    : constant Ctrls.Control_ID := 57;
   ID_HELP_STORE    : constant Ctrls.Control_ID := 58;
   ID_SPLIT_STORE   : constant Ctrls.Control_ID := 60;
   ID_PKG_SURF      : constant Ctrls.Control_ID := 61;
   ID_STORE_SCROLL  : constant Ctrls.Control_ID := 62;
   ID_BTN_PIN_TOG   : constant Ctrls.Control_ID := 70;
   ID_BTN_GC_SIDE   : constant Ctrls.Control_ID := 71;
   ID_PKG_COLS      : constant Tables.Column_ID_Base := 120; -- 120..135

   --  Destructive confirmation modal controls
   ID_MODAL_CANCEL  : constant Ctrls.Control_ID := 80;
   ID_MODAL_ALT     : constant Ctrls.Control_ID := 81;
   ID_MODAL_CONFIRM : constant Ctrls.Control_ID := 82;

   ID_VOL_COMBO     : constant Combo.ID_Base    := 200; -- 200..266

   --  Icon lookup slots for Boxes.Render
   Slot_Action_Base : constant Natural := 1;
   Slot_Hero_Base   : constant Natural := 20;

   function Action_Slot (Kind : Action_Icon_Kind) return Natural is
     (Slot_Action_Base + Action_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Action_Base
        and then Slot < Slot_Action_Base + Action_Icon_Kind'Pos (Action_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Action_Icon_Kind := Action_Icon_Kind'Val (Slot - Slot_Action_Base);
         begin
            return Current_View.Action_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot < Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K_Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   --  Static volume captions (concise so they fit cleanly in narrow toolbars)
   Vol_1 : aliased constant String := "NVMe0 - @system & @home (256 GB)";
   Vol_2 : aliased constant String := "NVMe1 - Media Scratch (1.0 TB)";

   Chord_Ctrl_R : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.R);
   Chord_Ctrl_S : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.S);
   Chord_1      : constant Keys.Chord := Keys."+" (Keys.Digit_1);
   Chord_2      : constant Keys.Chord := Keys."+" (Keys.Digit_2);
   Chord_3      : constant Keys.Chord := Keys."+" (Keys.Digit_3);
   Chord_G      : constant Keys.Chord := Keys."+" (Keys.G);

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
      P    : Inst.Palette := Inst.Instrument;
      Dark : constant Boolean := UI.Is_Dark_Theme (Colors);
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
      P.Selection      := (if Dark then 16#1F3F4F# else 16#C8E3ED#);
      P.Selection_Text := To_RGB24 (Colors.text);
      P.Caller_Line    := (if Dark then 16#263440# else 16#D9E8EF#);
      P.Changed        := (if Dark then 16#F59E0B# else 16#D97706#);
      P.Changed_Fill   := (if Dark then 16#3D2E14# else 16#FEF3C7#);
      P.Danger         := (if Dark then 16#FBBF24# else 16#B45309#);
      P.Good           := To_RGB24 (Colors.good);
      P.Type_Name      := (if Dark then 16#5EEAD4# else 16#1D6F7D#);
      P.Kind_Enum      := To_RGB24 (Colors.accent);
      P.Edge           := To_RGB24 (Colors.accent);
      return P;
   end Alloy_Tree_Palette;

   ----------------------------------------------------------------------------
   --  Tab 1: CuBit.UI.Tree_Tables.Rows over Storage_Model Directory Breakdown
   ----------------------------------------------------------------------------
   function D_Total (Mdl : SM.Storage_State) return TT.Item_Count is (TT.Item_Count (Mdl.Dir_Total));
   function D_Depth (Mdl : SM.Storage_State; Idx : TT.Item_Index) return Natural is
     (if Idx <= Mdl.Dir_Total then Mdl.Dirs (Idx).Depth else 0);
   function D_Expable (Mdl : SM.Storage_State; Idx : TT.Item_Index) return Boolean is
     (Idx <= Mdl.Dir_Total and then Mdl.Dirs (Idx).Expandable);
   function D_Exped (Mdl : SM.Storage_State; Idx : TT.Item_Index) return Boolean is
     (Idx <= Mdl.Dir_Total and then Mdl.Dirs (Idx).Expanded);
   function D_Pager (Mdl : SM.Storage_State; Idx : TT.Item_Index) return Boolean is
      pragma Unreferenced (Mdl, Idx);
   begin
      return False;
   end D_Pager;

   function D_Cell (Mdl : SM.Storage_State; Idx : TT.Item_Index; Col : TT.Column_Index) return String is
   begin
      if Idx > Mdl.Dir_Total then
         return "";
      end if;
      declare
         D    : SM.Dir_Node renames Mdl.Dirs (Idx);
         Used : constant Natural := Natural'Max (1, SM.Total_Used_MB (Mdl));
      begin
         case Col is
            when 1 => return SM.Dir_Label (D);
            when 2 => return SM.Format_MB_GB (D.Size_MB);
            when 3 => return SM.Format_Share_Pct (D.Size_MB, Used);
            when 4 => return SM.Format_Count (D.Items);
         end case;
      end;
   end D_Cell;

   function D_Note (Mdl : SM.Storage_State; Idx : TT.Item_Index; Col : TT.Column_Index) return String is
      pragma Unreferenced (Mdl, Idx, Col);
   begin
      return "";
   end D_Note;

   function D_Tone (Mdl : SM.Storage_State; Idx : TT.Item_Index; Col : TT.Column_Index) return TT.Tone is
   begin
      if Idx > Mdl.Dir_Total then
         return TT.Normal;
      end if;
      if Mdl.Dirs (Idx).Category = SM.Cat_Reclaimable and then Mdl.Dirs (Idx).Size_MB > 0 then
         return TT.Danger;
      elsif Col = 1 then
         return TT.Normal;
      else
         return TT.Muted_Tone;
      end if;
   end D_Tone;

   function D_Square (Mdl : SM.Storage_State; Idx : TT.Item_Index; Has_Square : out Boolean) return UI.Color is
   begin
      Has_Square := True;
      if Idx > Mdl.Dir_Total then
         Has_Square := False;
         return 0;
      end if;
      return (case Mdl.Dirs (Idx).Category is
                 when SM.Cat_Storehouse  => 16#1D6F7D#,
                 when SM.Cat_Snapshots   => 16#D97706#,
                 when SM.Cat_User_Zone   => 16#2B6CB0#,
                 when SM.Cat_Apps_Cache  => 16#7C3AED#,
                 when SM.Cat_Reclaimable => 16#EA580C#);
   end D_Square;

   function D_Marked (Mdl : SM.Storage_State; Idx : TT.Item_Index) return Boolean is
     (Idx <= Mdl.Dir_Total and then Mdl.Dirs (Idx).Category = SM.Cat_Reclaimable
      and then Mdl.Dirs (Idx).Size_MB > 0);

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

   procedure Load_Icons (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_Act (Slot : Action_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Action_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Action_Icons (Slot));
            end if;
         end if;
      end Load_Act;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Hero_Icons (Slot));
            end if;
         end if;
      end Load_Hero;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_Act  (Icon_Scan,       "sync");
      Load_Act  (Icon_Snapshot,   "snapshot");
      Load_Act  (Icon_Clean,      "sweep");
      Load_Act  (Icon_Verify,     "integrity");
      Load_Act  (Icon_Rollback,   "rollback");
      Load_Act  (Icon_Export,     "archive");
      Load_Act  (Icon_Compare,    "branch");
      Load_Act  (Icon_Pin,        "pin");
      Load_Act  (Icon_Star_On,    "star-on");
      Load_Act  (Icon_Star_Off,   "star-off");

      Load_Hero (Hero_Volume,     "nvme");
      Load_Hero (Hero_Block,      "block-store");
      Load_Hero (Hero_Snapshot,   "snapshot");
      Load_Hero (Hero_Package,    "package");
      Load_Hero (Hero_Executable, "executable");
      Load_Hero (Hero_Library,    "shared-lib");
      Load_Hero (Hero_Toolchain,  "build");
      Load_Hero (Hero_Warning,    "warning");
      Load_Hero (Hero_Rollback,   "rollback");
   end Load_Icons;

   procedure Initialize (V : in out View_State) is
      Acc : Boolean := False;
   begin
      SM.Initialize (V.Model);
      Combo.Set_Selection (V.Vol_Combo, Vol_Model, 1);
      LE.Initialize (V.Filter_Edit, "", Acc);
      pragma Unreferenced (Acc);
      V.Filter_Focus := False;
      V.Disk_Sized := False;
      V.Disk_Scroll := 0;
      V.Snap_Sized := False;
      V.Snap_Mono_Scroll := 0;
      V.Snap_Mono_Max := 0;
      V.Store_Sized := False;
      V.Store_Scroll := 0;
      V.Snap_Hover := 0;
      V.Pkg_Hover := 0;
      V.Active_Modal := Modal_None;
      V.Pending_Switch := 1;
      V.Show_Notice := False;
      V.Now_Ms := 0;
      Tips_Pk.Clear (V.Tips);

      Load_Icons (V);

      V.Dir_Tree := (others => <>);
      V.Dir_Tree.Columns := 4;
      V.Dir_Tree.Starts := [0, 58, 74, 87];
      V.Dir_Tree.Marked_Column := 2;
      Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
      V.Dir_Tree.Selected := TT.Item_Index (V.Model.Selected_Dir);

      --  Tab 2 Snapshots table columns: # | Label | Origin | Pins | State
      V.Snap_Cols := (others => <>);
      V.Snap_Cols.Count := 5;
      V.Snap_Cols.Flexible := 2;
      V.Snap_Cols.Cell_Padding := 5;
      V.Snap_Cols.Width (1) := 34;
      V.Snap_Cols.Width (2) := 285;
      V.Snap_Cols.Width (3) := 64;
      V.Snap_Cols.Width (4) := 48;
      V.Snap_Cols.Width (5) := 74;
      V.Snap_Cols.Minimum (1) := 30;
      V.Snap_Cols.Minimum (2) := 140;
      V.Snap_Cols.Minimum (3) := 62;
      V.Snap_Cols.Minimum (4) := 46;
      V.Snap_Cols.Minimum (5) := 72;

      --  Tab 3 Storehouse packages table columns: Component | Profile | Digest | Size | State
      V.Pkg_Cols := (others => <>);
      V.Pkg_Cols.Count := 5;
      V.Pkg_Cols.Flexible := 1;
      V.Pkg_Cols.Cell_Padding := 5;
      V.Pkg_Cols.Width (1) := 152;
      V.Pkg_Cols.Width (2) := 90;
      V.Pkg_Cols.Width (3) := 108;
      V.Pkg_Cols.Width (4) := 66;
      V.Pkg_Cols.Width (5) := 118;
      V.Pkg_Cols.Minimum (1) := 120;
      V.Pkg_Cols.Minimum (2) := 88;
      V.Pkg_Cols.Minimum (3) := 104;
      V.Pkg_Cols.Minimum (4) := 62;
      V.Pkg_Cols.Minimum (5) := 116;
   end Initialize;

   ----------------------------------------------------------------------------
   --  Stacked 3D Volume Allocation Bar + Wrapping Legend (Tab 1)
   ----------------------------------------------------------------------------
   function Allocation_Legend_Height (Mdl : SM.Storage_State; Avail_W : Natural) return Natural is
      S_MB : constant Natural := SM.Storehouse_Used_MB (Mdl);
      N_MB : constant Natural := SM.Snapshots_Used_MB (Mdl);
      U_MB : constant Natural := SM.User_Zone_Used_MB (Mdl);
      A_MB : constant Natural := SM.Apps_Cache_Used_MB (Mdl);
      F_MB : constant Natural := SM.Free_MB (Mdl);
      Rows : Natural := 1;
      LX   : Natural := 0;

      procedure Measure_Item (Txt : String) is
         W : constant Natural := 16 + UI.UI_Text_Width (Txt) + 18;
      begin
         if LX > 0 and then LX + W > Avail_W then
            Rows := Rows + 1;
            LX := W;
         else
            LX := LX + W;
         end if;
      end Measure_Item;
   begin
      Measure_Item ("Storehouse (" & SM.Format_MB_GB (S_MB) & ")");
      Measure_Item ("Snapshots (" & SM.Format_MB_GB (N_MB) & ")");
      Measure_Item ("@home (" & SM.Format_MB_GB (U_MB) & ")");
      Measure_Item ("Apps & Cache (" & SM.Format_MB_GB (A_MB) & ")");
      Measure_Item ("Free (" & SM.Format_MB_GB (F_MB) & ")");
      return 28 + 8 + Rows * (UI.UI_Text_Height + 4);
   end Allocation_Legend_Height;

   procedure Draw_Allocation_Bar (C : UI.Canvas; R : UI.Rect; Mdl : SM.Storage_State; Colors : UI.Theme) is
      Dark  : constant Boolean := UI.Is_Dark_Theme (Colors);
      Tot   : constant Natural := Natural'Max (1, Mdl.Total_MB);
      Bar_R : constant UI.Rect := (R.x, R.y, R.w, 28);
      In_X  : constant Natural := Bar_R.x + 2;
      In_Y  : constant Natural := Bar_R.y + 2;
      In_W  : constant Natural := (if Bar_R.w > 4 then Bar_R.w - 4 else 1);
      In_H  : constant Natural := 24;

      S_MB  : constant Natural := SM.Storehouse_Used_MB (Mdl);
      N_MB  : constant Natural := SM.Snapshots_Used_MB (Mdl);
      U_MB  : constant Natural := SM.User_Zone_Used_MB (Mdl);
      A_MB  : constant Natural := SM.Apps_Cache_Used_MB (Mdl);
      F_MB  : constant Natural := SM.Free_MB (Mdl);

      W_S   : constant Natural :=
        Natural ((Interfaces.Unsigned_64 (S_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      W_N   : constant Natural :=
        Natural ((Interfaces.Unsigned_64 (N_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      W_U   : constant Natural :=
        Natural ((Interfaces.Unsigned_64 (U_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      W_A   : constant Natural :=
        Natural ((Interfaces.Unsigned_64 (A_MB) * Interfaces.Unsigned_64 (In_W)) / Interfaces.Unsigned_64 (Tot));
      Used_W : constant Natural := Natural'Min (In_W, W_S + W_N + W_U + W_A);
      W_F   : constant Natural := In_W - Used_W;

      Free_Top : constant UI.Color := (if Dark then UI.Color (16#FF33_3B45#) else UI.Color (16#FFE4_EAEF#));
      Free_Bot : constant UI.Color := (if Dark then UI.Color (16#FF27_2E37#) else UI.Color (16#FFD4_DCE4#));

      X : Natural := In_X;
      procedure Seg (W : Natural; Top_Col, Bot_Col : UI.Color; Label : String; Light_Text : Boolean) is
      begin
         if W = 0 then
            return;
         end if;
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
      if UI.Is_Empty (R) then
         return;
      end if;
      UI.Draw_Sunken_Box (C, Bar_R, Colors.panel, Colors);
      Seg (W_S, UI.Color (16#FF27_8798#), UI.Color (16#FF1B_6876#), SM.Format_MB_GB (S_MB), True);
      Seg (W_N, UI.Color (16#FFEA_8C25#), UI.Color (16#FFD0_7212#), SM.Format_MB_GB (N_MB), True);
      Seg (W_U, UI.Color (16#FF3B_82C8#), UI.Color (16#FF28_66A8#), SM.Format_MB_GB (U_MB), True);
      Seg (W_A, UI.Color (16#FF8E_54E9#), UI.Color (16#FF74_38CE#), SM.Format_MB_GB (A_MB), True);
      Seg (W_F, Free_Top, Free_Bot, SM.Format_MB_GB (F_MB) & " Free", False);

      --  Wrapping color-swatch legend beneath bar
      declare
         LY : Natural := Bar_R.y + Bar_R.h + 8;
         LX : Natural := R.x + 2;
         Step_Y : constant Natural := UI.UI_Text_Height + 4;
         procedure Item (Col : UI.Color; Txt : String) is
            TW : constant Natural := UI.UI_Text_Width (Txt);
            IW : constant Natural := 16 + TW + 18;
         begin
            if LX > R.x + 2 and then LX + IW > R.x + R.w then
               LX := R.x + 2;
               LY := LY + Step_Y;
            end if;
            if LY + UI.UI_Text_Height <= R.y + R.h + 2 then
               UI.Fill_Rect (C, (LX, LY + 2, 11, 11), Col);
               UI.Stroke_Rect (C, (LX, LY + 2, 11, 11), Colors.edge, Colors.highlight);
               UI.Draw_UI_Text_Transparent (C, LX + 16, LY, Txt, Colors.text);
            end if;
            LX := LX + IW;
         end Item;
      begin
         Item (UI.Color (16#FF1D_6F7D#), "Storehouse (" & SM.Format_MB_GB (S_MB) & ")");
         Item (UI.Color (16#FFD9_7706#), "Snapshots (" & SM.Format_MB_GB (N_MB) & ")");
         Item (UI.Color (16#FF2B_6CB0#), "@home (" & SM.Format_MB_GB (U_MB) & ")");
         Item (UI.Color (16#FF7C_3AED#), "Apps & Cache (" & SM.Format_MB_GB (A_MB) & ")");
         Item (Free_Bot, "Free (" & SM.Format_MB_GB (F_MB) & ")");
      end;
   end Draw_Allocation_Bar;

   ----------------------------------------------------------------------------
   --  Scrollable Wrapping Color-Coded Monospace Viewer (Diff / Declarative CCL)
   ----------------------------------------------------------------------------
   procedure Draw_Monospace_Panel
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      R      : UI.Rect;
      Text   : String;
      Colors : UI.Theme)
   is
      Dark       : constant Boolean := UI.Is_Dark_Theme (Colors);
      Interior   : UI.Rect;
      Char_W     : constant Positive := Positive'Max (1, UI.Code_Text_Width ("M"));
      Line_Step  : constant Positive := UI.Code_Text_Height + 3;
      Result     : UI.Widget_Result;
      pragma Warnings (Off, Result);
   begin
      V.Snap_Mono_Area := R;
      if UI.Is_Empty (R) then
         return;
      end if;
      UI.Draw_Table_Viewport (C, R, Colors);
      Interior := UI.Table_Interior (R);
      if Interior.w < 24 or else Interior.h < 20 then
         return;
      end if;

      declare
         Text_W_Base : constant Natural := (if Interior.w > 16 then Interior.w - 16 else 1);
         Text_H_Base : constant Natural := (if Interior.h > 12 then Interior.h - 12 else 1);
         Lines       : constant Positive := Positive'Max (1, Text_H_Base / Line_Step);
         Line_Start  : array (1 .. 512) of Positive := [others => 1];
         Line_End    : array (1 .. 512) of Natural := [others => 0];
         Line_Kind   : array (1 .. 512) of Character := [others => ' '];
         Count       : Natural := 0;
         Columns     : Positive;
         Need_SB     : Boolean;
         Text_Area   : UI.Rect;

         procedure Reflow (Cols : Positive) is
            Pos : Positive := Text'First;
         begin
            Count := 0;
            while Pos <= Text'Last and then Count < Line_Start'Last loop
               declare
                  Eol     : Natural := Pos;
                  First_C : Character := ' ';
                  Cur     : Positive := Pos;
               begin
                  while Eol <= Text'Last and then Text (Eol) /= ASCII.LF loop
                     Eol := Eol + 1;
                  end loop;
                  for K in Pos .. Eol - 1 loop
                     if Text (K) /= ' ' then
                        First_C := Text (K);
                        exit;
                     end if;
                  end loop;

                  if Eol = Pos then
                     Count := Count + 1;
                     Line_Start (Count) := Pos;
                     Line_End (Count) := 0;
                     Line_Kind (Count) := ' ';
                  else
                     while Cur < Eol and then Count < Line_Start'Last loop
                        declare
                           Chunk_End : constant Natural := Natural'Min (Eol - 1, Cur + Cols - 1);
                        begin
                           Count := Count + 1;
                           Line_Start (Count) := Cur;
                           Line_End (Count) := Chunk_End;
                           Line_Kind (Count) := First_C;
                           Cur := Chunk_End + 1;
                        end;
                     end loop;
                  end if;
                  exit when Eol > Text'Last;
                  Pos := Eol + 1;
               end;
            end loop;
         end Reflow;

         function Line_Ink (Kind : Character) return UI.Color is
         begin
            if Kind = '+' then
               return (if Dark then UI.Color (16#FF4A_DE80#) else UI.Color (16#FF15_803D#));
            elsif Kind = '-' then
               return (if Dark then UI.Color (16#FFF8_7171#) else UI.Color (16#FFB9_1C1C#));
            elsif Kind = '~' then
               return (if Dark then UI.Color (16#FFFB_BF24#) else UI.Color (16#FFB4_5309#));
            elsif Kind = '#' or else Kind = ';' then
               return Colors.muted;
            else
               return Colors.text;
            end if;
         end Line_Ink;
      begin
         Columns := Positive'Max (1, Text_W_Base / Char_W);
         Reflow (Columns);
         Need_SB := Count > Lines;
         if Need_SB and then Interior.w > 32 then
            Columns := Positive'Max (1, (Interior.w - 32) / Char_W);
            Reflow (Columns);
            Text_Area := (Interior.x + 8, Interior.y + 6, Interior.w - 30, Text_H_Base);
         else
            Text_Area := (Interior.x + 8, Interior.y + 6, Text_W_Base, Text_H_Base);
         end if;

         V.Snap_Mono_Max := (if Count > Lines then Count - Lines else 0);
         V.Snap_Mono_Scroll := Natural'Min (V.Snap_Mono_Scroll, V.Snap_Mono_Max);
         if V.Snap_Mono_Max > 0 then
            Widgets.Vertical_Scrollbar
              (C, UI_St, Map, ID_SNAP_SCROLL,
               (Interior.x + Interior.w - 14, Interior.y, 14, Interior.h),
               R, Colors, 0, Count - 1, V.Snap_Mono_Scroll, Result, Lines,
               retainedInput => True, wheelArea => R);
         end if;
         V.Snap_Mono_Scroll := Natural'Min (V.Snap_Mono_Scroll, V.Snap_Mono_Max);

         if Count = 0 then
            UI.Draw_UI_Text_Transparent
              (UI.With_Clip (C, Text_Area), Text_Area.x, Text_Area.y,
               "No differences between snapshots.", Colors.muted);
         else
            for Row in 1 .. Natural'Min (Lines, Count - V.Snap_Mono_Scroll) loop
               declare
                  N : constant Positive := Row + V.Snap_Mono_Scroll;
               begin
                  if Line_End (N) >= Line_Start (N) then
                     UI.Draw_Code_Text_Transparent
                       (UI.With_Clip (C, Text_Area), Text_Area.x,
                        Text_Area.y + (Row - 1) * Line_Step,
                        Text (Line_Start (N) .. Line_End (N)),
                        Line_Ink (Line_Kind (N)));
                  end if;
               end;
            end loop;
         end if;
      end;
   end Draw_Monospace_Panel;

   ----------------------------------------------------------------------------
   --  Destructive Confirmation Modals (CuBit.UI.Boxes.Begin_Modal)
   ----------------------------------------------------------------------------
   procedure Render_Confirm_Modal
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Full   : UI.Rect;
      Colors : UI.Theme)
   is
      T      : B.Tree renames V.Modal_Tree;
      Mod_R  : UI.Rect;
      Extras : constant BR.Render_Extras :=
        (Icons            => Lookup_Icon'Access,
         Badges           => null,
         Tips             => V.Tips'Unchecked_Access,
         Dialog           => V.Help_Dialog'Unchecked_Access,
         Help_Art         => V.Help_Art'Unchecked_Access,
         Full_Bounds      => Full,
         Activate_Help_ID => Ctrls.NO_CONTROL,
            others => <>);
   begin
      --  Clear background controls so background never overlaps modal in Audit_Layout
      Ctrls.Clear (Map);
      B.Clear (T);

      if V.Active_Modal = Modal_Confirm_GC then
         declare
            Rec_MB : constant Natural := SM.Reclaimable_MB (V.Model);
            Rec_N  : constant Natural := SM.Reclaimable_Count (V.Model);
         begin
            B.Begin_Modal (T, "Clean Unused Space", Danger => True, Min_Width => 400);
               B.Begin_Row (T, Spacing => M.Space_M, Align => B.Align_Start, Width_Growth => B.Fill);
                  B.Add_Icon (T, Hero_Slot (Hero_Warning), Edge => 32);
                  B.Begin_Column (T, Spacing => M.Space_XS, Width_Growth => B.Fill);
                     B.Add_Wrapping_Label
                       (T,
                        "Permanently delete " & Trim_Nat (Rec_N)
                        & " unreferenced Storehouse objects to reclaim "
                        & SM.Format_MB_GB (Rec_MB) & "?",
                        B.Heading_Text);
                     B.Add_Wrapping_Label
                       (T,
                        "Active profile pins and starred snapshots are protected and will not be removed.",
                        B.Muted_Text);
                  B.End_Box (T);
               B.End_Box (T);
               B.Begin_Action_Bar (T);
                  BR.Add_Button (T, "Cancel", ID_MODAL_CANCEL, Shortcut => Keys."+" (Keys.Escape));
                  BR.Add_Button (T, "Clean " & SM.Format_MB_GB (Rec_MB), ID_MODAL_CONFIRM,
                                 Tone => B.Button_Danger);
               B.End_Box (T);
            B.End_Box (T);
         end;
      elsif V.Active_Modal = Modal_Confirm_Switch then
         declare
            Idx : constant SM.Snap_Index :=
              (if V.Pending_Switch <= V.Model.Snap_Total then V.Pending_Switch else V.Model.Active_Snap);
            S   : SS.Snapshot_Value renames V.Model.Snaps (Idx);
         begin
            B.Begin_Modal (T, "Switch Active Snapshot", Danger => True, Min_Width => 420);
               B.Begin_Row (T, Spacing => M.Space_M, Align => B.Align_Start, Width_Growth => B.Fill);
                  B.Add_Icon (T, Hero_Slot (Hero_Rollback), Edge => 32);
                  B.Begin_Column (T, Spacing => M.Space_XS, Width_Growth => B.Fill);
                     B.Add_Wrapping_Label
                       (T,
                        "Switch immediately to Snapshot #" & Trim_Nat (Natural (S.Number))
                        & " (" & SS.Label_Text (S) & ")?",
                        B.Heading_Text);
                     B.Add_Wrapping_Label
                       (T,
                        "Immediate switching disables the 60-second automatic rollback timer. "
                        & "Use Try-It (60s) to test safely before confirming.",
                        B.Muted_Text);
                  B.End_Box (T);
               B.End_Box (T);
               B.Begin_Action_Bar (T);
                  BR.Add_Button (T, "Cancel", ID_MODAL_CANCEL, Shortcut => Keys."+" (Keys.Escape));
                  BR.Add_Button (T, "Try-It (60s)", ID_MODAL_ALT);
                  BR.Add_Button (T, "Switch Now", ID_MODAL_CONFIRM, Tone => B.Button_Danger);
               B.End_Box (T);
            B.End_Box (T);
         end;
      end if;

      B.Arrange_Modal (T, Full, Mod_R);
      Current_View := V'Unchecked_Access;
      BR.Draw (C, UI_St, Map, T, Colors, Mod_R, Retained_Input => True, Extras => Extras);
      Current_View := null;
   end Render_Confirm_Modal;

   ----------------------------------------------------------------------------
   --  Execute Confirmed Modal Actions
   ----------------------------------------------------------------------------
   procedure Execute_GC (V : in out View_State; Action : out Host_Action) is
      Freed, Rem_N : Natural := 0;
   begin
      SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
      pragma Unreferenced (Freed, Rem_N);
      Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
      V.Show_Notice := True;
      V.Active_Modal := Modal_None;
      Action := Action_Usage_Changed;
   end Execute_GC;

   ----------------------------------------------------------------------------
   --  Main Render
   ----------------------------------------------------------------------------
   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Full   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Vol_Def    : constant Combo.Model := Vol_Model;
      Pop_Open   : constant Boolean := Combo.Is_Open (V.Vol_Combo);
      Modal_Open : constant Boolean := V.Active_Modal /= Modal_None or else MD.Is_Open (V.Help_Dialog);
      Tab_Idx    : constant Natural := SM.Active_Tab'Pos (V.Model.Tab);
      Combo_W    : constant Natural := Combo.Preferred_Width (Vol_Def, Min_Width => 220);
      Rec_MB     : constant Natural := SM.Reclaimable_MB (V.Model);
      Rec_N      : constant Natural := SM.Reclaimable_Count (V.Model);
      Ignored    : Boolean;
   begin
      Action := Action_None;
      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      --  Pull any retained drag / scroll positions from previous frame BEFORE clearing Map.
      Ignored := BR.Pull_Value (Map, ID_SPLIT_DISK, V.Disk_Split);
      Ignored := BR.Pull_Value (Map, ID_DISK_SCROLL, V.Disk_Scroll);
      Ignored := BR.Pull_Value (Map, ID_SPLIT_SNAP, V.Snap_Split);
      Ignored := BR.Pull_Value (Map, ID_SNAP_SCROLL, V.Snap_Mono_Scroll);
      Ignored := BR.Pull_Value (Map, ID_SPLIT_STORE, V.Store_Split);
      Ignored := BR.Pull_Value (Map, ID_STORE_SCROLL, V.Store_Scroll);
      pragma Unreferenced (Ignored);

      Ctrls.Clear (Map);
      Tips_Pk.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      if Full.w < 640 or else Full.h < 360 then
         UI.Labels.Label
           (C, (16, 16, (if Full.w > 32 then Full.w - 32 else Full.w), M.Default_Label_Height),
            Colors, "Enlarge this window to manage storage.");
         return;
      end if;

      --  Ensure sensible default split positions relative to current width
      declare
         Inner_W : constant Natural := (if Full.w > 2 * M.Space_M then Full.w - 2 * M.Space_M else Full.w);
      begin
         if not V.Disk_Sized then
            V.Disk_Split := Natural'Max (515, (Inner_W * 61) / 100);
            V.Disk_Sized := True;
         end if;
         if not V.Snap_Sized then
            V.Snap_Split := Natural'Max (545, (Inner_W * 58) / 100);
            V.Snap_Sized := True;
         end if;
         if not V.Store_Sized then
            V.Store_Split := Natural'Max (545, (Inner_W * 61) / 100);
            V.Store_Sized := True;
         end if;
      end;

      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => M.Space_M, Spacing => M.Space_S);

         ----------------------------------------------------------------------
         --  1. Top Machined Alloy Toolbar
         ----------------------------------------------------------------------
         B.Begin_Toolbar (V.Layout);
            BR.Add_Icon_Button
              (V.Layout, "Scan Disk", ID_BTN_SCAN,
               Icon_Slot => Action_Slot (Icon_Scan),
               Icon_Size => 16,
               Shortcut  => Chord_Ctrl_R);
            BR.Add_Icon_Button
              (V.Layout, "Record Snapshot", ID_BTN_RECORD,
               Icon_Slot => Action_Slot (Icon_Snapshot),
               Icon_Size => 16,
               Shortcut  => Chord_Ctrl_S);
            B.Add_Glue (V.Layout);
            B.Add_Block
              (V.Layout, ID_VOL_SLOT,
               B.Fixed_Hint (Combo_W),
               B.Fixed_Hint (M.Control_Height));
            B.Add_Context_Help
              (V.Layout, ID_HELP_MAIN,
               Title => "Storage, Snapshots & Storehouse",
               Text  => "Inspect volume allocation, system snapshots, and content-addressed packages."
                        & ASCII.LF
                        & "CuBit separates immutable Storehouse packages (@system/storehouse) from "
                        & "personal data (@home) so system snapshots can roll back cleanly without "
                        & "touching your documents.");
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  2. View Switcher Row (IDs 15, 16, 17)
         ----------------------------------------------------------------------
         B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Segmented
              (V.Layout, "Disk Usage|System Snapshots|Storehouse",
               Selected_Index => Tab_Idx,
               First_Id       => ID_TABS_MAIN);
            B.Add_Glue (V.Layout);
            if V.Model.Try_Active and then V.Model.Tab /= SM.Tab_Snapshots then
               B.Add_Badge
                 (V.Layout,
                  "Try-It #" & Trim_Nat (Natural (V.Model.Snaps (V.Model.Active_Snap).Number))
                  & " (" & Trim_Nat (V.Model.Try_Remain_Sec) & "s)",
                  B.Badge_Danger);
            elsif V.Model.Temp_C >= 70 then
               B.Add_Badge (V.Layout, "High Temp (" & Trim_Nat (V.Model.Temp_C) & " C)", B.Badge_Danger);
            end if;
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  TAB 1: DISK USAGE
         ----------------------------------------------------------------------
         if V.Model.Tab = SM.Tab_Disk_Usage then
            declare
               Used_MB     : constant Natural := SM.Total_Used_MB (V.Model);
               Used_Pct    : constant Natural :=
                 Natural ((Interfaces.Unsigned_64 (Used_MB) * 100)
                          / Interfaces.Unsigned_64 (Natural'Max (1, V.Model.Total_MB)));
               Alloc_Title : constant String :=
                 "Volume Allocation - " & SM.Format_MB_GB (Used_MB) & " / "
                 & SM.Format_MB_GB (V.Model.Total_MB) & " Used (" & Trim_Nat (Used_Pct) & "%)";
               Alloc_W     : constant Natural :=
                 (if Full.w > 4 * M.Space_M + 8 then Full.w - 4 * M.Space_M - 8 else 320);
               Alloc_H     : constant Natural :=
                 Allocation_Legend_Height (V.Model, Alloc_W)
                 + (if V.Model.Scanning then UI.Busy_Bars.HEIGHT + 4 else 0);
               Act_S       : SS.Snapshot_Value renames V.Model.Snaps (V.Model.Active_Snap);
               Vol_Title   : constant String :=
                 (if V.Model.Volume_Idx = 1 then "NVMe0 - @system & @home"
                  else "NVMe1 - Media Scratch");
               Vol_Sub     : constant String :=
                 (if V.Model.Volume_Idx = 1 then "CuBit UFS · NVMe0n1 · "
                  else "CuBit UFS · NVMe1n1 · ")
                 & Trim_Nat (V.Model.Temp_C) & " C";
               Sel_Reclaim : constant Boolean :=
                 V.Model.Selected_Dir <= V.Model.Dir_Total
                 and then V.Model.Dirs (V.Model.Selected_Dir).Category = SM.Cat_Reclaimable
                 and then V.Model.Dirs (V.Model.Selected_Dir).Size_MB > 0;
               Disk_Pos    : constant Natural :=
                 Natural'Min (V.Disk_Split, Natural'Max (515, Full.w * 63 / 100));
            begin
               B.Begin_Section (V.Layout, Alloc_Title, Padding => M.Space_S, Spacing => M.Space_XS);
                  B.Add_Block
                    (V.Layout, ID_ALLOC_BAR,
                     B.Expand_Hint (Minimum => 240),
                     B.Fixed_Hint (Alloc_H));
               B.End_Box (V.Layout);

               B.Begin_Split
                 (V.Layout, ID_SPLIT_DISK,
                  Position     => Disk_Pos,
                  Min_First    => 360,
                  Min_Second   => 290,
                  Divider_Size => 7);
                  B.Begin_Section (V.Layout, "Directory Breakdown", Padding => M.Space_S, Height_Growth => B.Fill);
                     B.Add_Block
                       (V.Layout, ID_DIR_SURF,
                        B.Expand_Hint (Minimum => 260),
                        B.Expand_Hint (Minimum => 120),
                        Scrolls => True);
                  B.End_Box (V.Layout);

                  B.Begin_Section (V.Layout, "Volume Inspector", Padding => M.Space_S, Height_Growth => B.Fill);
                     B.Begin_Scroll
                       (V.Layout, ID_DISK_SCROLL,
                        Scroll_Y   => V.Disk_Scroll,
                        Min_Height => 120,
                        Padding    => M.Space_XS,
                        Spacing    => M.Space_S);
                        --  Hero Header with 32px CuBit Isometric icon
                        B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                           B.Add_Icon
                             (V.Layout,
                              Hero_Slot ((if Sel_Reclaim then Hero_Warning else Hero_Volume)),
                              Edge => 32);
                           B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                              B.Add_Wrapping_Label (V.Layout, Vol_Title, B.Heading_Text);
                              B.Add_Label (V.Layout, Vol_Sub, B.Muted_Text, Fill => True);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Add_Separator (V.Layout);

                        --  Aligned Precision Form
                        B.Begin_Form (V.Layout, Label_Gap => M.Space_M);
                           B.Begin_Form_Row (V.Layout, "Snapshot", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout, "Snapshot #" & Trim_Nat (Natural (Act_S.Number)), B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Packages", Label_Style => B.Muted_Text);
                              B.Add_Wrapping_Label
                                (V.Layout, Trim_Nat (SM.Pinned_Pkg_Count (V.Model)) & " verified", B.Body_Text);
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Reclaim", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout,
                                 (if Rec_MB > 0
                                  then SM.Format_MB_GB (Rec_MB) & " (" & Trim_Nat (Rec_N) & " unused)"
                                  else "0 MB"),
                                 (if Rec_MB > 0 then B.Body_Text else B.Muted_Text));
                              B.Add_Context_Help
                                (V.Layout, ID_HELP_GC,
                                 Title => "Reclaimable Space",
                                 Text  => "Unused Storehouse packages no longer referenced by any active profile or starred snapshot."
                                          & ASCII.LF
                                          & "Cleaning unused space permanently deletes unreferenced build objects while leaving active pins and starred snapshots intact.");
                           B.End_Box (V.Layout);

                           B.Begin_Form_Row (V.Layout, "Vault", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, "AES-256-GCM", B.Body_Text);
                              B.Add_Context_Help
                                (V.Layout, ID_HELP_VAULT,
                                 Title => "Volume & Vault Encryption",
                                 Text  => "Secrets and personal credentials are encrypted at rest with FIPS-approved AES-256-GCM."
                                          & ASCII.LF
                                          & "Declarative system exports always omit encrypted vault keys and machine-local config databases.");
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Add_Separator (V.Layout);

                        --  Wrapping Maintenance Actions
                        B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_S);
                           BR.Add_Icon_Button
                             (V.Layout,
                              (if Rec_MB > 0 then "Clean " & SM.Format_MB_GB (Rec_MB) else "Clean Space"),
                              ID_BTN_Q_GC,
                              Icon_Slot => Action_Slot (Icon_Clean),
                              Icon_Size => 16,
                              Tone      => (if Rec_MB > 0 then B.Button_Danger else B.Button_Normal),
                              Enabled   => Rec_MB > 0);
                           BR.Add_Icon_Button
                             (V.Layout, "Compare", ID_BTN_Q_DIFF,
                              Icon_Slot => Action_Slot (Icon_Compare),
                              Icon_Size => 16);
                           BR.Add_Icon_Button
                             (V.Layout, "Export Config", ID_BTN_Q_EXPORT,
                              Icon_Slot => Action_Slot (Icon_Export),
                              Icon_Size => 16);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end;

         ----------------------------------------------------------------------
         --  TAB 2: SYSTEM SNAPSHOTS
         ----------------------------------------------------------------------
         elsif V.Model.Tab = SM.Tab_Snapshots then
            declare
               Sel_Idx    : constant SM.Snap_Index :=
                 (if V.Model.Selected_Snap <= V.Model.Snap_Total then V.Model.Selected_Snap else 1);
               Sel_Snap   : SS.Snapshot_Value renames V.Model.Snaps (Sel_Idx);
               Is_Active  : constant Boolean := Sel_Idx = V.Model.Active_Snap;
               Snap_Sub   : constant String :=
                 "Snapshot #" & Trim_Nat (Natural (Sel_Snap.Number))
                 & " · " & SS.Origin_Label (Sel_Snap.Origin)
                 & " · " & Trim_Nat (Sel_Snap.Count) & " pins"
                 & (if Is_Active then " · Active" else "")
                 & (if Sel_Snap.Starred then " · Starred" else "");
               Snap_Pos   : constant Natural :=
                 Natural'Min (V.Snap_Split, Natural'Max (545, Full.w * 63 / 100));
            begin
               --  Try-It Auto-Revert Countdown Banner (strictly when active)
               if V.Model.Try_Active then
                  B.Begin_Panel (V.Layout, Padding => M.Space_S, Spacing => M.Space_S);
                     B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
                        B.Add_Icon (V.Layout, Hero_Slot (Hero_Warning), Edge => 20);
                        B.Add_Badge (V.Layout, "Try-It Active", B.Badge_Danger);
                        B.Add_Label
                          (V.Layout,
                           "Snapshot #" & Trim_Nat (Natural (V.Model.Snaps (V.Model.Active_Snap).Number))
                           & " auto-reverts in " & Trim_Nat (V.Model.Try_Remain_Sec) & "s unless confirmed.",
                           B.Heading_Text);
                        BR.Add_Button (V.Layout, "Keep Permanently", ID_BTN_TRY_KEEP, Tone => B.Button_Accent);
                        BR.Add_Button (V.Layout, "Revert Now", ID_BTN_TRY_REV, Tone => B.Button_Danger);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               end if;

               B.Begin_Split
                 (V.Layout, ID_SPLIT_SNAP,
                  Position     => Snap_Pos,
                  Min_First    => 360,
                  Min_Second   => 276,
                  Divider_Size => 7);
                  B.Begin_Section (V.Layout, "Snapshots", Padding => M.Space_S, Spacing => M.Space_S,
                                   Height_Growth => B.Fill);
                     B.Add_Block
                       (V.Layout, ID_SNAP_SURF,
                        B.Expand_Hint (Minimum => 280),
                        B.Expand_Hint (Minimum => 120),
                        Scrolls => True);
                     B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
                        BR.Add_Icon_Button
                          (V.Layout, "Record", ID_BTN_S_REC,
                           Icon_Slot => Action_Slot (Icon_Snapshot),
                           Icon_Size => 16);
                        BR.Add_Icon_Button
                          (V.Layout, "Try-It (60s)", ID_BTN_S_TRY,
                           Icon_Slot => Action_Slot (Icon_Rollback),
                           Icon_Size => 16,
                           Enabled   => not Is_Active);
                        BR.Add_Icon_Button
                          (V.Layout, "Switch", ID_BTN_S_SWITCH,
                           Icon_Slot => Action_Slot (Icon_Scan),
                           Icon_Size => 16,
                           Enabled   => not Is_Active);
                        BR.Add_Icon_Button
                          (V.Layout, (if Sel_Snap.Starred then "Unstar" else "Star"), ID_BTN_S_STAR,
                           Icon_Slot => Action_Slot (if Sel_Snap.Starred then Icon_Star_On else Icon_Star_Off),
                           Icon_Size => 16);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);

                  B.Begin_Section (V.Layout, "Snapshot Inspector", Padding => M.Space_S, Spacing => M.Space_S,
                                   Height_Growth => B.Fill);
                     --  Hero Header with 32px snapshot icon
                     B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Hero_Slot (Hero_Snapshot), Edge => 32);
                        B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                           B.Add_Wrapping_Label (V.Layout, SS.Label_Text (Sel_Snap), B.Heading_Text);
                           B.Add_Wrapping_Label (V.Layout, Snap_Sub, B.Muted_Text);
                        B.End_Box (V.Layout);
                        B.Add_Context_Help
                          (V.Layout, ID_HELP_SNAPS,
                           Title => "System Snapshots & Try-It",
                           Text  => "Snapshots record pinned service digests and system settings."
                                    & ASCII.LF
                                    & "Try-It activates a snapshot for 60 seconds and automatically reverts unless you confirm. "
                                    & "Export Config produces a secret-free GitOps declaration excluding vault keys.");
                     B.End_Box (V.Layout);

                     B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Segmented
                          (V.Layout, "Changes|Export Config",
                           Selected_Index => (if V.Model.Snap_Detail = SM.Detail_Diff then 0 else 1),
                           First_Id       => ID_SNAP_MODE);
                     B.End_Box (V.Layout);

                     B.Add_Block
                       (V.Layout, ID_SNAP_MONO,
                        B.Expand_Hint (Minimum => 200),
                        B.Expand_Hint (Minimum => 100),
                        Scrolls => True);

                     B.Add_Wrapping_Label
                       (V.Layout,
                        (if V.Model.Snap_Detail = SM.Detail_Diff
                         then "Compares service digests, system settings, and vault state."
                         else "Secret-free GitOps export - personal settings and vault keys excluded."),
                        B.Muted_Text);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end;

         ----------------------------------------------------------------------
         --  TAB 3: STOREHOUSE & PACKAGES
         ----------------------------------------------------------------------
         else
            declare
               Filter_Txt : constant String := LE.Content (V.Filter_Edit);
               Has_Filter : constant Boolean := Filter_Txt'Length > 0;
               Store_Pos  : constant Natural :=
                 Natural'Min (V.Store_Split, Natural'Max (545, Full.w * 64 / 100));
            begin
               --  Wrapping Filter & Verification Row
               B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
                  B.Add_Segmented
                    (V.Layout, "All|system|desktop|user-apps",
                     Selected_Index => V.Model.Profile_Filter,
                     First_Id       => ID_PROF_SEG);
                  B.Add_Block
                    (V.Layout, ID_PKG_FILTER,
                     B.Fixed_Hint (196),
                     B.Fixed_Hint (M.Default_Input_Height));
                  if Has_Filter then
                     B.Add_Button (V.Layout, "Clear", ID_BTN_CLEAR_FLT);
                  end if;
                  BR.Add_Icon_Button
                    (V.Layout, "Verify Signatures", ID_BTN_VERIFY,
                     Icon_Slot => Action_Slot (Icon_Verify),
                     Icon_Size => 16);
                  B.Add_Context_Help
                    (V.Layout, ID_HELP_STORE,
                     Title => "Content-Addressed Storehouse",
                     Text  => "Every service, app, library, and toolchain is stored by its SHA-256 digest and verified with ECDSA-P384."
                              & ASCII.LF
                              & "Objects referenced by active profiles or starred snapshots are pinned; unreferenced objects can be reclaimed safely.");
               B.End_Box (V.Layout);

               B.Begin_Split
                 (V.Layout, ID_SPLIT_STORE,
                  Position     => Store_Pos,
                  Min_First    => 360,
                  Min_Second   => 276,
                  Divider_Size => 7);
                  B.Begin_Section (V.Layout, "Storehouse Objects", Padding => M.Space_S, Height_Growth => B.Fill);
                     B.Add_Block
                       (V.Layout, ID_PKG_SURF,
                        B.Expand_Hint (Minimum => 280),
                        B.Expand_Hint (Minimum => 120),
                        Scrolls => True);
                  B.End_Box (V.Layout);

                  B.Begin_Section (V.Layout, "Package Inspector", Padding => M.Space_S, Height_Growth => B.Fill);
                     B.Begin_Scroll
                       (V.Layout, ID_STORE_SCROLL,
                        Scroll_Y   => V.Store_Scroll,
                        Min_Height => 120,
                        Padding    => M.Space_XS,
                        Spacing    => M.Space_S);
                        if V.Model.Pkg_Total > 0 and then V.Model.Selected_Pkg <= V.Model.Pkg_Total then
                           declare
                              P     : SM.Storehouse_Pkg renames V.Model.Pkgs (V.Model.Selected_Pkg);
                              FullH : constant String := SS.Hex (P.Digest);
                              Hero  : constant Hero_Icon_Kind :=
                                (if not P.Signed_OK then Hero_Warning
                                 elsif P.Kind = SM.Kind_Service or else P.Kind = SM.Kind_App then Hero_Executable
                                 elsif P.Kind = SM.Kind_Library then Hero_Library
                                 elsif P.Kind = SM.Kind_Toolchain then Hero_Toolchain
                                 else Hero_Package);
                              Sub   : constant String :=
                                SM.Pkg_Kind_Label (P.Kind) & " · " & SM.Pkg_Profile (P)
                                & " (gen " & SP.Image (P.Generation) & ")";
                              Pin_Lbl : constant String :=
                                (if P.GC_State = SM.GC_Active_Pin then "Allow Cleanup"
                                 else "Pin to Profile");
                           begin
                              --  Hero Header with 32px package/executable icon (badge ONLY on exception)
                              B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Hero_Slot (Hero), Edge => 32);
                                 B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                                    B.Add_Wrapping_Label (V.Layout, SM.Pkg_Name (P), B.Heading_Text);
                                    if not P.Signed_OK then
                                       B.Add_Badge (V.Layout, "Unverified Signature", B.Badge_Danger);
                                    else
                                       B.Add_Label (V.Layout, Sub, B.Muted_Text, Fill => True);
                                    end if;
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              B.Add_Separator (V.Layout);

                              --  Aligned Precision Form (concise labels for clean split pane fit)
                              B.Begin_Form (V.Layout, Label_Gap => M.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Size", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label (V.Layout, SM.Format_MB_GB (P.Size_MB), B.Body_Text);
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "State", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label (V.Layout, SM.Pkg_GC_Label (P.GC_State), B.Body_Text);
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "Signing", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label
                                      (V.Layout,
                                       (if P.Signed_OK then "ECDSA-P384 · Local Builder CA"
                                        else "Signature check failed"),
                                       (if P.Signed_OK then B.Body_Text else B.Muted_Text));
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "Store", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label
                                      (V.Layout, "@system/storehouse", B.Code_Text);
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "SHA-256", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label
                                      (V.Layout,
                                       FullH (1 .. 16) & " " & FullH (17 .. 32) & " "
                                       & FullH (33 .. 48) & " " & FullH (49 .. 64),
                                       B.Code_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              B.Add_Separator (V.Layout);

                              B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_S);
                                 BR.Add_Icon_Button
                                   (V.Layout, Pin_Lbl, ID_BTN_PIN_TOG,
                                    Icon_Slot => Action_Slot (Icon_Pin),
                                    Icon_Size => 16);
                                 BR.Add_Icon_Button
                                   (V.Layout,
                                    (if Rec_MB > 0 then "Clean " & SM.Format_MB_GB (Rec_MB) else "Clean Space"),
                                    ID_BTN_GC_SIDE,
                                    Icon_Slot => Action_Slot (Icon_Clean),
                                    Icon_Size => 16,
                                    Tone      => (if Rec_MB > 0 then B.Button_Danger else B.Button_Normal),
                                    Enabled   => Rec_MB > 0);
                              B.End_Box (V.Layout);
                           end;
                        else
                           B.Add_Wrapping_Label (V.Layout, "No Storehouse packages installed.", B.Muted_Text);
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end;
         end if;

         ----------------------------------------------------------------------
         --  3. Quiet Bottom Status Bar
         ----------------------------------------------------------------------
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Full);

      --  Clamp scroll positions after arrange
      if V.Model.Tab = SM.Tab_Disk_Usage then
         BR.Clamp_Scroll (V.Layout, ID_DISK_SCROLL, V.Disk_Scroll);
      elsif V.Model.Tab = SM.Tab_Storehouse then
         BR.Clamp_Scroll (V.Layout, ID_STORE_SCROLL, V.Store_Scroll);
      end if;

      --  Draw layout tree via Boxes.Render
      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Full,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : UI.State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Open then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Damage, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Damage, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Handle immediate activations from Icon_Buttons and Segmented controls
      if not Modal_Open and then not Pop_Open then
         if BR.Activated (V.Layout, ID_BTN_SCAN) then
            SM.Start_Scan (V.Model);
            V.Show_Notice := True;
            Action := Action_Usage_Changed;
         end if;
         if BR.Activated (V.Layout, ID_BTN_RECORD) then
            SM.Record_Snapshot (V.Model, "Manual Snapshot");
            V.Show_Notice := True;
            Action := Action_Usage_Changed;
         end if;
         if BR.Activated (V.Layout, ID_TABS_MAIN) then
            declare
               New_Tab : constant Natural := BR.Value_Of (V.Layout, ID_TABS_MAIN);
            begin
               if New_Tab <= SM.Active_Tab'Pos (SM.Active_Tab'Last) then
                  V.Model.Tab := SM.Active_Tab'Val (New_Tab);
               end if;
            end;
         end if;

         if V.Model.Tab = SM.Tab_Disk_Usage then
            if BR.Activated (V.Layout, ID_BTN_Q_GC) and then Rec_MB > 0 then
               V.Active_Modal := Modal_Confirm_GC;
            elsif BR.Activated (V.Layout, ID_BTN_Q_DIFF) then
               V.Model.Tab := SM.Tab_Snapshots;
               V.Model.Snap_Detail := SM.Detail_Diff;
            elsif BR.Activated (V.Layout, ID_BTN_Q_EXPORT) then
               V.Model.Tab := SM.Tab_Snapshots;
               V.Model.Snap_Detail := SM.Detail_Declarative_CCL;
            end if;
         elsif V.Model.Tab = SM.Tab_Snapshots then
            if BR.Activated (V.Layout, ID_BTN_S_REC) then
               SM.Record_Snapshot (V.Model, "Manual Snapshot");
               V.Show_Notice := True;
               Action := Action_Usage_Changed;
            elsif BR.Activated (V.Layout, ID_BTN_S_TRY) then
               SM.Start_Try_It (V.Model, V.Model.Selected_Snap, 60);
               V.Show_Notice := False; -- Banner already shows Try-It countdown
               Action := Action_Usage_Changed;
            elsif BR.Activated (V.Layout, ID_BTN_S_SWITCH)
              and then V.Model.Selected_Snap /= V.Model.Active_Snap
            then
               V.Pending_Switch := V.Model.Selected_Snap;
               V.Active_Modal := Modal_Confirm_Switch;
            elsif BR.Activated (V.Layout, ID_BTN_S_STAR) then
               SM.Toggle_Star (V.Model, V.Model.Selected_Snap);
               V.Show_Notice := True;
               Action := Action_Usage_Changed;
            elsif BR.Activated (V.Layout, ID_SNAP_MODE) then
               V.Model.Snap_Detail :=
                 (if BR.Value_Of (V.Layout, ID_SNAP_MODE) = 0
                  then SM.Detail_Diff else SM.Detail_Declarative_CCL);
               V.Snap_Mono_Scroll := 0;
            end if;
         else
            if BR.Activated (V.Layout, ID_PROF_SEG) then
               SM.Set_Profile_Filter (V.Model, BR.Value_Of (V.Layout, ID_PROF_SEG));
            end if;
            if BR.Activated (V.Layout, ID_BTN_VERIFY) then
               declare
                  Ver_N : Natural;
               begin
                  SM.Verify_All_Signatures (V.Model, Ver_N);
                  pragma Unreferenced (Ver_N);
                  V.Show_Notice := True;
               end;
            elsif BR.Activated (V.Layout, ID_BTN_PIN_TOG) then
               SM.Toggle_Pkg_Pin (V.Model, V.Model.Selected_Pkg);
               Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
               V.Show_Notice := True;
               Action := Action_Usage_Changed;
            elsif BR.Activated (V.Layout, ID_BTN_GC_SIDE) and then Rec_MB > 0 then
               V.Active_Modal := Modal_Confirm_GC;
            end if;
         end if;
      end if;

      -------------------------------------------------------------------------
      --  4. Custom Blocks (Allocation Bar, Directory Tree, Tables, Monospace)
      -------------------------------------------------------------------------
      if V.Model.Tab = SM.Tab_Disk_Usage then
         declare
            Alloc_R : constant UI.Rect := B.Bounds (V.Layout, ID_ALLOC_BAR);
            Dir_R   : constant UI.Rect := B.Bounds (V.Layout, ID_DIR_SURF);
         begin
            Draw_Allocation_Bar (C, Alloc_R, V.Model, Colors);
            if V.Model.Scanning and then not UI.Is_Empty (Alloc_R)
              and then Alloc_R.h > UI.Busy_Bars.HEIGHT
            then
               UI.Busy_Bars.Draw
                 (C, (Alloc_R.x, Alloc_R.y + Alloc_R.h - UI.Busy_Bars.HEIGHT,
                      Alloc_R.w, UI.Busy_Bars.HEIGHT),
                  Colors, V.Now_Ms);
            end if;

            if not UI.Is_Empty (Dir_R) then
               Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
               if V.Model.Selected_Dir <= V.Model.Dir_Total then
                  V.Dir_Tree.Selected := TT.Item_Index (V.Model.Selected_Dir);
               end if;
               V.Dir_Area := (Dir_R.x + 1, Dir_R.y + 1,
                              (if Dir_R.w > 2 then Dir_R.w - 2 else 0),
                              (if Dir_R.h > 2 then Dir_R.h - 2 else 0));
               TT.Sync_Viewport (V.Dir_Tree, V.Dir_Area);
               UI.Fill_Rect (C, Dir_R, Colors.field);
               UI.Stroke_Rect (C, Dir_R, Colors.edge, Colors.highlight);
               Ctrls.Add_Surface (Map, ID_DIR_SURF, V.Dir_Area);
               Dir_Tree_Rows.Draw
                 (C, V.Dir_Area, V.Model, V.Dir_Tree, "Path|Size|Share|Items",
                  Focused => not Modal_Open, Colors => Alloy_Tree_Palette (Colors));
            end if;
         end;

      elsif V.Model.Tab = SM.Tab_Snapshots then
         declare
            Tbl_R   : constant UI.Rect := B.Bounds (V.Layout, ID_SNAP_SURF);
            Mono_R  : constant UI.Rect := B.Bounds (V.Layout, ID_SNAP_MONO);
            HeaderH : constant Natural := 24;
            Row_H   : constant Natural := 26;
            Right_F : constant Tables.Column_Flags := [4 => True, others => False];
            Dark    : constant Boolean := UI.Is_Dark_Theme (Colors);

            function Col_Title (Col : Tables.Column_Index) return String is
              (case Col is
                  when 1 => "#",
                  when 2 => "Label",
                  when 3 => "Origin",
                  when 4 => "Pins",
                  when others => "State");
            procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
         begin
            if not UI.Is_Empty (Tbl_R) then
               declare
                  H_Rect : constant UI.Rect := (Tbl_R.x, Tbl_R.y, Tbl_R.w, Natural'Min (HeaderH, Tbl_R.h));
                  R_Area : constant UI.Rect :=
                    (Tbl_R.x, Tbl_R.y + H_Rect.h, Tbl_R.w,
                     (if Tbl_R.h > H_Rect.h then Tbl_R.h - H_Rect.h else 0));
               begin
                  UI.Fill_Rect (C, Tbl_R, Colors.field);
                  UI.Stroke_Rect (C, Tbl_R, Colors.edge, Colors.highlight);
                  Draw_Hdr (C, UI_St, Map, ID_SNAP_COLS, H_Rect, Damage, Colors, V.Snap_Cols,
                            Right_Aligned => Right_F);
                  Ctrls.Add_Surface (Map, ID_SNAP_SURF, R_Area);

                  V.Snap_Hover := 0;
                  if not Modal_Open and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area)
                    and then UI_St.pointer.y >= R_Area.y
                  then
                     declare
                        Row_I : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
                     begin
                        if Row_I >= 1 and then Row_I <= V.Model.Snap_Total then
                           V.Snap_Hover := Row_I;
                           if not Pop_Open and then UI_St.pointer.pressed then
                              V.Model.Selected_Snap := SM.Snap_Index (V.Model.Snap_Total - Row_I + 1);
                              V.Snap_Mono_Scroll := 0;
                           end if;
                        end if;
                     end;
                  end if;

                  for Row in 1 .. V.Model.Snap_Total loop
                     exit when (Row - 1) * Row_H + Row_H > R_Area.h;
                     declare
                        Idx  : constant SM.Snap_Index := SM.Snap_Index (V.Model.Snap_Total - Row + 1);
                        S    : SS.Snapshot_Value renames V.Model.Snaps (Idx);
                        RBox : constant UI.Rect := (R_Area.x, R_Area.y + (Row - 1) * Row_H, R_Area.w, Row_H);
                        Sel  : constant Boolean := Idx = V.Model.Selected_Snap;
                        Is_A : constant Boolean := Idx = V.Model.Active_Snap;
                        St_S : constant String :=
                          (if Is_A and then S.Starred then "* Active"
                           elsif Is_A then "Active"
                           elsif S.Starred then "* Starred"
                           else "-");
                        Origin_S : constant String :=
                          (case S.Origin is
                              when SS.Image       => "Factory",
                              when SS.Local_Build => "Build",
                              when SS.Recorded    => "Manual",
                              when others         => SS.Origin_Label (S.Origin));
                        function Cell (Col : Tables.Column_Index) return String is
                          (case Col is
                              when 1 => "#" & Trim_Nat (Natural (S.Number)),
                              when 2 => SS.Label_Text (S),
                              when 3 => Origin_S,
                              when 4 => Trim_Nat (S.Count),
                              when others => St_S);
                        function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                          (if Sel then Default
                           elsif Col = 5 and then Is_A then
                             (if Dark then UI.Color (16#FF4A_DE80#) else UI.Color (16#FF15_803D#))
                           elsif Col = 5 and then S.Starred then
                             (if Dark then UI.Color (16#FFFB_BF24#) else UI.Color (16#FFB4_5309#))
                           elsif Col in 1 | 3 | 5 then Colors.muted
                           else Default);
                        procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                     begin
                        Draw_Row (C, RBox, Colors, V.Snap_Cols, Sel, Row = V.Snap_Hover,
                                  Right_Aligned => Right_F);
                     end;
                  end loop;
               end;
            end if;

            declare
               Body_Text : constant String :=
                 (if V.Model.Snap_Detail = SM.Detail_Diff
                  then SSD.Format_Diff (SM.Compute_Selected_Diff (V.Model))
                  else SM.Export_Selected_Declarative (V.Model));
            begin
               Draw_Monospace_Panel (V, C, UI_St, Map, Mono_R, Body_Text, Colors);
            end;
         end;

      else
         --  Tab 3 Filter text edit field + Storehouse package table
         declare
            FR         : constant UI.Rect := B.Bounds (V.Layout, ID_PKG_FILTER);
            Filter_Txt : constant String := LE.Content (V.Filter_Edit);
            Tbl_R      : constant UI.Rect := B.Bounds (V.Layout, ID_PKG_SURF);
            HeaderH    : constant Natural := 24;
            Row_H      : constant Natural := 26;
            Right_F    : constant Tables.Column_Flags := [4 => True, others => False];
            Dark       : constant Boolean := UI.Is_Dark_Theme (Colors);
            Vis_Map    : array (1 .. SM.MAX_PACKAGES) of SM.Pkg_Index := [others => 1];
            Vis_Cnt    : Natural := 0;

            function Col_Title (Col : Tables.Column_Index) return String is
              (case Col is
                  when 1 => "Component",
                  when 2 => "Profile",
                  when 3 => "Digest",
                  when 4 => "Size",
                  when others => "State");
            procedure Draw_Hdr is new Tables.Columns_Header (Col_Title);
         begin
            if not UI.Is_Empty (FR) then
               Ctrls.Add (Map, ID_PKG_FILTER, FR, Full, UI.Pointer_Text);
               Ctrls.Record_Semantic (Map, ID_PKG_FILTER, A11y.Role_Text_Field, FR, "Filter packages");
               UI.Draw_Text_Edit_Field
                 (C, FR, Colors, Filter_Txt,
                  LE.Cursor (V.Filter_Edit) - 1,
                  LE.Selection_First (V.Filter_Edit) - 1,
                  LE.Selection_Last (V.Filter_Edit) - 1,
                  focused     => V.Filter_Focus and then not Modal_Open,
                  hot         => False,
                  placeholder => "Filter packages...");
            end if;

            for Idx in 1 .. V.Model.Pkg_Total loop
               if SM.Pkg_Matches_Filter (V.Model, SM.Pkg_Index (Idx)) then
                  Vis_Cnt := Vis_Cnt + 1;
                  Vis_Map (Vis_Cnt) := SM.Pkg_Index (Idx);
               end if;
            end loop;

            if not UI.Is_Empty (Tbl_R) then
               declare
                  H_Rect : constant UI.Rect := (Tbl_R.x, Tbl_R.y, Tbl_R.w, Natural'Min (HeaderH, Tbl_R.h));
                  R_Area : constant UI.Rect :=
                    (Tbl_R.x, Tbl_R.y + H_Rect.h, Tbl_R.w,
                     (if Tbl_R.h > H_Rect.h then Tbl_R.h - H_Rect.h else 0));
               begin
                  UI.Fill_Rect (C, Tbl_R, Colors.field);
                  UI.Stroke_Rect (C, Tbl_R, Colors.edge, Colors.highlight);
                  Draw_Hdr (C, UI_St, Map, ID_PKG_COLS, H_Rect, Damage, Colors, V.Pkg_Cols,
                            Right_Aligned => Right_F);
                  Ctrls.Add_Surface (Map, ID_PKG_SURF, R_Area);

                  V.Pkg_Hover := 0;
                  if not Modal_Open and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, R_Area)
                    and then UI_St.pointer.y >= R_Area.y
                  then
                     declare
                        Row_I : constant Natural := ((UI_St.pointer.y - R_Area.y) / Row_H) + 1;
                     begin
                        if Row_I >= 1 and then Row_I <= Vis_Cnt then
                           V.Pkg_Hover := Row_I;
                           if not Pop_Open and then UI_St.pointer.pressed then
                              V.Model.Selected_Pkg := Vis_Map (Row_I);
                              V.Store_Scroll := 0;
                           end if;
                        end if;
                     end;
                  end if;

                  if Vis_Cnt = 0 then
                     UI.Draw_UI_Text_Transparent
                       (UI.With_Clip (C, R_Area), R_Area.x + 10, R_Area.y + 10,
                        "No packages match the current filter.", Colors.muted);
                  else
                     for Row in 1 .. Vis_Cnt loop
                        exit when (Row - 1) * Row_H + Row_H > R_Area.h;
                        declare
                           Idx  : constant SM.Pkg_Index := Vis_Map (Row);
                           P    : SM.Storehouse_Pkg renames V.Model.Pkgs (Idx);
                           RBox : constant UI.Rect := (R_Area.x, R_Area.y + (Row - 1) * Row_H, R_Area.w, Row_H);
                           Sel  : constant Boolean := Idx = V.Model.Selected_Pkg;
                           function Cell (Col : Tables.Column_Index) return String is
                             (case Col is
                                 when 1 => SM.Pkg_Name (P),
                                 when 2 => SM.Pkg_Profile (P),
                                 when 3 => SM.Short_Digest (P.Digest),
                                 when 4 => SM.Format_MB_GB (P.Size_MB),
                                 when others => SM.Pkg_GC_Label (P.GC_State));
                           function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                             (if Sel then Default
                              elsif Col = 5 and then P.GC_State = SM.GC_Unreferenced then
                                (if Dark then UI.Color (16#FFFB_BF24#) else UI.Color (16#FFB4_5309#))
                              elsif Col = 5 and then P.GC_State = SM.GC_Snapshot_Ref then
                                (if Dark then UI.Color (16#FF60_A5FA#) else UI.Color (16#FF1D_4ED8#))
                              elsif Col in 2 | 3 | 5 then Colors.muted
                              else Default);
                           procedure Draw_Row is new Tables.Draw_Columns_Row (Cell, Ink);
                        begin
                           Draw_Row (C, RBox, Colors, V.Pkg_Cols, Sel, Row = V.Pkg_Hover,
                                     Right_Aligned => Right_F);
                        end;
                     end loop;
                  end if;
               end;
            end if;
         end;
      end if;

      -------------------------------------------------------------------------
      --  5. Quiet Status Bar with Raised Shortcut Keycaps
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
         Lead : constant String :=
           (if V.Model.Scanning then "Scanning volume..."
            elsif V.Show_Notice then SM.Status_Str (V.Model)
            else "");
         Right : constant String :=
           (if V.Model.Volume_Idx = 1 then "NVMe0" else "NVMe1") & " · "
           & SM.Format_Share_Pct (SM.Total_Used_MB (V.Model), V.Model.Total_MB) & " used";
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Ctrl_R, "Scan");
         SL.Add_Hint (Line, Chord_Ctrl_S, "Snap");
         SL.Add_Hint (Line, Chord_1, "Disk");
         SL.Add_Hint (Line, Chord_2, "Snaps");
         SL.Add_Hint (Line, Chord_3, "Store");
         SL.Add_Hint (Line, Chord_G, "Clean");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, Right);
      end;

      -------------------------------------------------------------------------
      --  6. Top-Layer Overlays: Volume Combo, Confirmation Modal, Help / Tooltip
      -------------------------------------------------------------------------
      declare
         Vol_R : constant UI.Rect := B.Bounds (V.Layout, ID_VOL_SLOT);
      begin
         if not UI.Is_Empty (Vol_R) then
            Combo.Sync_Selection (V.Vol_Combo, Vol_Def, V.Model.Volume_Idx);
            Combo.Draw (C, Map, V.Vol_Combo, Vol_Def, ID_VOL_COMBO, Vol_R, Colors,
                        Focused => False, Enabled => not Modal_Open,
                        Tips => V.Tips'Unchecked_Access);
            if not Modal_Open then
               Ctrls.Record_Semantic (Map, ID_VOL_COMBO, A11y.Role_Button, Vol_R, "Storage volume");
            end if;
         end if;
      end;

      if V.Active_Modal /= Modal_None then
         Render_Confirm_Modal (V, C, UI_St, Map, Full, Colors);
      elsif MD.Is_Open (V.Help_Dialog) then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         Tips_Pk.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;
   end Render;

   ----------------------------------------------------------------------------
   --  Pointer Handling
   ----------------------------------------------------------------------------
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

      --  1. Contextual help dialog modal
      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, PAction, X, Y, Ans);
            pragma Unreferenced (Ans);
         end;
         Handled := True;
         return;
      end if;

      --  2. Confirmation modals (Clean Unused Space / Switch Snapshot)
      if V.Active_Modal /= Modal_None then
         if PAction = Ctrls.Pointer_Release and then Ctrls.Take_Activated (Map, Target) then
            if Target = ID_MODAL_CANCEL then
               V.Active_Modal := Modal_None;
               Handled := True;
            elsif Target = ID_MODAL_CONFIRM then
               if V.Active_Modal = Modal_Confirm_GC then
                  Execute_GC (V, Action);
               elsif V.Active_Modal = Modal_Confirm_Switch then
                  SM.Switch_Snapshot (V.Model, V.Pending_Switch);
                  V.Show_Notice := True;
                  V.Active_Modal := Modal_None;
                  Action := Action_Usage_Changed;
               end if;
               Handled := True;
            elsif Target = ID_MODAL_ALT and then V.Active_Modal = Modal_Confirm_Switch then
               SM.Start_Try_It (V.Model, V.Pending_Switch, 60);
               V.Show_Notice := False;
               V.Active_Modal := Modal_None;
               Action := Action_Usage_Changed;
               Handled := True;
            end if;
         end if;
         Handled := True;
         return;
      end if;

      --  3. Volume selector combo box
      if Combo.Is_Open (V.Vol_Combo) or else Combo.Is_Combo_Control (ID_VOL_COMBO, Target) then
         Combo.Handle_Pointer (V.Vol_Combo, Vol_Def, Map, ID_VOL_COMBO, Target, PAction, Chg, Hnd);
         if Chg then
            declare
               Sel : constant Natural := Combo.Selection (V.Vol_Combo);
            begin
               if Sel in 1 .. 2 then
                  SM.Select_Volume (V.Model, Sel);
                  Dir_Tree_Rows.Refresh (V.Dir_Tree, V.Model);
                  V.Disk_Scroll := 0;
                  V.Show_Notice := True;
                  Action := Action_Usage_Changed;
               end if;
            end;
         end if;
         Handled := Hnd;
         return;
      end if;

      --  4. Retained button activations on pointer release
      if PAction = Ctrls.Pointer_Release and then Ctrls.Take_Activated (Map, Target) then
         if Target = ID_BTN_TRY_KEEP then
            SM.Keep_Try_It (V.Model);
            V.Show_Notice := True;
            Action := Action_Usage_Changed;
            Handled := True;
            return;
         elsif Target = ID_BTN_TRY_REV then
            SM.Revert_Try_It (V.Model);
            V.Show_Notice := True;
            Action := Action_Usage_Changed;
            Handled := True;
            return;
         elsif Target = ID_BTN_CLEAR_FLT then
            declare
               Acc : Boolean := False;
            begin
               LE.Initialize (V.Filter_Edit, "", Acc);
               pragma Unreferenced (Acc);
               SM.Set_Pkg_Filter (V.Model, "");
               V.Filter_Focus := False;
            end;
            Handled := True;
            return;
         elsif Target in ID_HELP_MAIN | ID_HELP_GC | ID_HELP_VAULT | ID_HELP_SNAPS | ID_HELP_STORE then
            V.Activate_Help_ID := Target;
            Handled := True;
            return;
         end if;
      end if;

      --  4b. Tree table hover, scrollbar drag, and release.
      if PAction = Ctrls.Pointer_Move and then V.Model.Tab = SM.Tab_Disk_Usage
        and then V.Model.Dir_Total > 0
      then
         declare
            Tree_Chg : Boolean := False;
         begin
            Dir_Tree_Rows.Pointer_Move (V.Dir_Tree, V.Dir_Area, X, Y, Tree_Chg);
            if Tree_Chg then
               Handled := True;
            end if;
         end;
      elsif PAction = Ctrls.Pointer_Release then
         Dir_Tree_Rows.Pointer_Release (V.Dir_Tree);
      end if;

      --  5. Focus & Directory tree clicks on press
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
               Dir_Tree_Rows.Click (V.Dir_Tree, V.Model, V.Dir_Area, X, Y, W, Item, Now_Ms => V.Now_Ms);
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

   ----------------------------------------------------------------------------
   --  Keyboard & Text Handling
   ----------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      K    : constant Keys.Key := Key;
      Ctrl : constant Boolean := Mods (Keys.Ctrl);
      Tip_D : UI.Rect;
   begin
      Handled := False;
      Action := Action_None;
      Dismiss_Tooltip (V, Tip_D);
      pragma Unreferenced (Tip_D);

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => K, Modifiers => Mods), Ans);
            pragma Unreferenced (Ans);
         end;
         Handled := True;
         return;
      end if;

      if V.Active_Modal /= Modal_None then
         if K = Keys.Escape then
            V.Active_Modal := Modal_None;
            Handled := True;
         elsif K = Keys.Enter then
            --  Safe default on Enter: cancel unless explicitly clicked, or confirm only via button
            V.Active_Modal := Modal_None;
            Handled := True;
         end if;
         return;
      end if;

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) and then K = Keys.Q then
         Action := Action_Close;
         Handled := True;
         return;
      end if;

      if Ctrl then
         case K is
            when Keys.R =>
               SM.Start_Scan (V.Model);
               V.Show_Notice := True;
               Action := Action_Usage_Changed;
               Handled := True;
               return;
            when Keys.S =>
               SM.Record_Snapshot (V.Model, "Manual Snapshot");
               V.Show_Notice := True;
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
            if SM.Reclaimable_MB (V.Model) > 0 then
               V.Active_Modal := Modal_Confirm_GC;
               Handled := True;
            end if;
            return;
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
      if V.Filter_Focus and then V.Active_Modal = Modal_None and then not MD.Is_Open (V.Help_Dialog)
        and then Text'Length > 0
      then
         LE.Insert (V.Filter_Edit, Text, Mod_E);
         if Mod_E then
            SM.Set_Pkg_Filter (V.Model, LE.Content (V.Filter_Edit));
         end if;
         Handled := True;
      end if;
   end Handle_Text;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean)
   is
      Step : constant Natural := 3 * M.Default_Row_Height;
   begin
      Handled := False;
      if Is_Modal_Open (V) or else Delta_Y = 0 then
         return;
      end if;
      if V.Model.Tab = SM.Tab_Disk_Usage and then UI.Point_In_Rect (X, Y, V.Dir_Area)
        and then V.Model.Dir_Total > 0
      then
         Dir_Tree_Rows.Wheel (V.Dir_Tree, V.Dir_Area, Delta_Y, Handled);
      elsif V.Model.Tab = SM.Tab_Snapshots and then UI.Point_In_Rect (X, Y, V.Snap_Mono_Area) then
         if Delta_Y > 0 then
            V.Snap_Mono_Scroll := (if V.Snap_Mono_Scroll > 2 then V.Snap_Mono_Scroll - 2 else 0);
         else
            V.Snap_Mono_Scroll := Natural'Min (V.Snap_Mono_Max, V.Snap_Mono_Scroll + 2);
         end if;
         Handled := True;
      elsif V.Model.Tab = SM.Tab_Disk_Usage
        and then B.Scroll_Target (V.Layout, X, Y) = ID_DISK_SCROLL
      then
         if Delta_Y > 0 then
            V.Disk_Scroll := (if V.Disk_Scroll > Step then V.Disk_Scroll - Step else 0);
         else
            V.Disk_Scroll := V.Disk_Scroll + Step;
         end if;
         Handled := True;
      elsif V.Model.Tab = SM.Tab_Storehouse
        and then B.Scroll_Target (V.Layout, X, Y) = ID_STORE_SCROLL
      then
         if Delta_Y > 0 then
            V.Store_Scroll := (if V.Store_Scroll > Step then V.Store_Scroll - Step else 0);
         else
            V.Store_Scroll := V.Store_Scroll + Step;
         end if;
         Handled := True;
      end if;
   end Handle_Wheel;

   function Is_Modal_Open (V : View_State) return Boolean is
     (V.Active_Modal /= Modal_None or else MD.Is_Open (V.Help_Dialog));

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64 is
     (Tips_Pk.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      Tips_Pk.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect) is
   begin
      Tips_Pk.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Storage_View;
