------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view implementation for Archive Manager
--  (archives.app): CuBit.UI.Boxes layout, cached CuBit Isometric CVIF icons,
--  aligned Precision Form metadata, exception-only badges, contextual help,
--  and Light/Dark theme support.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Archive;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Busy_Bars;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Instrument;
with CuBit.UI.Status_Lines;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Tree_Tables.Rows;
with CuBit.UI_Metrics;

package body Archives_View is
   package UI       renames CuBit.UI;
   package BR       renames CuBit.UI.Boxes.Render;
   package Catalogs renames CuBit.UI.Icon_Catalogs;
   package Codec    renames CuBit.CVIF.Codec;
   package Ctrls    renames CuBit.UI.Controls;
   package Combo    renames CuBit.UI.Combo_Boxes;
   package Icons    renames CuBit.UI.Icons;
   package Menus    renames CuBit.UI.Menus;
   package MD       renames CuBit.UI.Message_Dialogs;
   package LE       renames Filter_Edits;
   package SL       renames CuBit.UI.Status_Lines;
   package Stock    renames CuBit.UI.Stock_Icons;
   package Tips_Pkg renames CuBit.UI.Tooltips;
   package TT       renames CuBit.UI.Tree_Tables;
   package Inst     renames CuBit.UI.Instrument;
   package Metrics  renames CuBit.UI_Metrics;
   package Keys     renames CuBit.Keys;
   package CA       renames CuBit.Archive;
   package AM       renames Archives_Model;

   use type Keys.Key;
   use type Interfaces.Unsigned_64;
   use type CA.Archive_Format;
   use type CA.Entry_Safety;
   use type AM.Work_Kind;
   use type TT.Wish;
   use type Ctrls.Pointer_Action;
   use type Codec.Decode_Status;
   use type MD.Answer;

   --  Disjoint Widget_Id / Control_ID allocations (Combo reserves 200..266, Menus 500..572).
   ID_BTN_OPEN         : constant Ctrls.Control_ID := 10;
   ID_BTN_NEW          : constant Ctrls.Control_ID := 11;
   ID_BTN_ADD          : constant Ctrls.Control_ID := 12;
   ID_BTN_EXTRACT      : constant Ctrls.Control_ID := 13;
   ID_BTN_TEST         : constant Ctrls.Control_ID := 14;
   ID_FILTER_EDIT      : constant Ctrls.Control_ID := 15;
   ID_BTN_CLEAR_FILTER : constant Ctrls.Control_ID := 16;
   ID_HELP_OVERVIEW    : constant Ctrls.Control_ID := 17;
   ID_HELP_SAFETY      : constant Ctrls.Control_ID := 18;
   ID_FMT_SLOT         : constant B.Widget_Id      := 19;

   ID_SPLIT_MAIN       : constant Ctrls.Control_ID := 20;
   ID_TREE_SURF        : constant Ctrls.Control_ID := 21;
   ID_TREE_AREA        : constant B.Widget_Id      := 22;
   ID_INSPECTOR_SCROLL : constant Ctrls.Control_ID := 23;
   ID_PREVIEW_AREA     : constant B.Widget_Id      := 24;
   ID_BUSY_BAR         : constant B.Widget_Id      := 25;
   ID_STATUS_BAR       : constant B.Widget_Id      := 26;

   ID_CHK_TRAVERSE     : constant Ctrls.Control_ID := 30;
   ID_CHK_SPECIALS     : constant Ctrls.Control_ID := 31;
   ID_CHK_CRC          : constant Ctrls.Control_ID := 32;

   ID_FMT_COMBO        : constant Combo.ID_Base    := 200; -- 200..266
   ID_MENU_BASE        : constant Menus.ID_Base    := 500; -- 500..572

   MENU_HEIGHT         : constant Positive := 24;
   CMD_OPEN            : constant Natural := 1;
   CMD_NEW             : constant Natural := 2;
   CMD_ADD             : constant Natural := 3;
   CMD_EXTRACT         : constant Natural := 4;
   CMD_TEST            : constant Natural := 5;
   CMD_CLOSE           : constant Natural := 6;

   M_FILE_TXT          : aliased constant String := "Archive";
   MI_OPEN_TXT         : aliased constant String := "Open Archive...";
   MI_NEW_TXT          : aliased constant String := "New Archive";
   MI_ADD_TXT          : aliased constant String := "Add Files...";
   MI_EXT_TXT          : aliased constant String := "Extract Safe Entries";
   MI_TEST_TXT         : aliased constant String := "Verify Integrity";
   MI_CLOSE_TXT        : aliased constant String := "Close";

   CHORD_OPEN          : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.O);
   CHORD_NEW           : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.N);
   CHORD_EXTRACT       : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.E);
   CHORD_CLOSE         : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_TEST          : constant Keys.Chord := Keys."+" (Keys.T);
   CHORD_SLASH         : constant Keys.Chord := Keys."+" (Keys.Slash);

   --  Cached CVIF icon slot mapping for Boxes.Render.
   Slot_Toolbar_Base   : constant Natural := 1;
   Slot_Hero_Base      : constant Natural := 10;
   Slot_Empty_Archive  : constant Natural := 30;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View      : View_Access := null;
   Compact_Tree_Mode : Boolean := False;
   Icon_Catalog      : Catalogs.Context (1);

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot < Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Toolbar_Icon_Kind :=
              Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot < Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last) + 1
      then
         declare
            K_Idx : constant Hero_Icon_Kind :=
              Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot = Slot_Empty_Archive then
         return Current_View.Empty_Icon'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

   function Build_Menu_Model return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 1;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'A');
      Mdl.Item_Count := 6;
      Mdl.Items (1) :=
        (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => CHORD_OPEN,
         Mnemonic => 'O', Command => CMD_OPEN, others => <>);
      Mdl.Items (2) :=
        (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW,
         Mnemonic => 'N', Command => CMD_NEW, others => <>);
      Mdl.Items (3) :=
        (Parent => 1, Caption => MI_ADD_TXT'Access, Mnemonic => 'A',
         Command => CMD_ADD, Separator => True, others => <>);
      Mdl.Items (4) :=
        (Parent => 1, Caption => MI_EXT_TXT'Access, Hint => CHORD_EXTRACT,
         Mnemonic => 'E', Command => CMD_EXTRACT, others => <>);
      Mdl.Items (5) :=
        (Parent => 1, Caption => MI_TEST_TXT'Access, Hint => CHORD_TEST,
         Mnemonic => 'V', Command => CMD_TEST, Separator => True, others => <>);
      Mdl.Items (6) :=
        (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE,
         Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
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

   function Tree_Cell
     (M : AM.Studio_Archive; I : TT.Item_Index; Col : TT.Column_Index) return String
   is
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
               if Compact_Tree_Mode then
                  if N.Safety = CA.Safe_OK then
                     return "";
                  else
                     return CA.Safety_Label (N.Safety);
                  end if;
               elsif N.Is_Dir and then N.Size_Bytes = 0 then
                  return "--";
               else
                  return AM.Format_Packed (N.Size_Bytes, N.Packed_Bytes);
               end if;
            when 4 =>
               --  Exceptions only: keep healthy rows quiet so alerts stand out.
               if N.Safety = CA.Safe_OK then
                  return "";
               else
                  return CA.Safety_Label (N.Safety);
               end if;
         end case;
      end;
   end Tree_Cell;

   function Tree_Cell_Note
     (M : AM.Studio_Archive; I : TT.Item_Index; Col : TT.Column_Index) return String
   is
      pragma Unreferenced (M, I, Col);
   begin
      return "";
   end Tree_Cell_Note;

   function Tree_Cell_Tone
     (M : AM.Studio_Archive; I : TT.Item_Index; Col : TT.Column_Index) return TT.Tone
   is
   begin
      if I > M.Node_Total then
         return TT.Normal;
      end if;
      declare
         N : AM.Tree_Node renames M.Nodes (I);
      begin
         if N.Safety /= CA.Safe_OK then
            return TT.Danger;
         elsif Col = 2 or else (Col = 3 and then not Compact_Tree_Mode) then
            return TT.Muted_Tone;
         else
            return TT.Normal;
         end if;
      end;
   end Tree_Cell_Tone;

   function Ends_With (S, Suffix : String) return Boolean is
     (S'Length >= Suffix'Length
      and then S (S'Last - Suffix'Length + 1 .. S'Last) = Suffix);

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
            return 16#DC2626#;
         elsif N.Is_Dir then
            return 16#D99B38#;
         elsif Ends_With (Lbl, ".adb") or else Ends_With (Lbl, ".ads")
           or else Ends_With (Lbl, ".ccl")
         then
            return 16#1D6F7D#;
         else
            return 16#64748B#;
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

   --  Build a Light- or Dark-aware Alloy Instrument palette from CuBit.UI.Theme.
   function To_RGB24 (Col : UI.Color) return Inst.Color is
      use type UI.Color;
   begin
      return Inst.Color (Col and 16#00FF_FFFF#);
   end To_RGB24;

   function Alloy_Tree_Palette (Colors : UI.Theme) return Inst.Palette is
      Dark : constant Boolean := UI.Is_Dark_Theme (Colors);
      P    : Inst.Palette := Inst.Instrument;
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
      P.Selection      :=
        (if Dark then To_RGB24 (UI.Blend (Colors.accent, Colors.field, 76))
         else 16#C8E3ED#);
      P.Selection_Text := To_RGB24 (Colors.text);
      P.Caller_Line    :=
        (if Dark then To_RGB24 (UI.Blend (Colors.accent, Colors.field, 44))
         else 16#D9E8EF#);
      P.Changed        := To_RGB24 (Colors.danger);
      P.Changed_Fill   :=
        (if Dark then To_RGB24 (UI.Blend (Colors.danger, Colors.field, 52))
         else 16#FEE2E2#);
      P.Danger         :=
        (if Dark then To_RGB24 (UI.Blend (Colors.danger, Colors.text, 196))
         else 16#B91C1C#);
      P.Good           := To_RGB24 (Colors.good);
      P.Type_Name      := To_RGB24 (Colors.muted);
      P.Kind_Enum      := To_RGB24 (Colors.accent);
      P.Edge           := To_RGB24 (Colors.accent);
      return P;
   end Alloy_Tree_Palette;

   function Format_To_Combo (F : CA.Archive_Format) return Positive is
     (case F is
         when CA.Fmt_TAR_GZ               => 1,
         when CA.Fmt_ZIP                  => 2,
         when CA.Fmt_TAR_ZST | CA.Fmt_ZST => 3,
         when others                      => 4);

   function Archive_Format_Hero
     (Has_Arch : Boolean; Fmt : CA.Archive_Format) return Hero_Icon_Kind is
   begin
      if not Has_Arch then
         return Icon_Archive;
      end if;
      case Fmt is
         when CA.Fmt_ZIP =>
            return Icon_Archive_Zip;
         when CA.Fmt_TAR | CA.Fmt_TAR_GZ | CA.Fmt_TAR_ZST | CA.Fmt_ZST =>
            return Icon_Archive_Tar;
         when others =>
            return Icon_Archive;
      end case;
   end Archive_Format_Hero;

   function Preview_File_Hero (Name : String) return Hero_Icon_Kind is
      function Lower (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
      Dot : Natural := 0;
   begin
      for I in reverse Name'Range loop
         if Name (I) = '.' then
            Dot := I;
            exit;
         elsif Name (I) = '/' then
            exit;
         end if;
      end loop;
      if Dot = 0 or else Dot >= Name'Last then
         return Icon_File_Generic;
      end if;
      declare
         Raw : constant String := Name (Dot + 1 .. Name'Last);
         Ext : String (1 .. Raw'Length);
      begin
         for I in Raw'Range loop
            Ext (I - Raw'First + 1) := Lower (Raw (I));
         end loop;
         if Ext = "adb" or else Ext = "ads" or else Ext = "gpr" then
            return Icon_File_Ada;
         elsif Ext = "ccl" then
            return Icon_File_Ccl;
         elsif Ext = "md" then
            return Icon_File_Md;
         elsif Ext = "txt" then
            return Icon_File_Txt;
         elsif Ext = "zip" or else Ext = "7z" then
            return Icon_Archive_Zip;
         elsif Ext = "tar" or else Ext = "gz" or else Ext = "tgz"
           or else Ext = "zst" or else Ext = "xz" or else Ext = "bz2"
         then
            return Icon_Archive_Tar;
         end if;
      end;
      return Icon_File_Generic;
   end Preview_File_Hero;

   procedure Load_Cached_Icons (V : in out View_State) is
      All_Ok : Boolean := True;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, V.Toolbar_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Toolbar_Icons (Slot));
            All_Ok := False;
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, V.Hero_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Hero_Icons (Slot));
            All_Ok := False;
         end if;
      end Load_Hero;

      St_Empty : Codec.Decode_Status;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      Load_TB   (Icon_Open,         Stock.Files);
      Load_TB   (Icon_New,          Stock.Package_Icon);
      Load_TB   (Icon_Add,          Stock.Upload);
      Load_TB   (Icon_Extract,      Stock.Download);
      Load_TB   (Icon_Verify,       Stock.Checksum);
      Load_Hero (Icon_Archive,      Stock.Archive);
      Load_Hero (Icon_Archive_Zip,  Stock.File_Zip);
      Load_Hero (Icon_Archive_Tar,  Stock.File_Tar);
      Load_Hero (Icon_File_Generic, Stock.File_Generic);
      Load_Hero (Icon_File_Ada,     Stock.File_Ada);
      Load_Hero (Icon_File_Ccl,     Stock.File_Ccl);
      Load_Hero (Icon_File_Md,      Stock.File_Md);
      Load_Hero (Icon_File_Txt,     Stock.File_Txt);
      Load_Hero (Icon_Folder,       Stock.File_Store);
      Load_Hero (Icon_Blocked,      Stock.Warning);
      Load_Hero (Icon_Shield,       Stock.Lock);
      Catalogs.Load (Icon_Catalog, Stock.Archive, V.Empty_Icon, St_Empty);
      if St_Empty /= Codec.OK then
         Icons.Clear (V.Empty_Icon);
         All_Ok := False;
      end if;
      V.Icons_Loaded := All_Ok;
   end Load_Cached_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      if not V.Icons_Loaded or else not Icons.Is_Loaded (V.Empty_Icon) then
         return False;
      end if;
      for K in Toolbar_Icon_Kind loop
         if not Icons.Is_Loaded (V.Toolbar_Icons (K)) then
            return False;
         end if;
      end loop;
      for K in Hero_Icon_Kind loop
         if not Icons.Is_Loaded (V.Hero_Icons (K)) then
            return False;
         end if;
      end loop;
      return True;
   end All_Icons_Loaded;

   function Help_Dialog_Open (V : View_State) return Boolean is
     (MD.Is_Open (V.Help_Dialog));

   procedure Open_Safety_Help (V : in out View_State) is
   begin
      V.Activate_Help_ID := ID_HELP_SAFETY;
   end Open_Safety_Help;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      AM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Pos := 0;
      V.Split_Sized := False;
      V.Inspector_Scroll := 0;
      V.Filter_Focus := False;
      V.Demo_Cycle := 0;
      V.Now_Ms := 0;
      V.Show_Notice := False;
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      Tips_Pkg.Clear (V.Tips);
      MD.Close (V.Help_Dialog);
      Combo.Set_Selection (V.Format_Combo, Format_Model, Format_To_Combo (V.Model.Index.Format));
      LE.Initialize (V.Filter_Edit, "", Acc);
      pragma Unreferenced (Acc);

      V.Tree_View := (others => <>);
      V.Tree_View.Columns := 4;
      V.Tree_View.Starts := [0, 45, 62, 81];
      V.Tree_View.Marked_Column := 4;
      Archive_Tree.Refresh (V.Tree_View, V.Model);
      if V.Model.Selected_Node <= V.Model.Node_Total then
         V.Tree_View.Selected := TT.Item_Index (V.Model.Selected_Node);
      end if;

      Load_Cached_Icons (V);
   end Initialize;

   ----------------------------------------------------------------------------
   --  Multiline Quick Preview Renderer inside sunken box (Light & Dark aware)
   ----------------------------------------------------------------------------
   procedure Draw_Preview_Text
     (C      : UI.Canvas;
      R      : UI.Rect;
      Text   : String;
      Danger : Boolean;
      Colors : UI.Theme)
   is
      Dark   : constant Boolean := UI.Is_Dark_Theme (Colors);
      Line_H : constant Natural := 17;
      Max_L  : constant Natural := (if R.h > 10 then (R.h - 10) / Line_H else 1);
      Max_Ch : constant Natural :=
        (if R.w > 18 then (R.w - 18) / Metrics.Mono_Advance else 12);
      Pos    : Positive := Text'First;
      Row    : Natural := 0;
      Bg     : constant UI.Color :=
        (if not Danger then Colors.field
         elsif Dark then UI.Blend (Colors.danger, Colors.field, 38)
         else UI.Color (16#FFFF_F5F5#));
      Ink    : constant UI.Color :=
        (if not Danger then Colors.text
         elsif Dark then UI.Blend (Colors.danger, Colors.text, 200)
         else UI.Color (16#FFB9_1C1C#));
      Clip   : constant UI.Canvas :=
        UI.With_Clip (C, (R.x + 4, R.y + 4, (if R.w > 8 then R.w - 8 else 0),
                          (if R.h > 8 then R.h - 8 else 0)));
   begin
      if UI.Is_Empty (R) then
         return;
      end if;
      UI.Fill_Rect (C, R, Bg);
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
   --  Main Render (CuBit.UI.Boxes + Boxes.Render)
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
      Menu_Rect : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Work_H    : constant Natural := (if Full.h > Menu_Rect.h then Full.h - Menu_Rect.h else 0);
      Body_Rect : constant UI.Rect := (Full.x, Full.y + Menu_Rect.h, Full.w, Work_H);
      Menu_Def  : constant Menus.Model := Build_Menu_Model;
      Fmt_Def   : constant Combo.Model := Format_Model;
      Fmt_W     : constant Natural := Combo.Preferred_Width (Fmt_Def, Min_Width => 136);
      Filter_S  : constant String := LE.Content (V.Filter_Edit);
      Has_Filt  : constant Boolean := Filter_S'Length > 0;
      Has_Arch  : constant Boolean := V.Model.Index.Entry_Count > 0;
      Is_Busy   : constant Boolean := V.Model.Work /= AM.Work_Idle;
      Has_Alert : constant Boolean :=
        Has_Arch and then (V.Model.Index.Blocked_Count > 0 or else V.Model.Index.Zip_Bomb_Tripped);
      Has_Sel   : constant Boolean :=
        Has_Arch and then V.Model.Node_Total > 0
        and then V.Model.Selected_Node <= V.Model.Node_Total;

      Min_Left  : constant Natural := 300;
      Min_Right : constant Natural := 300;
      Avail_W   : constant Natural :=
        (if Body_Rect.w > 2 * Metrics.Space_M + 7 then Body_Rect.w - 2 * Metrics.Space_M - 7 else 600);
      Eff_Split : Natural;
      Modal_Now : Boolean;
      Ignored_B : Boolean;
   begin
      Action := Action_None;
      if not V.Icons_Loaded then
         Load_Cached_Icons (V);
      end if;

      --  1. Pull retained interactions from the previous frame BEFORE clearing Map.
      Ignored_B := BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split_Pos);
      if Ignored_B then
         V.Split_Sized := True;
      end if;
      Ignored_B := BR.Pull_Value (Map, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);
      if BR.Was_Clicked (Map, ID_CHK_TRAVERSE) then
         V.Model.Policy.Block_Traversal := not V.Model.Policy.Block_Traversal;
         AM.Rebuild_Tree (V.Model);
         V.Show_Notice := True;
      end if;
      if BR.Was_Clicked (Map, ID_CHK_SPECIALS) then
         V.Model.Policy.Skip_Specials := not V.Model.Policy.Skip_Specials;
         AM.Rebuild_Tree (V.Model);
         V.Show_Notice := True;
      end if;
      if BR.Was_Clicked (Map, ID_CHK_CRC) then
         V.Model.Policy.Verify_Checksums := not V.Model.Policy.Verify_Checksums;
         AM.Rebuild_Tree (V.Model);
         V.Show_Notice := True;
      end if;
      if BR.Was_Clicked (Map, ID_BTN_CLEAR_FILTER) then
         declare
            Acc : Boolean := False;
         begin
            LE.Initialize (V.Filter_Edit, "", Acc);
            pragma Unreferenced (Acc);
         end;
         V.Filter_Focus := False;
         AM.Set_Filter (V.Model, "");
      end if;

      Ctrls.Clear (Map);
      Tips_Pkg.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      --  Keep Tree_View in sync with Model.
      Archive_Tree.Refresh (V.Tree_View, V.Model);
      if V.Model.Node_Total > 0 and then V.Model.Selected_Node <= V.Model.Node_Total then
         V.Tree_View.Selected := TT.Item_Index (V.Model.Selected_Node);
      end if;

      if not V.Split_Sized or else V.Split_Pos < Min_Left then
         V.Split_Pos := Natural'Max (Min_Left, (Avail_W * 58) / 100);
         V.Split_Sized := True;
      end if;
      Eff_Split :=
        (if Avail_W > Min_Left + Min_Right
         then Natural'Min (Natural'Max (V.Split_Pos, Min_Left), Avail_W - Min_Right)
         else Min_Left);

      -------------------------------------------------------------------------
      --  2. Build Declarative CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         --  2A. Machined 3D Responsive Toolbar (1 row at default, wraps cleanly at narrow).
         B.Begin_Toolbar (V.Layout, Pad_X => Metrics.Space_S, Pad_Y => Metrics.Space_XS + 2);
            B.Begin_Flow_Row
              (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
               Align => B.Align_Center, Width_Growth => B.Fill);
               BR.Add_Icon_Button
                 (V.Layout, "Open", ID_BTN_OPEN,
                  Icon_Slot => Toolbar_Slot (Icon_Open),
                  Icon_Size => 16,
                  Accessible_Name => "Open Archive");
               BR.Add_Icon_Button
                 (V.Layout, "New", ID_BTN_NEW,
                  Icon_Slot => Toolbar_Slot (Icon_New),
                  Icon_Size => 16,
                  Accessible_Name => "New Archive");
               BR.Add_Icon_Button
                 (V.Layout, "Add", ID_BTN_ADD,
                  Icon_Slot => Toolbar_Slot (Icon_Add),
                  Icon_Size => 16,
                  Accessible_Name => "Add File");
               BR.Add_Icon_Button
                 (V.Layout, "Extract", ID_BTN_EXTRACT,
                  Icon_Slot => Toolbar_Slot (Icon_Extract),
                  Icon_Size => 16,
                  Tone      => (if Has_Arch then B.Button_Accent else B.Button_Normal),
                  Enabled   => Has_Arch,
                  Accessible_Name => "Extract Safe Entries");
               BR.Add_Icon_Button
                 (V.Layout, "Verify", ID_BTN_TEST,
                  Icon_Slot => Toolbar_Slot (Icon_Verify),
                  Icon_Size => 16,
                  Enabled   => Has_Arch,
                  Accessible_Name => "Verify Integrity");
               B.Add_Block
                 (V.Layout, ID_FMT_SLOT,
                  B.Fixed_Hint (Fmt_W),
                  B.Fixed_Hint (Combo.Default_Height));
               B.Add_Block
                 (V.Layout, ID_FILTER_EDIT,
                  B.Expand_Hint (Minimum => 140, Preferred => 190),
                  B.Fixed_Hint (Metrics.Default_Input_Height));
               if Has_Filt then
                  B.Add_Button (V.Layout, "Clear", ID_BTN_CLEAR_FILTER);
               end if;
               B.Add_Context_Help
                 (V.Layout, ID_HELP_OVERVIEW,
                  Title => "Archive Manager",
                  Text  => "Inspect, verify, create, and safely extract TAR, TAR.GZ, ZIP, and TAR.ZST archives."
                           & ASCII.LF
                           & "Use the Format selector to create or switch sample archive containers. "
                           & "Verification and extraction run in non-blocking chunks with live CRC-32 checks.");
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  2B. Live Activity Strip (shown ONLY while verifying/extracting/creating — quiet at rest).
         if Is_Busy then
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS,
               Width_Growth => B.Fill, Height_Growth => B.Shrink_Wrap);
               B.Add_Block
                 (V.Layout, ID_BUSY_BAR,
                  B.Expand_Hint (Minimum => 120),
                  B.Fixed_Hint (12));
               B.Add_Wrapping_Label
                 (V.Layout,
                  AM.Banner_Str (V.Model) & " (" & Trim_Nat (V.Model.Progress_Pct) & "%)",
                  B.Body_Text);
            B.End_Box (V.Layout);
         end if;

         --  2C. Main Resizable Split: Archive Tree | Scrollable Inspector
         B.Begin_Split
           (V.Layout, ID_SPLIT_MAIN,
            Position     => Eff_Split,
            Vertical     => True,
            Min_First    => Min_Left,
            Min_Second   => Min_Right,
            Divider_Size => 7);

            --  Left Pane: Archive Contents
            B.Begin_Section
              (V.Layout,
               (if Has_Arch then AM.Name_Str (V.Model) else "Archive Contents"),
               Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
               Height_Growth => B.Fill);
               if Has_Arch then
                  --  Exception-only alert banner (visible inline without interaction).
                  if Has_Alert then
                     declare
                        Alert_Tag : constant String :=
                          (if V.Model.Index.Zip_Bomb_Tripped then "Zip Bomb Blocked"
                           elsif V.Model.Index.Blocked_Count = 1 then "1 Blocked Path"
                           else Trim_Nat (V.Model.Index.Blocked_Count) & " Blocked Paths");
                     begin
                        B.Begin_Row
                          (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Badge (V.Layout, Alert_Tag, B.Badge_Danger);
                           B.Add_Wrapping_Label
                             (V.Layout,
                              "Unsafe entries are refused during extraction automatically.",
                              B.Muted_Text);
                        B.End_Box (V.Layout);
                     end;
                  end if;

                  B.Add_Block
                    (V.Layout, ID_TREE_AREA,
                     B.Expand_Hint (Minimum => 240),
                     B.Expand_Hint (Minimum => 120),
                     Scrolls => True);
               else
                  --  Calm HIG Empty State with 48px CuBit Isometric archive icon.
                  B.Add_Glue (V.Layout);
                  B.Begin_Column
                    (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Icon (V.Layout, Slot_Empty_Archive, Edge => 48);
                     B.Add_Label (V.Layout, "No archive open", B.Heading_Text);
                     B.Add_Label
                       (V.Layout, "Supports TAR, TAR.GZ, ZIP, and TAR.ZST.", B.Muted_Text);
                     B.Add_Label
                       (V.Layout, "Use Open or New in the toolbar above.", B.Muted_Text);
                  B.End_Box (V.Layout);
                  B.Add_Glue (V.Layout);
               end if;
            B.End_Box (V.Layout);

            --  Right Pane: Scrollable Machined Alloy Precision Inspector
            B.Begin_Scroll
              (V.Layout, ID_INSPECTOR_SCROLL,
               Scroll_Y   => V.Inspector_Scroll,
               Min_Height => 120,
               Padding    => Metrics.Space_S,
               Spacing    => Metrics.Space_S,
               Sunken     => False);

               --  Card 1: Archive Summary (stated once, aligned Precision Form)
               B.Begin_Section
                 (V.Layout, "Archive Summary",
                  Padding => Metrics.Space_S, Spacing => Metrics.Space_S);
                  B.Begin_Row
                    (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Icon
                       (V.Layout,
                        Hero_Slot (Archive_Format_Hero (Has_Arch, V.Model.Index.Format)),
                        Edge => 32);
                     B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           (if Has_Arch then CA.Format_Name (V.Model.Index.Format)
                            else "Ready to inspect"),
                           B.Heading_Text);
                        if Has_Arch then
                           B.Add_Wrapping_Label
                             (V.Layout,
                              AM.Format_Ratio_Saved
                                (V.Model.Index.Total_Uncompressed,
                                 V.Model.Index.Total_Compressed),
                              B.Muted_Text);
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);

                  B.Begin_Form
                    (V.Layout, Row_Spacing => Metrics.Space_XS, Label_Gap => Metrics.Space_M);
                     B.Begin_Form_Row (V.Layout, "Entries", Label_Style => B.Muted_Text);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           (if Has_Arch
                            then Trim_Nat (V.Model.Index.File_Count) & " files, "
                                 & Trim_Nat (V.Model.Index.Dir_Count) & " folders"
                            else "None"),
                           (if Has_Arch then B.Body_Text else B.Muted_Text));
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Unpacked", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Arch
                            then AM.Format_Bytes (V.Model.Index.Total_Uncompressed)
                            else "--"),
                           (if Has_Arch then B.Body_Text else B.Muted_Text));
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Packed", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           (if Has_Arch
                            then AM.Format_Bytes (V.Model.Index.Total_Compressed)
                            else "--"),
                           (if Has_Arch then B.Body_Text else B.Muted_Text));
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Limit", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout,
                           AM.Format_Bytes (V.Model.Policy.Max_Total_Bytes) & " max",
                           B.Body_Text);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               --  Card 2: Selected Entry Quick Preview
               B.Begin_Section
                 (V.Layout, "Quick Preview",
                  Padding => Metrics.Space_S, Spacing => Metrics.Space_S);
                  if Has_Sel then
                     declare
                        N        : AM.Tree_Node renames V.Model.Nodes (V.Model.Selected_Node);
                        Sel_Bad  : constant Boolean := N.Safety /= CA.Safe_OK;
                        Sel_Icon : constant Hero_Icon_Kind :=
                          (if Sel_Bad then Icon_Blocked
                           elsif N.Is_Dir then Icon_Folder
                           else Preview_File_Hero (AM.Node_Label (N)));
                        Meta_Str : constant String :=
                          "CRC-32 " & AM.Format_Hex32 (N.CRC32) & " · " & CA.Method_Name (N.Method);
                     begin
                        B.Begin_Row
                          (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Icon (V.Layout, Hero_Slot (Sel_Icon), Edge => 32);
                           B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                              B.Add_Wrapping_Label (V.Layout, AM.Node_Label (N), B.Heading_Text);
                              if Sel_Bad then
                                 B.Add_Badge (V.Layout, CA.Safety_Label (N.Safety), B.Badge_Danger);
                              else
                                 B.Add_Wrapping_Label (V.Layout, Meta_Str, B.Muted_Text);
                              end if;
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Add_Block
                          (V.Layout, ID_PREVIEW_AREA,
                           B.Expand_Hint (Minimum => 120),
                           B.Fixed_Hint (138));
                     end;
                  else
                     B.Add_Wrapping_Label
                       (V.Layout, "Select a file or folder to inspect its contents.", B.Muted_Text);
                  end if;
               B.End_Box (V.Layout);

               --  Card 3: Extraction Safety Policy (instant-apply checkboxes + contextual help)
               B.Begin_Section
                 (V.Layout, "Extraction Safety",
                  Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                  B.Begin_Row
                    (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Icon (V.Layout, Hero_Slot (Icon_Shield), Edge => 20);
                     B.Add_Label (V.Layout, "SPARK-confined rules", B.Muted_Text);
                     B.Add_Context_Help
                       (V.Layout, ID_HELP_SAFETY,
                        Title => "Confined Extraction",
                        Text  => "Paths are verified by Tar_Archives.Confined before opening any file."
                                 & ASCII.LF
                                 & "Parent traversal (../), absolute paths (/), symlinks, device nodes, "
                                 & "CRC-32 mismatches, and zip-bomb ceilings are refused automatically. "
                                 & "Blocked entries remain flagged in red and are skipped on Extract.");
                  B.End_Box (V.Layout);

                  B.Add_Checkbox
                    (V.Layout, "Block path traversal (../, /abs)",
                     V.Model.Policy.Block_Traversal, ID_CHK_TRAVERSE);
                  B.Add_Checkbox
                    (V.Layout, "Skip symlinks & device nodes",
                     V.Model.Policy.Skip_Specials, ID_CHK_SPECIALS);
                  B.Add_Checkbox
                    (V.Layout, "Verify CRC-32 checksums",
                     V.Model.Policy.Verify_Checksums, ID_CHK_CRC);
               B.End_Box (V.Layout);

            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  2D. Quiet Bottom Status Bar
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Body_Rect);
      BR.Clamp_Scroll (V.Layout, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);

      -------------------------------------------------------------------------
      --  3. Render Arranged Tree & Custom Blocks
      -------------------------------------------------------------------------
      Modal_Now := MD.Is_Open (V.Help_Dialog);
      declare
         Extras  : constant BR.Render_Extras :=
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
         if Modal_Now then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Full, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Check immediate-mode Icon_Button activations from Boxes.Render.
      if not Modal_Now then
         if BR.Activated (V.Layout, ID_BTN_OPEN) then
            Action := Action_Open_Cycle;
         elsif BR.Activated (V.Layout, ID_BTN_NEW) then
            Action := Action_New_Archive;
            V.Show_Notice := True;
         elsif BR.Activated (V.Layout, ID_BTN_ADD) then
            Action := Action_Add_File;
            V.Show_Notice := True;
         elsif BR.Activated (V.Layout, ID_BTN_EXTRACT) then
            Action := Action_Extract_All;
            V.Show_Notice := True;
         elsif BR.Activated (V.Layout, ID_BTN_TEST) then
            Action := Action_Test_Integrity;
            V.Show_Notice := True;
         end if;
      end if;

      --  Live Filter text edit field in toolbar.
      declare
         FR : constant UI.Rect := B.Bounds (V.Layout, ID_FILTER_EDIT);
      begin
         if not UI.Is_Empty (FR) then
            Ctrls.Add (Map, ID_FILTER_EDIT, FR, Full, UI.Pointer_Text);
            Ctrls.Record_Semantic
              (Map, ID_FILTER_EDIT, CuBit.UI.Accessibility.Role_Text_Field, FR,
               "Filter archive entries", value => Filter_S);
            UI.Draw_Text_Edit_Field
              (C, FR, Colors, Filter_S,
               LE.Cursor (V.Filter_Edit) - 1,
               LE.Selection_First (V.Filter_Edit) - 1,
               LE.Selection_Last (V.Filter_Edit) - 1,
               focused     => V.Filter_Focus,
               hot         => False,
               placeholder => "Filter entries... [/]");
         end if;
      end;

      --  Live Busy Bar (when verifying/extracting/creating).
      if Is_Busy then
         declare
            Bar_R : constant UI.Rect := B.Bounds (V.Layout, ID_BUSY_BAR);
         begin
            if not UI.Is_Empty (Bar_R) then
               UI.Busy_Bars.Draw (C, Bar_R, Colors, V.Now_Ms);
            end if;
         end;
      end if;

      --  Archive Tree Table (when archive is loaded).
      if Has_Arch then
         declare
            Tree_R     : constant UI.Rect := B.Bounds (V.Layout, ID_TREE_AREA);
            Inner_Tree : constant UI.Rect :=
              (Tree_R.x + 1, Tree_R.y + 1,
               (if Tree_R.w > 2 then Tree_R.w - 2 else 0),
               (if Tree_R.h > 2 then Tree_R.h - 2 else 0));
            Compact    : constant Boolean := Inner_Tree.w < 460;
         begin
            V.Tree_Area := Inner_Tree;
            if not UI.Is_Empty (Tree_R) then
               Compact_Tree_Mode := Compact;
               if Compact then
                  V.Tree_View.Columns := 3;
                  V.Tree_View.Starts := [0, 58, 75, 100];
                  V.Tree_View.Marked_Column := 3;
               else
                  V.Tree_View.Columns := 4;
                  V.Tree_View.Starts := [0, 46, 62, 82];
                  V.Tree_View.Marked_Column := 4;
               end if;
               UI.Fill_Rect (C, Tree_R, Colors.field);
               UI.Stroke_Rect (C, Tree_R, Colors.edge, Colors.highlight);
               Ctrls.Add_Surface (Map, ID_TREE_SURF, Inner_Tree);
               TT.Sync_Viewport (V.Tree_View, Inner_Tree);
               Archive_Tree.Draw
                 (C, Inner_Tree, V.Model, V.Tree_View,
                  (if Compact then "Name|Size|Status" else "Name|Size|Packed|Status"),
                  Focused => not V.Filter_Focus and then not Modal_Now,
                  Colors  => Alloy_Tree_Palette (Colors));
               Compact_Tree_Mode := False;
            end if;
         end;
      else
         V.Tree_Area := (0, 0, 0, 0);
      end if;

      --  Quick Preview sunken text box (clipped to right Scroll_Box viewport).
      if Has_Sel then
         declare
            Prv_R   : constant UI.Rect := B.Bounds (V.Layout, ID_PREVIEW_AREA);
            Sel_Bad : constant Boolean :=
              V.Model.Nodes (V.Model.Selected_Node).Safety /= CA.Safe_OK;
         begin
            if not UI.Is_Empty (Prv_R) then
               Draw_Preview_Text
                 (BR.Clipped_Canvas (C, V.Layout, ID_PREVIEW_AREA),
                  Prv_R, AM.Selected_Preview (V.Model), Sel_Bad, Colors);
            end if;
         end;
      end if;

      --  Quiet Status Bar (raised shortcut keycaps + transient feedback only).
      declare
         Line  : SL.Line;
         Lead  : constant String :=
           (if V.Show_Notice and then not Is_Busy then AM.Banner_Str (V.Model) else "");
         Right : constant String :=
           (if not Has_Arch then "Empty"
            elsif V.Model.Index.Entry_Count = 1 then "1 entry"
            else Trim_Nat (V.Model.Index.Entry_Count) & " entries");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_OPEN, "Open");
         SL.Add_Hint (Line, CHORD_NEW, "New");
         SL.Add_Hint (Line, CHORD_EXTRACT, "Extract");
         SL.Add_Hint (Line, CHORD_TEST, "Verify");
         SL.Add_Hint (Line, CHORD_SLASH, "Filter");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, Right);
      end;

      -------------------------------------------------------------------------
      --  4. Top-Layer Combo Popup, Menu Bar, and Open Modal / Tooltips
      -------------------------------------------------------------------------
      declare
         Fmt_R : constant UI.Rect := B.Bounds (V.Layout, ID_FMT_SLOT);
      begin
         Combo.Sync_Selection (V.Format_Combo, Fmt_Def, Format_To_Combo (V.Model.Index.Format));
         if not UI.Is_Empty (Fmt_R) then
            Combo.Draw
              (C, Map, V.Format_Combo, Fmt_Def, ID_FMT_COMBO, Fmt_R, Colors,
               Focused => False, Enabled => True, Tips => V.Tips'Unchecked_Access);
         end if;
      end;

      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Clear Map before drawing open modal so background controls never overlap in Audit_Layout.
      if MD.Is_Open (V.Help_Dialog) then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, V.Pointer_X, V.Pointer_Y);
      else
         Tips_Pkg.Draw (C, V.Tip, V.Tips, Full, Colors);
      end if;

      pragma Unreferenced (Damage);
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
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if PAction = Ctrls.Pointer_Press then
         Tips_Pkg.Dismiss (V.Tip, Tip_Dmg);
      end if;
      pragma Unreferenced (Tip_Dmg);

      --  1. Open contextual help modal owns all pointer events.
      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, PAction, X, Y, Ans);
            if Ans /= MD.No_Answer then
               MD.Close (V.Help_Dialog);
            end if;
            Handled := True;
            return;
         end;
      end if;

      --  2. Menu bar owns pointer while open or clicking menu controls.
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
                  when CMD_NEW     => Action := Action_New_Archive; V.Show_Notice := True;
                  when CMD_ADD     => Action := Action_Add_File; V.Show_Notice := True;
                  when CMD_EXTRACT => Action := Action_Extract_All; V.Show_Notice := True;
                  when CMD_TEST    => Action := Action_Test_Integrity; V.Show_Notice := True;
                  when CMD_CLOSE   => Action := Action_Close;
                  when others      => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      --  3. Format combo popup.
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
                  V.Show_Notice := True;
                  Action := Action_Progress_Changed;
               end if;
            end;
         end if;
         Handled := Hnd;
         return;
      end if;

      --  4. Retained Help button activation on pointer release.
      if PAction = Ctrls.Pointer_Release then
         if Target in ID_HELP_OVERVIEW | ID_HELP_SAFETY
           and then Ctrls.Take_Activated (Map, Target)
         then
            V.Activate_Help_ID := Target;
            Handled := True;
            return;
         end if;
      end if;

      --  4b. Tree table hover, scrollbar drag, and release.
      if PAction = Ctrls.Pointer_Move and then V.Model.Node_Total > 0 then
         declare
            Tree_Chg : Boolean := False;
         begin
            Archive_Tree.Pointer_Move (V.Tree_View, V.Tree_Area, X, Y, Tree_Chg);
            if Tree_Chg then
               Handled := True;
            end if;
         end;
      elsif PAction = Ctrls.Pointer_Release then
         Archive_Tree.Pointer_Release (V.Tree_View);
      end if;

      --  5. Filter focus and archive tree row interaction.
      if PAction = Ctrls.Pointer_Press then
         if Target = ID_FILTER_EDIT then
            V.Filter_Focus := True;
            Handled := True;
            return;
         elsif V.Filter_Focus then
            V.Filter_Focus := False;
            Handled := True;
         end if;

         if UI.Point_In_Rect (X, Y, V.Tree_Area) and then V.Model.Node_Total > 0 then
            declare
               W    : TT.Wish := TT.No_Wish;
               Item : TT.Item_Index := 1;
            begin
               Archive_Tree.Click (V.Tree_View, V.Model, V.Tree_Area, X, Y, W, Item, Now_Ms => V.Now_Ms);
               if W = TT.Toggle then
                  AM.Toggle_Node (V.Model, AM.Node_Index (Item));
                  V.Model.Selected_Node := AM.Node_Index (Item);
                  Archive_Tree.Refresh (V.Tree_View, V.Model);
                  V.Show_Notice := False;
                  Handled := True;
               elsif W = TT.Moved then
                  V.Model.Selected_Node := AM.Node_Index (Item);
                  V.Show_Notice := False;
                  Handled := True;
               end if;
            end;
         end if;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean)
   is
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Tips_Pkg.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);
      if MD.Is_Open (V.Help_Dialog) then
         return;
      end if;
      if Combo.Is_Open (V.Format_Combo) then
         Combo.Handle_Wheel (V.Format_Combo, Format_Model, Delta_Y, Handled);
         return;
      end if;
      if UI.Point_In_Rect (X, Y, V.Tree_Area) and then V.Model.Node_Total > 0 then
         Archive_Tree.Wheel (V.Tree_View, V.Tree_Area, Delta_Y, Handled);
         return;
      end if;
      if B.Scroll_Target (V.Layout, X, Y) = ID_INSPECTOR_SCROLL then
         declare
            VP, SB               : UI.Rect;
            Content_H, Max_S, Cl : Natural;
            Needs_B              : Boolean;
            Px_Step              : constant Integer := (-Delta_Y) * 3 * Metrics.Default_Row_Height;
            Next                 : Integer;
         begin
            B.Scroll_Info (V.Layout, ID_INSPECTOR_SCROLL, VP, SB, Content_H, Max_S, Cl, Needs_B);
            if Needs_B and then Max_S > 0 then
               Next := Integer (V.Inspector_Scroll) + Px_Step;
               if Next < 0 then
                  Next := 0;
               elsif Next > Integer (Max_S) then
                  Next := Integer (Max_S);
               end if;
               if Natural (Next) /= V.Inspector_Scroll then
                  V.Inspector_Scroll := Natural (Next);
                  Handled := True;
               end if;
            end if;
         end;
      end if;
   end Handle_Wheel;

   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      K       : constant Keys.Key := Key;
      Ctrl    : constant Boolean := Mods (Keys.Ctrl);
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Action := Action_None;
      Tips_Pkg.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => K, Modifiers => Mods), Ans);
            if Ans /= MD.No_Answer then
               MD.Close (V.Help_Dialog);
            end if;
            Handled := True;
            return;
         end;
      end if;

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) then
         case K is
            when Keys.O => Action := Action_Open_Cycle; Handled := True; return;
            when Keys.N => Action := Action_New_Archive; V.Show_Notice := True; Handled := True; return;
            when Keys.E => Action := Action_Extract_All; V.Show_Notice := True; Handled := True; return;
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
                  when CMD_NEW     => Action := Action_New_Archive; V.Show_Notice := True;
                  when CMD_ADD     => Action := Action_Add_File; V.Show_Notice := True;
                  when CMD_EXTRACT => Action := Action_Extract_All; V.Show_Notice := True;
                  when CMD_TEST    => Action := Action_Test_Integrity; V.Show_Notice := True;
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
         V.Show_Notice := True;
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
                  V.Show_Notice := False;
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
      if MD.Is_Open (V.Help_Dialog) then
         Handled := True;
         return;
      end if;
      if V.Filter_Focus and then Text'Length > 0 then
         LE.Insert (V.Filter_Edit, Text, Mod_E);
         if Mod_E then
            AM.Set_Filter (V.Model, LE.Content (V.Filter_Edit));
            Archive_Tree.Refresh (V.Tree_View, V.Model);
         end if;
         Handled := True;
      end if;
   end Handle_Text;

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : Ctrls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      V.Pointer_X := X;
      V.Pointer_Y := Y;
      if MD.Is_Open (V.Help_Dialog) then
         Damage := (others => 0);
         return;
      end if;
      Tips_Pkg.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64 is
     (Tips_Pkg.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      Tips_Pkg.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out UI.Rect)
   is
   begin
      Tips_Pkg.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Archives_View;
