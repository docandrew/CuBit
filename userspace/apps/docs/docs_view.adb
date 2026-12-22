------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant view implementation for Document & PDF Viewer
--  (docs.app, APP-010.13) built on CuBit.UI.Boxes + CuBit.UI.Boxes.Render.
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

package body Docs_View is
   package UI       renames CuBit.UI;
   package A11y     renames CuBit.UI.Accessibility;
   package BR       renames CuBit.UI.Boxes.Render;
   package Catalogs renames CuBit.UI.Icon_Catalogs;
   package Codec    renames CuBit.CVIF.Codec;
   package Ctrls    renames CuBit.UI.Controls;
   package Icons    renames CuBit.UI.Icons;
   package Menus    renames CuBit.UI.Menus;
   package MD       renames CuBit.UI.Message_Dialogs;
   package LE       renames Search_Edits;
   package Widgets  renames CuBit.UI.Widgets;
   package SL       renames CuBit.UI.Status_Lines;
   package Stock    renames CuBit.UI.Stock_Icons;
   package Tips_Pk renames CuBit.UI.Tooltips;
   package Metrics renames CuBit.UI_Metrics;
   package Keys    renames CuBit.Keys;
   package CD      renames CuBit.Document;
   package DM      renames Docs_Model;

   use type Keys.Key, Codec.Decode_Status;
   use type CD.Document_Ptr, CD.Element_Kind;
   use type DM.Sidebar_Mode, DM.Zoom_Mode;
   use type Ctrls.Pointer_Action, Widgets.Spinner_Step, MD.Answer;

   --  Disjoint Control IDs (Boxes + Controls + Menus)
   ID_BTN_OPEN       : constant Ctrls.Control_ID := 10;
   ID_BTN_OUTLINE    : constant Ctrls.Control_ID := 11;
   ID_PAGE_SPINNER   : constant Ctrls.Control_ID := 12; -- 12 = down, 13 = up
   ID_ZOOM_SPINNER   : constant Ctrls.Control_ID := 14; -- 14 = down, 15 = up
   ID_BTN_FIT        : constant Ctrls.Control_ID := 16;
   ID_BTN_BKM        : constant Ctrls.Control_ID := 17;
   ID_BTN_COPY       : constant Ctrls.Control_ID := 18;
   ID_SEARCH_EDIT    : constant Ctrls.Control_ID := 19;
   ID_BTN_SEARCH_CLR : constant Ctrls.Control_ID := 20;
   ID_HELP_VIEWER    : constant Ctrls.Control_ID := 21;
   ID_HELP_CONFINED  : constant Ctrls.Control_ID := 22;

   ID_SPLIT_MAIN     : constant Ctrls.Control_ID := 30;
   ID_SIDE_SEG       : constant Ctrls.Control_ID := 32; -- 32..34
   ID_OUTL_SURF      : constant Ctrls.Control_ID := 36;
   ID_BKM_SCROLL     : constant Ctrls.Control_ID := 37;
   ID_INFO_SCROLL    : constant Ctrls.Control_ID := 38;
   ID_PAPER_STAGE    : constant Ctrls.Control_ID := 39;
   ID_BTN_EMPTY_OPEN : constant Ctrls.Control_ID := 40;
   ID_STATUS_BAR     : constant Ctrls.Control_ID := 42;

   ID_BKM_ITEM_BASE  : constant Ctrls.Control_ID := 100; -- 100..131
   ID_MENU_BASE      : constant Menus.ID_Base    := 500; -- 500..572

   --  Cached CVIF icon slots for Boxes.Render lookup
   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Hero_Base    : constant Natural := 10;
   Slot_Empty_Docs   : constant Natural := 20;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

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
      elsif Slot = Slot_Empty_Docs then
         return Current_View.Empty_Icon'Unchecked_Access;
      end if;
      return null;
   end Lookup_Icon;

   MENU_HEIGHT  : constant Positive := 24;
   CMD_OPEN     : constant Natural := 1;
   CMD_COPY     : constant Natural := 2;
   CMD_CLOSE    : constant Natural := 3;
   CMD_SIDEBAR  : constant Natural := 10;
   CMD_BOOKMARK : constant Natural := 11;
   CMD_FIT      : constant Natural := 12;
   CMD_ZIN      : constant Natural := 13;
   CMD_ZOUT     : constant Natural := 14;
   CMD_PREV     : constant Natural := 20;
   CMD_NEXT     : constant Natural := 21;
   CMD_FIND     : constant Natural := 22;

   M_FILE_TXT   : aliased constant String := "File";
   M_VIEW_TXT   : aliased constant String := "View";
   M_GO_TXT     : aliased constant String := "Go";
   MI_OPEN_TXT  : aliased constant String := "Open Document...";
   MI_COPY_TXT  : aliased constant String := "Copy Page Text";
   MI_CLOSE_TXT : aliased constant String := "Close";
   MI_SIDE_TXT  : aliased constant String := "Show Sidebar";
   MI_BKM_TXT   : aliased constant String := "Toggle Bookmark";
   MI_FIT_TXT   : aliased constant String := "Fit Width / Page";
   MI_ZIN_TXT   : aliased constant String := "Zoom In";
   MI_ZOUT_TXT  : aliased constant String := "Zoom Out";
   MI_PREV_TXT  : aliased constant String := "Previous Page";
   MI_NEXT_TXT  : aliased constant String := "Next Page";
   MI_FIND_TXT  : aliased constant String := "Find in Document";

   Chord_Ctrl_O : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.O);
   Chord_Ctrl_C : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.C);
   Chord_Ctrl_F : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.F);
   Chord_Ctrl_Q : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   Chord_Left   : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Left);
   Chord_Right  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Right);
   Chord_Slash  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Slash);
   Chord_B      : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.B);

   --  Dedicated paper-ink palette (always dark ink on white paper in Light & Dark themes)
   Paper_Sheet_Bg   : constant UI.Color := 16#FFFF_FFFF#;
   Paper_Heading    : constant UI.Color := 16#FF0F_172A#;
   Paper_Subheading : constant UI.Color := 16#FF1D_4E5C#;
   Paper_Body       : constant UI.Color := 16#FF1E_293B#;
   Paper_Muted      : constant UI.Color := 16#FF64_748B#;
   Paper_Border     : constant UI.Color := 16#FF94_A3B8#;
   Paper_Rule       : constant UI.Color := 16#FFCB_D5E1#;
   Paper_Panel_Bg   : constant UI.Color := 16#FFF8_FAFC#;
   Paper_Code_Bg    : constant UI.Color := 16#FFF1_F5F9#;
   Paper_Hdr_Bg     : constant UI.Color := 16#FFEE_F2F6#;
   Paper_Arrow      : constant UI.Color := 16#FF47_5569#;
   Paper_Hit_Bg     : constant UI.Color := 16#FFFE_F08A#;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl     : Menus.Model;
      Has_Doc : constant Boolean := V.Model.Doc /= null;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_FILE_TXT'Access, Mnemonic => 'F');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Menus (3) := (Caption => M_GO_TXT'Access, Mnemonic => 'G');
      Mdl.Item_Count := 11;
      Mdl.Items (1) :=
        (Parent => 1, Caption => MI_OPEN_TXT'Access, Hint => Chord_Ctrl_O,
         Mnemonic => 'O', Command => CMD_OPEN, others => <>);
      Mdl.Items (2) :=
        (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => Chord_Ctrl_C,
         Mnemonic => 'C', Command => CMD_COPY, Enabled => Has_Doc, Separator => True, others => <>);
      Mdl.Items (3) :=
        (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => Chord_Ctrl_Q,
         Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) :=
        (Parent => 2, Caption => MI_SIDE_TXT'Access, Mnemonic => 'S',
         Command => CMD_SIDEBAR, Checked => V.Model.Sidebar_Open, Enabled => Has_Doc, others => <>);
      Mdl.Items (5) :=
        (Parent => 2, Caption => MI_BKM_TXT'Access, Hint => Chord_B,
         Mnemonic => 'B', Command => CMD_BOOKMARK, Enabled => Has_Doc, Separator => True, others => <>);
      Mdl.Items (6) :=
        (Parent => 2, Caption => MI_FIT_TXT'Access, Mnemonic => 'F',
         Command => CMD_FIT, Enabled => Has_Doc, others => <>);
      Mdl.Items (7) :=
        (Parent => 2, Caption => MI_ZIN_TXT'Access, Mnemonic => 'I',
         Command => CMD_ZIN, Enabled => Has_Doc, others => <>);
      Mdl.Items (8) :=
        (Parent => 2, Caption => MI_ZOUT_TXT'Access, Mnemonic => 'O',
         Command => CMD_ZOUT, Enabled => Has_Doc, others => <>);
      Mdl.Items (9) :=
        (Parent => 3, Caption => MI_PREV_TXT'Access, Hint => Chord_Left,
         Mnemonic => 'P', Command => CMD_PREV, Enabled => Has_Doc, others => <>);
      Mdl.Items (10) :=
        (Parent => 3, Caption => MI_NEXT_TXT'Access, Hint => Chord_Right,
         Mnemonic => 'N', Command => CMD_NEXT, Enabled => Has_Doc, Separator => True, others => <>);
      Mdl.Items (11) :=
        (Parent => 3, Caption => MI_FIND_TXT'Access, Hint => Chord_Ctrl_F,
         Mnemonic => 'F', Command => CMD_FIND, Enabled => Has_Doc, others => <>);
      return Mdl;
   end Build_Menu_Model;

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
            if Ok then
               return I;
            end if;
         end;
      end loop;
      return 0;
   end Find_CI;

   procedure Load_Icons (V : in out View_State) is
      procedure Load_TB (Slot : Toolbar_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, V.Toolbar_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Toolbar_Icons (Slot));
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, V.Hero_Icons (Slot), St);
         if St /= Codec.OK then
            Icons.Clear (V.Hero_Icons (Slot));
         end if;
      end Load_Hero;

      St_Empty : Codec.Decode_Status;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Load_TB   (Icon_Open,      Stock.Files);
      Load_TB   (Icon_Sidebar,   Stock.Sidebar);
      Load_TB   (Icon_Bookmark,  Stock.Bookmark);
      Load_TB   (Icon_Copy,      Stock.Clipboard);
      Load_Hero (Hero_Pdf,       Stock.File_Pdf);
      Load_Hero (Hero_Reference, Stock.Reference);
      Load_Hero (Hero_Md,        Stock.File_Md);
      Load_Hero (Hero_Bookmark,  Stock.Bookmark);
      Load_Hero (Hero_Lock,      Stock.Lock);
      Load_Hero (Hero_Warning,   Stock.Warning);
      Catalogs.Load (Icon_Catalog, Stock.Docs, V.Empty_Icon, St_Empty);
      if St_Empty /= Codec.OK then
         Icons.Clear (V.Empty_Icon);
      end if;
   end Load_Icons;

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

   procedure Set_Notice (V : in out View_State; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, V.Notice'Length);
   begin
      V.Notice := [others => ' '];
      V.Notice_Len := N;
      if N > 0 then
         V.Notice (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := True) is
      Acc : Boolean := False;
   begin
      Load_Icons (V);
      DM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.Split_Sized := False;
      V.Search_Focus := False;
      V.Outline_Scroll := 0;
      V.Outline_Hit_Cnt := 0;
      V.Bookmarks_Scroll := 0;
      V.Info_Scroll := 0;
      V.Notice_Len := 0;
      V.Activate_Help_ID := Ctrls.NO_CONTROL;
      Tips_Pk.Clear (V.Tips);
      LE.Initialize (V.Search_Edit, "", Acc);
      pragma Unreferenced (Acc);
   end Initialize;

   procedure Sync_Search_Edit_From_Model (V : in out View_State) is
      Acc : Boolean := False;
   begin
      if not V.Search_Focus and then LE.Content (V.Search_Edit) /= DM.Search_Str (V.Model) then
         LE.Initialize (V.Search_Edit, DM.Search_Str (V.Model), Acc);
         pragma Unreferenced (Acc);
      end if;
   end Sync_Search_Edit_From_Model;

   procedure Toggle_Fit_Zoom (V : in out View_State) is
   begin
      if V.Model.Zoom = DM.Zoom_Fit_Width then
         DM.Set_Zoom (V.Model, DM.Zoom_Fit_Page);
      else
         DM.Set_Zoom (V.Model, DM.Zoom_Fit_Width);
      end if;
   end Toggle_Fit_Zoom;

   ----------------------------------------------------------------------------
   --  Proportional-Font Outline TOC Pane (Word-Wrapping, Zero Truncation)
   ----------------------------------------------------------------------------
   procedure Draw_Disclosure
     (C        : UI.Canvas;
      CX, CY   : Natural;
      Expanded : Boolean;
      Ink      : UI.Color)
   is
   begin
      if Expanded then
         UI.Fill_Rect (C, (CX - 3, CY - 1, 7, 1), Ink);
         UI.Fill_Rect (C, (CX - 2, CY,     5, 1), Ink);
         UI.Fill_Rect (C, (CX - 1, CY + 1, 3, 1), Ink);
         UI.Fill_Rect (C, (CX,     CY + 2, 1, 1), Ink);
      else
         UI.Fill_Rect (C, (CX - 1, CY - 3, 1, 7), Ink);
         UI.Fill_Rect (C, (CX,     CY - 2, 1, 5), Ink);
         UI.Fill_Rect (C, (CX + 1, CY - 1, 1, 3), Ink);
         UI.Fill_Rect (C, (CX + 2, CY,     1, 1), Ink);
      end if;
   end Draw_Disclosure;

   procedure Split_Two_Lines
     (Text    : String;
      Max_W   : Natural;
      L1_Last : out Natural;
      L2_First : out Positive;
      Two     : out Boolean)
   is
      Best : Natural := Text'First;
      Cur  : Natural := Text'First;
   begin
      Two := False;
      L1_Last := Text'Last;
      L2_First := Text'First;
      if Text'Length = 0 or else UI.UI_Text_Width (Text) <= Max_W then
         return;
      end if;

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
               if UI.UI_Text_Width (Text (Text'First .. Cand)) <= Max_W then
                  Best := Cand;
                  Cur := Word_End + 1;
               else
                  if Best = Text'First then
                     while Best < Cand
                       and then UI.UI_Text_Width (Text (Text'First .. Best + 1)) <= Max_W
                     loop
                        Best := Best + 1;
                     end loop;
                  end if;
                  exit;
               end if;
            end;
         end;
      end loop;

      L1_Last := Best;
      L2_First := Best + 1;
      while L2_First <= Text'Last and then Text (L2_First) = ' ' loop
         L2_First := L2_First + 1;
      end loop;
      Two := L2_First <= Text'Last;
   end Split_Two_Lines;

   procedure Draw_Outline_Pane
     (V      : in out View_State;
      C      : UI.Canvas;
      Map    : in out Ctrls.Control_Map;
      Box    : UI.Rect;
      Colors : UI.Theme)
   is
      Dark       : constant Boolean := UI.Is_Dark_Theme (Colors);
      Header_H   : constant Natural := 24;
      Inner      : constant UI.Rect :=
        (Box.x + 1, Box.y + 1, UI.Sub_Clamp (Box.w, 2), UI.Sub_Clamp (Box.h, 2));
      List_Rect  : constant UI.Rect :=
        (Inner.x, Inner.y + Header_H, Inner.w, UI.Sub_Clamp (Inner.h, Header_H));
      Sel_Bg     : constant UI.Color :=
        (if Dark then UI.Blend (Colors.accent, Colors.field, 72)
         else UI.Blend (Colors.accent, Colors.field, 38));
      Row_Alt    : constant UI.Color :=
        (if Dark then UI.Blend (Colors.panel, Colors.field, 90)
         else UI.Blend (Colors.panel, Colors.field, 70));
      Pg_Col_W   : constant Natural := 28;
      Hidden_D   : Natural := Natural'Last;
      Total_H    : Natural := 0;
      Cur_Y_Rel  : Natural := 0;
      Row_Num    : Natural := 0;
      List_Clip  : constant UI.Canvas := UI.With_Clip (C, List_Rect);
   begin
      V.Outline_Area := Inner;
      V.Outline_Hit_Cnt := 0;
      if UI.Is_Empty (Inner) then
         return;
      end if;

      UI.Draw_Sunken_Box (C, Box, Colors.field, Colors);
      Ctrls.Add_Surface (Map, ID_OUTL_SURF, Inner);

      --  Crisp proportional header strip
      UI.Fill_Rect (C, (Inner.x, Inner.y, Inner.w, Header_H), Colors.panel);
      UI.Fill_Rect (C, (Inner.x, Inner.y + Header_H - 1, Inner.w, 1), Colors.edge);
      UI.Draw_Emphasis_Text_Transparent
        (UI.With_Clip (C, (Inner.x, Inner.y, Inner.w, Header_H)),
         Inner.x + 8, Inner.y + 4, "Section", Colors.muted);
      declare
         Pg_Hdr : constant String := "Pg";
         Pg_W   : constant Natural := UI.Emphasis_Text_Width (Pg_Hdr);
      begin
         UI.Draw_Emphasis_Text_Transparent
           (UI.With_Clip (C, (Inner.x, Inner.y, Inner.w, Header_H)),
            Inner.x + UI.Sub_Clamp (Inner.w, Pg_W + 8), Inner.y + 4, Pg_Hdr, Colors.muted);
      end;

      if V.Model.Doc = null or else V.Model.Doc.Outline_Count = 0 then
         UI.Draw_UI_Text_Transparent
           (List_Clip, List_Rect.x + 10, List_Rect.y + 10, "No outline headings.", Colors.muted);
         return;
      end if;

      --  First pass: measure total content height to clamp Outline_Scroll
      for I in 1 .. V.Model.Doc.Outline_Count loop
         declare
            Item : CD.Outline_Item renames V.Model.Doc.Outline (I);
         begin
            if Item.Depth <= Hidden_D then
               Hidden_D := Natural'Last;
               declare
                  Title   : constant String := CD.Outline_Title (Item);
                  Indent  : constant Natural := Item.Depth * 14;
                  Text_W  : constant Natural :=
                    UI.Sub_Clamp (Inner.w, 8 + Indent + 14 + Pg_Col_W + 8);
                  L1_Last : Natural;
                  L2_F    : Positive;
                  Two     : Boolean;
               begin
                  Split_Two_Lines (Title, Text_W, L1_Last, L2_F, Two);
                  Total_H := Total_H + (if Two then 38 else 24);
               end;
               if Item.Expandable and then not Item.Expanded then
                  Hidden_D := Item.Depth;
               end if;
            end if;
         end;
      end loop;

      declare
         Max_Scr : constant Natural :=
           (if Total_H > List_Rect.h then Total_H - List_Rect.h else 0);
      begin
         V.Outline_Scroll := Natural'Min (V.Outline_Scroll, Max_Scr);
      end;

      --  Second pass: render visible rows with word-wrap and record exact hit bounds
      Hidden_D := Natural'Last;
      for I in 1 .. V.Model.Doc.Outline_Count loop
         declare
            Item : CD.Outline_Item renames V.Model.Doc.Outline (I);
         begin
            if Item.Depth <= Hidden_D then
               Hidden_D := Natural'Last;
               declare
                  Title   : constant String := CD.Outline_Title (Item);
                  Indent  : constant Natural := Item.Depth * 14;
                  Tog_X   : constant Natural := List_Rect.x + 8 + Indent;
                  Text_X  : constant Natural := Tog_X + 14;
                  Text_W  : constant Natural :=
                    UI.Sub_Clamp (List_Rect.w, 8 + Indent + 14 + Pg_Col_W + 8);
                  L1_Last : Natural;
                  L2_F    : Positive;
                  Two     : Boolean;
                  Row_H   : Natural;
               begin
                  Split_Two_Lines (Title, Text_W, L1_Last, L2_F, Two);
                  Row_H := (if Two then 38 else 24);
                  Row_Num := Row_Num + 1;

                  if Cur_Y_Rel + Row_H > V.Outline_Scroll
                    and then Cur_Y_Rel < V.Outline_Scroll + List_Rect.h
                  then
                     declare
                        SY   : constant Integer :=
                          Integer (List_Rect.y) + Integer (Cur_Y_Rel) - Integer (V.Outline_Scroll);
                        RY   : constant Natural := (if SY >= 0 then Natural (SY) else 0);
                        Sel  : constant Boolean := I = V.Model.Selected_Outl;
                        Pg_S : constant String := Trim_Nat (Item.Target_Page);
                        Pg_W : constant Natural := UI.UI_Text_Width (Pg_S);
                     begin
                        if SY >= Integer (List_Rect.y) then
                           if Sel then
                              UI.Fill_Rect (List_Clip, (List_Rect.x, RY, List_Rect.w, Row_H), Sel_Bg);
                              UI.Fill_Rect (List_Clip, (List_Rect.x, RY + 1, 3, UI.Sub_Clamp (Row_H, 2)), Colors.accent);
                           elsif Row_Num mod 2 = 0 then
                              UI.Fill_Rect (List_Clip, (List_Rect.x, RY, List_Rect.w, Row_H), Row_Alt);
                           end if;

                           if Item.Expandable then
                              Draw_Disclosure (List_Clip, Tog_X + 4, RY + 12, Item.Expanded, Colors.muted);
                           end if;

                           if Two then
                              UI.Draw_UI_Text_Transparent
                                (List_Clip, Text_X, RY + 3, Title (Title'First .. L1_Last), Colors.text);
                              UI.Draw_UI_Text_Transparent
                                (List_Clip, Text_X, RY + 19, Title (L2_F .. Title'Last), Colors.text);
                           else
                              UI.Draw_UI_Text_Transparent
                                (List_Clip, Text_X, RY + 4, Title, Colors.text);
                           end if;

                           UI.Draw_UI_Text_Transparent
                             (List_Clip,
                              List_Rect.x + UI.Sub_Clamp (List_Rect.w, Pg_W + 8),
                              RY + 4, Pg_S, Colors.muted);

                           if V.Outline_Hit_Cnt < V.Outline_Hits'Last then
                              V.Outline_Hit_Cnt := V.Outline_Hit_Cnt + 1;
                              V.Outline_Hits (V.Outline_Hit_Cnt) :=
                                (Item_Idx => I,
                                 Row_Rect => (List_Rect.x, RY, List_Rect.w, Row_H),
                                 Toggle_X => Tog_X);
                           end if;
                        end if;
                     end;
                  end if;
                  Cur_Y_Rel := Cur_Y_Rel + Row_H;
               end;

               if Item.Expandable and then not Item.Expanded then
                  Hidden_D := Item.Depth;
               end if;
            end if;
         end;
      end loop;
   end Draw_Outline_Pane;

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
                  UI.Fill_Rect
                    (C,
                     ((if X + Prefix_W > 0 then X + Prefix_W - 1 else 0),
                      (if Y > 0 then Y - 1 else 0),
                      Match_W + 2, 17),
                     Paper_Hit_Bg);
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

   procedure Draw_Wrapped_Heading
     (C     : UI.Canvas;
      X     : Natural;
      Y     : in out Natural;
      Max_W : Natural;
      Max_Y : Natural;
      Text  : String;
      Ink   : UI.Color)
   is
      Line_H : constant Natural :=
        UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size) + 2;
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
                     if UI.Styled_Text_Width
                          (Text (Pos .. Cand), UI.Emphasis_Face, UI.Heading_Size) <= Max_W
                     then
                        Best_End := Cand;
                        Cur := Word_End + 1;
                     else
                        if Best_End = Pos then
                           while Best_End < Cand
                             and then UI.Styled_Text_Width
                               (Text (Pos .. Best_End + 1), UI.Emphasis_Face, UI.Heading_Size) <= Max_W
                           loop
                              Best_End := Best_End + 1;
                           end loop;
                        end if;
                        exit;
                     end if;
                  end;
               end;
            end loop;

            UI.Draw_Styled_Text_Transparent
              (C, X, Y, Text (Pos .. Best_End), Ink, UI.Emphasis_Face, UI.Heading_Size);
            Y := Y + Line_H;
            Pos := Best_End + 1;
         end;
      end loop;
      Y := Y + 8;
   end Draw_Wrapped_Heading;

   procedure Draw_Diagram_Block
     (C     : UI.Canvas;
      X     : Natural;
      Y     : in out Natural;
      Max_W : Natural;
      Max_Y : Natural;
      Spec  : String)
   is
      Box_H : constant Natural := 82;
      Pipe  : Natural := 0;
   begin
      if Y + Box_H > Max_Y or else Max_W < 120 then
         return;
      end if;
      for I in Spec'Range loop
         if Spec (I) = '|' then
            Pipe := I;
            exit;
         end if;
      end loop;

      declare
         Title : constant String :=
           (if Pipe > Spec'First then Spec (Spec'First .. Pipe - 1) else "Pipeline");
         Flow  : constant String :=
           (if Pipe > 0 and then Pipe < Spec'Last then Spec (Pipe + 1 .. Spec'Last) else Spec);
         TW    : constant Natural := UI.Emphasis_Text_Width (Title);
         BW    : constant Natural := Natural'Min (Max_W, 500);
         BX    : constant Natural := X + (if Max_W > BW then (Max_W - BW) / 2 else 0);
         Nodes : array (1 .. 3) of String (1 .. 32) := [others => [others => ' ']];
         NLens : array (1 .. 3) of Natural := [others => 0];
         NCnt  : Natural := 0;
         P     : Natural := Flow'First;
      begin
         while P <= Flow'Last and then NCnt < 3 loop
            while P <= Flow'Last and then Flow (P) = ' ' loop
               P := P + 1;
            end loop;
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
                  while Last_C >= P and then Flow (Last_C) = ' ' loop
                     Last_C := Last_C - 1;
                  end loop;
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

         UI.Fill_Rect (C, (BX, Y, BW, Box_H), Paper_Panel_Bg);
         UI.Stroke_Rect (C, (BX, Y, BW, Box_H), Paper_Border, Paper_Sheet_Bg);
         UI.Draw_Emphasis_Text_Transparent
           (C, BX + (if BW > TW then (BW - TW) / 2 else 8), Y + 10, Title, Paper_Heading);

         if NCnt > 0 then
            declare
               Arrow_W : constant Natural := (if BW >= 380 then 26 else 18);
               Pad_In  : constant Natural := (if BW >= 380 then 14 else 8);
               Total_A : constant Natural := (NCnt - 1) * Arrow_W;
               Slot_W  : constant Natural :=
                 (if BW > 2 * Pad_In + Total_A then (BW - 2 * Pad_In - Total_A) / NCnt else 32);
               SY      : constant Natural := Y + 38;
               SH      : constant Natural := 30;
            begin
               for I in 1 .. NCnt loop
                  declare
                     SX      : constant Natural := BX + Pad_In + (I - 1) * (Slot_W + Arrow_W);
                     Lbl     : constant String := Nodes (I) (1 .. NLens (I));
                     LW      : constant Natural := UI.UI_Text_Width (Lbl);
                     Box_Clp : constant UI.Canvas :=
                       UI.With_Clip (C, (SX + 2, SY + 2, UI.Sub_Clamp (Slot_W, 4), UI.Sub_Clamp (SH, 4)));
                  begin
                     UI.Fill_Rect (C, (SX, SY, Slot_W, SH), Paper_Sheet_Bg);
                     UI.Stroke_Rect (C, (SX, SY, Slot_W, SH), Paper_Muted, Paper_Sheet_Bg);
                     UI.Draw_UI_Text_Transparent
                       (Box_Clp, SX + (if Slot_W > LW then (Slot_W - LW) / 2 else 4),
                        SY + 7, Lbl, Paper_Body);
                     if I < NCnt and then Arrow_W >= 14 then
                        declare
                           AX : constant Natural := SX + Slot_W + 3;
                           AY : constant Natural := SY + SH / 2;
                        begin
                           UI.Fill_Rect (C, (AX, AY, Arrow_W - 8, 2), Paper_Arrow);
                           UI.Fill_Rect (C, (AX + Arrow_W - 10, AY - 3, 2, 8), Paper_Arrow);
                           UI.Fill_Rect (C, (AX + Arrow_W - 8, AY - 2, 2, 6), Paper_Arrow);
                           UI.Fill_Rect (C, (AX + Arrow_W - 6, AY - 1, 2, 4), Paper_Arrow);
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
      Query     : String)
   is
      Row_H : constant Natural := 24;
      TW    : constant Natural := Natural'Min (Max_W, 540);
      TX    : constant Natural := X + (if Max_W > TW then (Max_W - TW) / 2 else 0);
      Cols  : array (1 .. 3) of String (1 .. 48) := [others => [others => ' ']];
      CLens : array (1 .. 3) of Natural := [others => 0];
      CCnt  : Natural := 0;
      P     : Natural := Spec'First;
   begin
      if Y + Row_H > Max_Y or else TW < 60 then
         return;
      end if;
      while P <= Spec'Last and then CCnt < 3 loop
         if Spec (P) = '|' then
            P := P + 1;
         end if;
         while P <= Spec'Last and then Spec (P) = ' ' loop
            P := P + 1;
         end loop;
         exit when P > Spec'Last;
         declare
            Stop : Natural := Spec'Last + 1;
         begin
            for K in P .. Spec'Last loop
               if Spec (K) = '|' then
                  Stop := K;
                  exit;
               end if;
            end loop;
            declare
               Last_C : Natural := Stop - 1;
            begin
               while Last_C >= P and then Spec (Last_C) = ' ' loop
                  Last_C := Last_C - 1;
               end loop;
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
      if CCnt = 0 then
         return;
      end if;

      UI.Fill_Rect
        (C, (TX, Y, TW, Row_H),
         (if Is_Header then Paper_Hdr_Bg else Paper_Sheet_Bg));
      UI.Stroke_Rect (C, (TX, Y, TW, Row_H), Paper_Border, Paper_Border);
      declare
         CW : constant Natural := TW / CCnt;
      begin
         for I in 1 .. CCnt loop
            declare
               CX       : constant Natural := TX + (I - 1) * CW;
               Txt      : constant String := Cols (I) (1 .. CLens (I));
               Cell_Clp : constant UI.Canvas :=
                 UI.With_Clip (C, (CX + 2, Y + 1, UI.Sub_Clamp (CW, 4), UI.Sub_Clamp (Row_H, 2)));
            begin
               if I > 1 then
                  UI.Fill_Rect (C, (CX, Y, 1, Row_H), Paper_Rule);
               end if;
               if Is_Header then
                  UI.Draw_Emphasis_Text_Transparent (Cell_Clp, CX + 6, Y + 4, Txt, Paper_Heading);
               else
                  Draw_Highlighted_Line (Cell_Clp, CX + 6, Y + 4, Txt, Query, Paper_Body);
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
      Dark       : constant Boolean := UI.Is_Dark_Theme (Colors);
      Mat_Bg     : constant UI.Color := (if Dark then 16#FF1B_212A# else 16#FFCF_D7E0#);
      Shadow_Out : constant UI.Color := (if Dark then 16#FF0E_1218# else 16#FFB5_C0CC#);
      Shadow_In  : constant UI.Color := (if Dark then 16#FF09_0C11# else 16#FFA4_B2C0#);
      Paper_W    : Natural;
      Paper_H    : Natural;
      Paper_X    : Natural;
      Paper_Y    : Natural;
      Query      : constant String := DM.Search_Str (M);
   begin
      if UI.Is_Empty (Stage) then
         return;
      end if;

      --  Recessed desk mat adapted cleanly to Light & Dark themes
      UI.Fill_Rect (C, Stage, Mat_Bg);
      UI.Stroke_Rect (C, Stage, Colors.edge, Colors.highlight);

      if M.Doc = null or else M.Doc.Page_Count = 0 then
         return;
      end if;

      declare
         Pad_Outer_X : constant Natural := (if Stage.w >= 460 then 36 else 20);
         Pad_Outer_Y : constant Natural := (if Stage.h >= 340 then 28 else 16);
         Avail_W     : constant Natural := UI.Sub_Clamp (Stage.w, Pad_Outer_X);
         Avail_H     : constant Natural := UI.Sub_Clamp (Stage.h, Pad_Outer_Y);
         Base_W      : constant Natural := Natural'Min (Avail_W, 640);
      begin
         if Avail_W < 80 or else Avail_H < 80 then
            return;
         end if;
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
      UI.Fill_Rect (C, (Paper_X + 5, Paper_Y + 6, Paper_W, Paper_H), Shadow_Out);
      UI.Fill_Rect (C, (Paper_X + 3, Paper_Y + 3, Paper_W, Paper_H), Shadow_In);
      --  Crisp white paper sheet
      UI.Fill_Rect (C, (Paper_X, Paper_Y, Paper_W, Paper_H), Paper_Sheet_Bg);
      UI.Stroke_Rect (C, (Paper_X, Paper_Y, Paper_W, Paper_H), Paper_Border, UI.Color (16#FFE2_E8F0#));

      --  Render current page display list inside clipped paper bounds
      declare
         P              : CD.Page_Data renames M.Doc.Pages (M.Current_Page);
         Pad_X          : constant Natural :=
           (if Paper_W >= 540 then 44 elsif Paper_W >= 400 then 26 else 16);
         Cur_X          : constant Natural := Paper_X + Pad_X;
         Max_W          : constant Natural :=
           (if Paper_W > 2 * Pad_X then Paper_W - 2 * Pad_X else UI.Sub_Clamp (Paper_W, 16));
         Cur_Y          : Natural := Paper_Y + 24;
         Max_Y          : constant Natural := Paper_Y + UI.Sub_Clamp (Paper_H, 34);
         Clip           : constant UI.Canvas :=
           UI.With_Clip
             (C, (Paper_X + 4, Paper_Y + 4,
                  UI.Sub_Clamp (Paper_W, 8), UI.Sub_Clamp (Paper_H, 8)));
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
                           Cur_Y, Txt, Paper_Muted);
                        Cur_Y := Cur_Y + 26;
                     end;
                  when CD.Elem_Heading =>
                     Draw_Wrapped_Heading (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, Paper_Heading);
                  when CD.Elem_Subheading =>
                     UI.Draw_Emphasis_Text_Transparent (Clip, Cur_X, Cur_Y, Txt, Paper_Subheading);
                     Cur_Y := Cur_Y + 24;
                  when CD.Elem_Paragraph =>
                     Draw_Wrapped_Paragraph (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, Query, Paper_Body);
                  when CD.Elem_Code =>
                     UI.Fill_Rect (Clip, (Cur_X, Cur_Y, Max_W, 26), Paper_Code_Bg);
                     UI.Stroke_Rect (Clip, (Cur_X, Cur_Y, Max_W, 26), Paper_Rule, Paper_Sheet_Bg);
                     UI.Draw_Code_Text_Transparent (Clip, Cur_X + 10, Cur_Y + 5, Txt, Paper_Heading);
                     Cur_Y := Cur_Y + 34;
                  when CD.Elem_Diagram_Box =>
                     Draw_Diagram_Block (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt);
                  when CD.Elem_Table_Header =>
                     Draw_Table_Line (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, True, Query);
                     Prev_Was_Table := True;
                  when CD.Elem_Table_Row =>
                     Draw_Table_Line (Clip, Cur_X, Cur_Y, Max_W, Max_Y, Txt, False, Query);
                     Prev_Was_Table := True;
                  when CD.Elem_Box | CD.Elem_Line =>
                     null;
               end case;
            end;
         end loop;

         --  Centered page number footer on sheet
         declare
            Foot : constant String := "- " & Trim_Nat (M.Current_Page) & " -";
            FW   : constant Natural := UI.UI_Text_Width (Foot);
         begin
            UI.Draw_UI_Text_Transparent
              (Clip, Paper_X + (if Paper_W > FW then (Paper_W - FW) / 2 else 8),
               Paper_Y + UI.Sub_Clamp (Paper_H, 24), Foot, Paper_Muted);
         end;
      end;
   end Draw_Paper_Stage;

   ----------------------------------------------------------------------------
   --  Main Declarative Render (CuBit.UI.Boxes + Boxes.Render)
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
      Menu_Rect   : constant UI.Rect := (Full.x, Full.y, Full.w, Natural'Min (MENU_HEIGHT, Full.h));
      Body_Bounds : constant UI.Rect :=
        (Full.x,
         Full.y + Menu_Rect.h,
         Full.w,
         UI.Sub_Clamp (Full.h, Menu_Rect.h));
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Has_Doc     : constant Boolean := V.Model.Doc /= null and then V.Model.Doc.Page_Count > 0;
      Total_P     : constant Natural := (if Has_Doc then V.Model.Doc.Page_Count else 0);
      Bookmarked  : constant Boolean :=
        Has_Doc and then DM.Is_Page_Bookmarked (V.Model, V.Model.Current_Page);
      Search_Active : constant Boolean := V.Model.Search_Len > 0;
      No_Matches    : constant Boolean := Has_Doc and then Search_Active and then V.Model.Hit_Count = 0;
      Has_Alert     : constant Boolean := No_Matches or else V.Model.Parse_Error;
      Wrap_Toolbar  : constant Boolean :=
        Body_Bounds.w < 960
        or else (Search_Active and then Body_Bounds.w < 1040)
        or else (Has_Alert and then Body_Bounds.w < 1100);
      Split_Avail : constant Natural := UI.Sub_Clamp (Body_Bounds.w, 2 * Metrics.Space_M);
      Min_Left    : constant Natural := 230;
      Min_Right   : constant Natural := 340;
      Split_Pos   : Natural;
      Modal_Now   : Boolean;
      Ignored_B   : Boolean;
      pragma Unreferenced (Ignored_B);
   begin
      Action := Action_None;
      Load_Icons (V);
      Sync_Search_Edit_From_Model (V);

      --  Pull retained drag/scroll/button interactions before clearing Map.
      if BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split_Pos) then
         V.Split_Sized := True;
      end if;
      Ignored_B := BR.Pull_Value (Map, ID_BKM_SCROLL, V.Bookmarks_Scroll);
      Ignored_B := BR.Pull_Value (Map, ID_INFO_SCROLL, V.Info_Scroll);

      if BR.Was_Clicked (Map, ID_BTN_FIT) and then Has_Doc then
         Toggle_Fit_Zoom (V);
         Clear_Notice (V);
         Action := Action_Reading_Changed;
      end if;
      if BR.Was_Clicked (Map, ID_BTN_SEARCH_CLR) then
         declare
            Acc : Boolean := False;
         begin
            LE.Initialize (V.Search_Edit, "", Acc);
            pragma Unreferenced (Acc);
         end;
         V.Search_Focus := False;
         DM.Set_Search (V.Model, "");
         Clear_Notice (V);
         Action := Action_Reading_Changed;
      end if;
      if BR.Was_Clicked (Map, ID_BTN_EMPTY_OPEN) then
         Action := Action_Open_File;
      end if;
      if Has_Doc and then V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Bookmarks then
         for I in 1 .. V.Model.Bookmark_Count loop
            if BR.Was_Clicked (Map, ID_BKM_ITEM_BASE + Ctrls.Control_ID (I - 1)) then
               DM.Goto_Page (V.Model, V.Model.Bookmarks (I).Page_Num);
               Clear_Notice (V);
               Action := Action_Reading_Changed;
            end if;
         end loop;
      end if;

      Ctrls.Clear (Map);
      Tips_Pk.Clear (V.Tips);
      UI.Fill_Rect (C, Full, Colors.face);

      if Body_Bounds.w < 480 or else Body_Bounds.h < 240 then
         UI.Draw_UI_Text_Transparent
           (C, Body_Bounds.x + 16, Body_Bounds.y + 16,
            "Enlarge window to view documents.", Colors.muted);
         return;
      end if;

      if not V.Split_Sized and then Split_Avail > Min_Left + Min_Right + 7 then
         V.Split_Pos := (Split_Avail * 27) / 100;
         V.Split_Sized := True;
      end if;
      Split_Pos := V.Split_Pos;
      if Split_Avail > Min_Right + 7 then
         Split_Pos := Natural'Max (Min_Left, Natural'Min (Split_Pos, Split_Avail - Min_Right - 7));
      end if;

      -------------------------------------------------------------------------
      --  Build Declarative CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         ----------------------------------------------------------------------
         --  1. Top Toolbar (Responsive Flow_Row when narrow, single row wide)
         ----------------------------------------------------------------------
         B.Begin_Toolbar (V.Layout, Spacing => Metrics.Space_S);
            if Wrap_Toolbar then
               B.Begin_Flow_Row
                 (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                  Align => B.Align_Center, Width_Growth => B.Fill);
            end if;

            BR.Add_Icon_Button
              (V.Layout, "Open", ID_BTN_OPEN,
               Icon_Slot => Toolbar_Slot (Icon_Open),
               Icon_Size => 16,
               Shortcut  => (if Wrap_Toolbar then Keys.No_Chord else Chord_Ctrl_O),
               Accessible_Name => "Open document");

            BR.Add_Icon_Button
              (V.Layout, "Sidebar", ID_BTN_OUTLINE,
               Icon_Slot => Toolbar_Slot (Icon_Sidebar),
               Icon_Size => 16,
               Enabled   => Has_Doc,
               Selected  => False,
               Accessible_Name => "Toggle sidebar");

            --  Unified 3D-beveled Page Spinner (replaces hand-rolled < Page X/N > triad)
            B.Add_Spinner
              (V.Layout,
               Value_Text =>
                 (if Has_Doc
                  then "Page " & Trim_Nat (V.Model.Current_Page) & " / " & Trim_Nat (Total_P)
                  else "No pages"),
               Id         => ID_PAGE_SPINNER,
               Can_Down   => Has_Doc and then V.Model.Current_Page > 1,
               Can_Up     => Has_Doc and then V.Model.Current_Page < Total_P,
               Enabled    => Has_Doc,
               Width      => 106,
               Accessible_Name => "Page navigation");

            --  Unified 3D-beveled Zoom Spinner (replaces hand-rolled [-] [v] [+] triad)
            B.Add_Spinner
              (V.Layout,
               Value_Text => DM.Zoom_Label (V.Model.Zoom),
               Id         => ID_ZOOM_SPINNER,
               Can_Down   => Has_Doc and then V.Model.Zoom > DM.Zoom_Mode'First,
               Can_Up     => Has_Doc and then V.Model.Zoom < DM.Zoom_Mode'Last,
               Enabled    => Has_Doc,
               Width      => 102,
               Accessible_Name => "Zoom level");

            B.Add_Button
              (V.Layout, "Fit", ID_BTN_FIT,
               Enabled  => Has_Doc,
               Selected => Has_Doc and then V.Model.Zoom in DM.Zoom_Fit_Width | DM.Zoom_Fit_Page);

            BR.Add_Icon_Button
              (V.Layout, (if Bookmarked then "Saved" else "Bookmark"), ID_BTN_BKM,
               Icon_Slot => Toolbar_Slot (Icon_Bookmark),
               Icon_Size => 16,
               Enabled   => Has_Doc,
               Selected  => Bookmarked,
               Accessible_Name => "Toggle page bookmark");

            BR.Add_Icon_Button
              (V.Layout, "Copy", ID_BTN_COPY,
               Icon_Slot => Toolbar_Slot (Icon_Copy),
               Icon_Size => 16,
               Enabled   => Has_Doc,
               Accessible_Name => "Copy page text");

            --  Live Search input slot
            B.Add_Block
              (V.Layout, ID_SEARCH_EDIT,
               B.Expand_Hint (Minimum => 124, Preferred => 176),
               B.Fixed_Hint (Metrics.Default_Input_Height));

            --  Exception badge strictly when search yields zero matches;
            --  otherwise quiet match count + Clear button when search is active.
            if No_Matches then
               B.Add_Badge (V.Layout, "No Matches", B.Badge_Danger);
               B.Add_Button (V.Layout, "Clear", ID_BTN_SEARCH_CLR, Tone => B.Button_Quiet);
            elsif Has_Doc and then Search_Active then
               B.Add_Label
                 (V.Layout,
                  Trim_Nat (V.Model.Current_Hit) & "/" & Trim_Nat (V.Model.Hit_Count),
                  B.Muted_Text);
               B.Add_Button (V.Layout, "Clear", ID_BTN_SEARCH_CLR, Tone => B.Button_Quiet);
            end if;

            --  Exception badge strictly on parse error
            if V.Model.Parse_Error then
               B.Add_Badge (V.Layout, "Parse Error", B.Badge_Danger);
            end if;

            B.Add_Context_Help
              (V.Layout, ID_HELP_VIEWER,
               Title => "Document & PDF Viewer",
               Text  => "Read-only viewer for PDF, EPUB, and Markdown files." & ASCII.LF
                        & "Untrusted files are parsed in pure Ada with bounded buffers and "
                        & "SPARK-proved Inflate_Streams decompression. Press Left/Right to flip "
                        & "pages, +/- to zoom, / to search, B to bookmark, and Ctrl+C to copy.");

            if Wrap_Toolbar then
               B.End_Box (V.Layout);
            end if;
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  2. Workspace: Empty State OR Split (Sidebar | Paper Viewport)
         ----------------------------------------------------------------------
         if not Has_Doc then
            B.Begin_Panel
              (V.Layout, Padding => Metrics.Space_L, Spacing => Metrics.Space_S,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               B.Add_Glue (V.Layout);
               B.Begin_Column
                 (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                  Width_Growth => B.Fill);
                  if V.Model.Parse_Error then
                     B.Add_Icon (V.Layout, Hero_Slot (Hero_Warning), Edge => 32);
                     B.Add_Label (V.Layout, "Unable to open document", B.Heading_Text);
                     B.Add_Label (V.Layout, DM.Error_Str (V.Model), B.Muted_Text);
                  else
                     B.Add_Icon (V.Layout, Slot_Empty_Docs, Edge => 48);
                     B.Add_Label (V.Layout, "No document open", B.Heading_Text);
                     B.Add_Label
                       (V.Layout,
                        "Open a PDF, EPUB, or Markdown file to read in a confined read-only view.",
                        B.Muted_Text);
                  end if;
                  B.Add_Gap (V.Layout, Metrics.Space_XS);
                  B.Begin_Flow_Row
                    (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Shrink_Wrap);
                     BR.Add_Button
                       (V.Layout, "Open Document", ID_BTN_EMPTY_OPEN,
                        Tone => B.Button_Accent, Shortcut => Chord_Ctrl_O);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
               B.Add_Glue (V.Layout);
            B.End_Box (V.Layout);

         elsif V.Model.Sidebar_Open then
            B.Begin_Split
              (V.Layout, ID_SPLIT_MAIN,
               Position     => Split_Pos,
               Vertical     => True,
               Min_First    => Min_Left,
               Min_Second   => Min_Right,
               Divider_Size => 7);

               --  2A. Left Navigation & Document Properties Sidebar
               B.Begin_Panel
                 (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                  Width_Growth => B.Fill, Height_Growth => B.Fill);
                  B.Add_Segmented
                    (V.Layout, "Outline|Saved|Info",
                     DM.Sidebar_Mode'Pos (V.Model.Sidebar_Tab),
                     ID_SIDE_SEG);

                  if V.Model.Sidebar_Tab = DM.Side_Outline then
                     B.Add_Block
                       (V.Layout, ID_OUTL_SURF,
                        B.Expand_Hint (Minimum => 180),
                        B.Expand_Hint (Minimum => 100),
                        Scrolls => True);

                     --  Compact Precision Form properties card (non-redundant fields)
                     B.Begin_Section
                       (V.Layout, "Properties",
                        Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                        B.Begin_Form
                          (V.Layout,
                           Row_Spacing => Metrics.Space_XS,
                           Label_Gap   => Metrics.Space_M);
                           B.Begin_Form_Row (V.Layout, "Format", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout,
                                 CD.Format_Name (V.Model.Doc.Format)
                                 & (if V.Model.Doc.Has_Flate then " · Flate" else ""),
                                 B.Body_Text);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Size", Label_Style => B.Muted_Text);
                              B.Add_Label
                                (V.Layout, DM.Format_Size (V.Model.Doc.Source_Bytes), B.Body_Text);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Access", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, "Read-only", B.Body_Text);
                              B.Add_Context_Help
                                (V.Layout, ID_HELP_CONFINED,
                                 Title => "Read-Only Confinement",
                                 Text  => "Bounded pure-Ada document parser with zero write authority." & ASCII.LF
                                          & "PDF streams decompress via SPARK-proved Inflate_Streams "
                                          & "and EPUB archives verify paths against traversal before loading.");
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                  elsif V.Model.Sidebar_Tab = DM.Side_Bookmarks then
                     if V.Model.Bookmark_Count = 0 then
                        B.Add_Glue (V.Layout);
                        B.Begin_Column
                          (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Icon (V.Layout, Hero_Slot (Hero_Bookmark), Edge => 32);
                           B.Add_Label (V.Layout, "No saved pages", B.Heading_Text);
                           B.Add_Wrapping_Label
                             (V.Layout,
                              "Press B or click Bookmark to save the current page.",
                              B.Muted_Text);
                        B.End_Box (V.Layout);
                        B.Add_Glue (V.Layout);
                     else
                        B.Begin_Scroll
                          (V.Layout, ID_BKM_SCROLL,
                           Scroll_Y => V.Bookmarks_Scroll,
                           Padding  => Metrics.Space_XS,
                           Spacing  => Metrics.Space_XS,
                           Sunken   => True);
                           for I in 1 .. V.Model.Bookmark_Count loop
                              declare
                                 Bkm : DM.Bookmark_Entry renames V.Model.Bookmarks (I);
                              begin
                                 B.Begin_Card
                                   (V.Layout,
                                    Id       => ID_BKM_ITEM_BASE + Ctrls.Control_ID (I - 1),
                                    Selected => Bkm.Page_Num = V.Model.Current_Page,
                                    Padding  => Metrics.Space_S,
                                    Spacing  => Metrics.Space_XS);
                                    B.Add_Wrapping_Label (V.Layout, DM.Bookmark_Label (Bkm), B.Body_Text);
                                 B.End_Box (V.Layout);
                              end;
                           end loop;
                        B.End_Box (V.Layout);
                     end if;

                  else
                     --  Full scrollable Document Properties Inspector (Precision Form)
                     declare
                        Hero_Kind : constant Hero_Icon_Kind :=
                          (case V.Model.Doc.Format is
                             when CD.Fmt_PDF      => Hero_Pdf,
                             when CD.Fmt_EPUB     => Hero_Reference,
                             when CD.Fmt_Markdown => Hero_Md,
                             when CD.Fmt_Unknown  => Hero_Lock);
                     begin
                        B.Begin_Scroll
                          (V.Layout, ID_INFO_SCROLL,
                           Scroll_Y => V.Info_Scroll,
                           Padding  => Metrics.Space_S,
                           Spacing  => Metrics.Space_S);
                           B.Begin_Row
                             (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                              Width_Growth => B.Fill);
                              B.Add_Icon (V.Layout, Hero_Slot (Hero_Kind), Edge => 32);
                              B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                                 B.Add_Wrapping_Label
                                   (V.Layout, CD.Doc_Title (V.Model.Doc.all), B.Heading_Text);
                                 B.Add_Label
                                   (V.Layout, CD.Format_Name (V.Model.Doc.Format), B.Muted_Text);
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);

                           B.Add_Separator (V.Layout);

                           B.Begin_Form
                             (V.Layout,
                              Row_Spacing => Metrics.Space_S,
                              Label_Gap   => Metrics.Space_M);
                              B.Begin_Form_Row (V.Layout, "Author", Label_Style => B.Muted_Text);
                                 B.Add_Wrapping_Label
                                   (V.Layout, CD.Doc_Author (V.Model.Doc.all), B.Body_Text);
                              B.End_Box (V.Layout);
                              B.Begin_Form_Row (V.Layout, "Detail", Label_Style => B.Muted_Text);
                                 B.Add_Wrapping_Label
                                   (V.Layout, CD.Doc_Detail (V.Model.Doc.all), B.Body_Text);
                              B.End_Box (V.Layout);
                              B.Begin_Form_Row (V.Layout, "Pages", Label_Style => B.Muted_Text);
                                 B.Add_Label (V.Layout, Trim_Nat (Total_P), B.Body_Text);
                              B.End_Box (V.Layout);
                              B.Begin_Form_Row (V.Layout, "Size", Label_Style => B.Muted_Text);
                                 B.Add_Label
                                   (V.Layout, DM.Format_Size (V.Model.Doc.Source_Bytes), B.Body_Text);
                              B.End_Box (V.Layout);
                              B.Begin_Form_Row (V.Layout, "Signed", Label_Style => B.Muted_Text);
                                 B.Add_Label
                                   (V.Layout,
                                    (if V.Model.Doc.Has_Signature then "Verified" else "Unsigned"),
                                    B.Body_Text);
                              B.End_Box (V.Layout);
                              B.Begin_Form_Row (V.Layout, "Saved", Label_Style => B.Muted_Text);
                                 B.Add_Label
                                   (V.Layout, Trim_Nat (V.Model.Bookmark_Count), B.Body_Text);
                              B.End_Box (V.Layout);
                              B.Begin_Form_Row (V.Layout, "Access", Label_Style => B.Muted_Text);
                                 B.Add_Label (V.Layout, "Read-only", B.Body_Text);
                                 B.Add_Context_Help
                                   (V.Layout, ID_HELP_CONFINED,
                                    Title => "Read-Only Confinement",
                                    Text  => "Bounded pure-Ada document parser with zero write authority." & ASCII.LF
                                             & "PDF streams decompress via SPARK-proved Inflate_Streams "
                                             & "and EPUB archives verify paths against traversal before loading.");
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     end;
                  end if;
               B.End_Box (V.Layout);

               --  2B. Right Document Paper Viewport
               B.Add_Block
                 (V.Layout, ID_PAPER_STAGE,
                  B.Expand_Hint (Minimum => 320),
                  B.Expand_Hint (Minimum => 180),
                  Scrolls => True);
            B.End_Box (V.Layout);

         else
            --  Sidebar collapsed: full-width paper viewport
            B.Add_Block
              (V.Layout, ID_PAPER_STAGE,
               B.Expand_Hint (Minimum => 320),
               B.Expand_Hint (Minimum => 180),
               Scrolls => True);
         end if;

         ----------------------------------------------------------------------
         --  3. Quiet Status Bar
         ----------------------------------------------------------------------
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Body_Bounds);
      BR.Clamp_Scroll (V.Layout, ID_BKM_SCROLL, V.Bookmarks_Scroll);
      BR.Clamp_Scroll (V.Layout, ID_INFO_SCROLL, V.Info_Scroll);

      -------------------------------------------------------------------------
      --  Paint Arranged Boxes Tree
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
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Full,
                     Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Full,
                     Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Handle immediate-mode activations from Boxes.Render (Icon_Buttons, Spinners, Segmented).
      if not Modal_Now then
         if BR.Activated (V.Layout, ID_BTN_OPEN) then
            Action := Action_Open_File;
         end if;
         if BR.Activated (V.Layout, ID_BTN_OUTLINE) and then Has_Doc then
            V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
            Clear_Notice (V);
         end if;
         if BR.Activated (V.Layout, ID_PAGE_SPINNER) and then Has_Doc then
            case BR.Spinner_Step_Of (V.Layout, ID_PAGE_SPINNER) is
               when Widgets.Step_Down =>
                  DM.Prev_Page (V.Model);
                  Clear_Notice (V);
                  Action := Action_Reading_Changed;
               when Widgets.Step_Up =>
                  DM.Next_Page (V.Model);
                  Clear_Notice (V);
                  Action := Action_Reading_Changed;
               when Widgets.Step_None =>
                  null;
            end case;
         end if;
         if BR.Activated (V.Layout, ID_ZOOM_SPINNER) and then Has_Doc then
            case BR.Spinner_Step_Of (V.Layout, ID_ZOOM_SPINNER) is
               when Widgets.Step_Down =>
                  DM.Step_Zoom (V.Model, -1);
                  Clear_Notice (V);
                  Action := Action_Reading_Changed;
               when Widgets.Step_Up =>
                  DM.Step_Zoom (V.Model, 1);
                  Clear_Notice (V);
                  Action := Action_Reading_Changed;
               when Widgets.Step_None =>
                  null;
            end case;
         end if;
         if BR.Activated (V.Layout, ID_BTN_BKM) and then Has_Doc then
            DM.Toggle_Bookmark (V.Model);
            Set_Notice
              (V,
               (if DM.Is_Page_Bookmarked (V.Model, V.Model.Current_Page)
                then "Saved page " & Trim_Nat (V.Model.Current_Page)
                else "Removed bookmark on page " & Trim_Nat (V.Model.Current_Page)));
            Action := Action_Reading_Changed;
         end if;
         if BR.Activated (V.Layout, ID_BTN_COPY) and then Has_Doc then
            Action := Action_Copy_Page;
         end if;
         if BR.Activated (V.Layout, ID_SIDE_SEG) then
            declare
               Idx : constant Natural := BR.Value_Of (V.Layout, ID_SIDE_SEG);
            begin
               if Idx <= DM.Sidebar_Mode'Pos (DM.Sidebar_Mode'Last) then
                  V.Model.Sidebar_Tab := DM.Sidebar_Mode'Val (Idx);
               end if;
            end;
         end if;
      end if;

      -------------------------------------------------------------------------
      --  Custom Block Content: Search Field, Outline Pane, Paper Viewport
      -------------------------------------------------------------------------
      declare
         SR  : constant UI.Rect := B.Bounds (V.Layout, ID_SEARCH_EDIT);
         Txt : constant String := LE.Content (V.Search_Edit);
      begin
         if not UI.Is_Empty (SR) then
            Ctrls.Add (Map, ID_SEARCH_EDIT, SR, Full, UI.Pointer_Text);
            Ctrls.Record_Semantic
              (Map, ID_SEARCH_EDIT, A11y.Role_Text_Field, SR,
               "Find in document", value => Txt);
            UI.Draw_Text_Edit_Field
              (C, SR, Colors, Txt,
               LE.Cursor (V.Search_Edit) - 1,
               LE.Selection_First (V.Search_Edit) - 1,
               LE.Selection_Last (V.Search_Edit) - 1,
               focused     => V.Search_Focus,
               hot         => False,
               placeholder => "Find... [/]");
         end if;
      end;

      V.Outline_Area := (0, 0, 0, 0);
      V.Outline_Hit_Cnt := 0;
      if Has_Doc and then V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Outline then
         Draw_Outline_Pane (V, C, Map, B.Bounds (V.Layout, ID_OUTL_SURF), Colors);
      end if;

      V.Paper_Area := (0, 0, 0, 0);
      if Has_Doc then
         V.Paper_Area := B.Bounds (V.Layout, ID_PAPER_STAGE);
         Draw_Paper_Stage (C, V.Paper_Area, V.Model, Colors);
      end if;

      -------------------------------------------------------------------------
      --  Quiet Status Bar (Transient Lead | Raised Shortcut Keycaps | Filename)
      -------------------------------------------------------------------------
      declare
         Line      : SL.Line;
         Lead_Txt  : constant String :=
           (if V.Notice_Len > 0 then V.Notice (1 .. V.Notice_Len)
            elsif V.Model.Parse_Error then DM.Error_Str (V.Model)
            else "");
         Right_Txt : constant String :=
           (if Has_Doc then DM.Filename_Str (V.Model) else "");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Left, "Prev");
         SL.Add_Hint (Line, Chord_Right, "Next");
         SL.Add_Hint (Line, Chord_Slash, "Find");
         SL.Add_Hint (Line, Chord_B, "Save");
         SL.Add_Hint (Line, Chord_Ctrl_C, "Copy");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_Txt, Line, Right_Txt);
      end;

      -------------------------------------------------------------------------
      --  Top-Layer Menu Bar + Modal Help Dialog / Tooltips
      -------------------------------------------------------------------------
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Clear Map before open modals so background controls never overlap in Audit_Layout.
      if MD.Is_Open (V.Help_Dialog) then
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Full, Colors, V.Pointer_X, V.Pointer_Y);
      else
         Tips_Pk.Draw (C, V.Tip, V.Tips, Full, Colors);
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
      Action  : out Host_Action;
      Now_Ms  : Unsigned_64 := 0)
   is
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer := MD.No_Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, PAction, X, Y, Ans);
            Handled := True;
            pragma Unreferenced (Ans);
         end;
         return;
      end if;

      if PAction = Ctrls.Pointer_Move then
         if Now_Ms > 0 then
            Tips_Pk.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Tip_Dmg);
            if not UI.Is_Empty (Tip_Dmg) then
               Handled := True;
            end if;
         end if;
      end if;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Map, ID_MENU_BASE, Target, PAction, Cmd, M_Hand);
            if M_Hand then
               Clear_Notice (V);
               case Cmd is
                  when CMD_OPEN     => Action := Action_Open_File;
                  when CMD_COPY     => Action := Action_Copy_Page;
                  when CMD_CLOSE    => Action := Action_Close;
                  when CMD_SIDEBAR  => V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                  when CMD_BOOKMARK => DM.Toggle_Bookmark (V.Model); Action := Action_Reading_Changed;
                  when CMD_FIT      => Toggle_Fit_Zoom (V); Action := Action_Reading_Changed;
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

      if PAction = Ctrls.Pointer_Release
        and then Target in ID_HELP_VIEWER | ID_HELP_CONFINED
      then
         V.Activate_Help_ID := Target;
         Handled := True;
         return;
      end if;

      if PAction = Ctrls.Pointer_Press then
         Tips_Pk.Dismiss (V.Tip, Tip_Dmg);
         pragma Unreferenced (Tip_Dmg);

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
            for R_Idx in 1 .. V.Outline_Hit_Cnt loop
               declare
                  Hit_R : Outline_Row_Hit renames V.Outline_Hits (R_Idx);
               begin
                  if UI.Point_In_Rect (X, Y, Hit_R.Row_Rect)
                    and then Hit_R.Item_Idx <= V.Model.Doc.Outline_Count
                  then
                     declare
                        Item : CD.Outline_Item renames V.Model.Doc.Outline (Hit_R.Item_Idx);
                     begin
                        if Item.Expandable
                          and then X >= Hit_R.Toggle_X
                          and then X < Hit_R.Toggle_X + 14
                        then
                           Item.Expanded := not Item.Expanded;
                           Handled := True;
                        else
                           V.Model.Selected_Outl := Hit_R.Item_Idx;
                           DM.Goto_Page (V.Model, Item.Target_Page);
                           Clear_Notice (V);
                           Action := Action_Reading_Changed;
                           Handled := True;
                        end if;
                        return;
                     end;
                  end if;
               end;
            end loop;
         end if;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Step : constant Natural := 3 * Metrics.Default_Row_Height;
   begin
      Handled := False;
      Action := Action_None;

      if MD.Is_Open (V.Help_Dialog) or else Delta_Y = 0 then
         return;
      end if;

      if V.Model.Doc /= null and then UI.Point_In_Rect (X, Y, V.Paper_Area) then
         if Delta_Y < 0 then
            DM.Next_Page (V.Model);
         else
            DM.Prev_Page (V.Model);
         end if;
         Clear_Notice (V);
         Action := Action_Reading_Changed;
         Handled := True;
      elsif V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Outline
        and then UI.Point_In_Rect (X, Y, V.Outline_Area)
      then
         if Delta_Y > 0 then
            V.Outline_Scroll := UI.Sub_Clamp (V.Outline_Scroll, Step);
         else
            V.Outline_Scroll := V.Outline_Scroll + Step;
         end if;
         Handled := True;
      elsif V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Bookmarks then
         if Delta_Y > 0 then
            V.Bookmarks_Scroll := UI.Sub_Clamp (V.Bookmarks_Scroll, Step);
         else
            V.Bookmarks_Scroll := V.Bookmarks_Scroll + Step;
         end if;
         Handled := True;
      elsif V.Model.Sidebar_Open and then V.Model.Sidebar_Tab = DM.Side_Info then
         if Delta_Y > 0 then
            V.Info_Scroll := UI.Sub_Clamp (V.Info_Scroll, Step);
         else
            V.Info_Scroll := V.Info_Scroll + Step;
         end if;
         Handled := True;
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
      Tips_Pk.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer := MD.No_Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => K, Modifiers => Mods), Ans);
            Handled := True;
            pragma Unreferenced (Ans);
         end;
         return;
      end if;

      if Ctrl and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) then
         case K is
            when Keys.O =>
               Action := Action_Open_File;
               Handled := True;
               return;
            when Keys.F =>
               V.Search_Focus := True;
               LE.Select_All (V.Search_Edit);
               Handled := True;
               return;
            when Keys.C =>
               if not V.Search_Focus and then V.Model.Doc /= null then
                  Action := Action_Copy_Page;
                  Handled := True;
                  return;
               end if;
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
               Clear_Notice (V);
               case Cmd is
                  when CMD_OPEN     => Action := Action_Open_File;
                  when CMD_COPY     => Action := Action_Copy_Page;
                  when CMD_CLOSE    => Action := Action_Close;
                  when CMD_SIDEBAR  => V.Model.Sidebar_Open := not V.Model.Sidebar_Open;
                  when CMD_BOOKMARK => DM.Toggle_Bookmark (V.Model); Action := Action_Reading_Changed;
                  when CMD_FIT      => Toggle_Fit_Zoom (V); Action := Action_Reading_Changed;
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
         elsif K = Keys.Delete then
            declare
               Mod_E : Boolean := False;
            begin
               LE.Delete_Forward (V.Search_Edit, Mod_E);
               if Mod_E then
                  DM.Set_Search (V.Model, LE.Content (V.Search_Edit));
                  Action := Action_Reading_Changed;
               end if;
            end;
            Handled := True;
            return;
         elsif K = Keys.Left then
            LE.Move (V.Search_Edit, LE.Move_Left, Extend_Selection => Mods (Keys.Shift));
            Handled := True;
            return;
         elsif K = Keys.Right then
            LE.Move (V.Search_Edit, LE.Move_Right, Extend_Selection => Mods (Keys.Shift));
            Handled := True;
            return;
         elsif Ctrl and then K = Keys.A then
            LE.Select_All (V.Search_Edit);
            Handled := True;
            return;
         else
            Handled := True;
            return;
         end if;
      end if;

      Clear_Notice (V);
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
      if MD.Is_Open (V.Help_Dialog) then
         Handled := True;
         return;
      end if;
      if V.Search_Focus and then Text'Length > 0 then
         LE.Insert (V.Search_Edit, Text, Mod_E);
         if Mod_E then
            DM.Set_Search (V.Model, LE.Content (V.Search_Edit));
            Action := Action_Reading_Changed;
         end if;
         Handled := True;
      end if;
   end Handle_Text;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (Tips_Pk.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      Tips_Pk.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out CuBit.UI.Rect)
   is
   begin
      Tips_Pk.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Docs_View;
