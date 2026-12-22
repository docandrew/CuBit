------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Feeds_View on CuBit.UI.Boxes + Boxes.Render with cached
--  CuBit Isometric icons, theme-aware Light/Dark styling, badges strictly for
--  exceptions, quiet status chrome, contextual help, and auto-sized Subscribe
--  modal.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.Feeds;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Labels;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Feeds_View is
   package A11y  renames CuBit.UI.Accessibility;
   package BR    renames CuBit.UI.Boxes.Render;
   package CF    renames CuBit.Feeds;
   package Codec renames CuBit.CVIF.Codec;
   package Ctl   renames CuBit.UI.Controls;
   package FM    renames Feeds_Model;
   package I     renames CuBit.UI.Icons;
   package K     renames CuBit.Keys;
   package LE    renames Field_Edits;
   package M     renames CuBit.UI_Metrics;
   package MD    renames CuBit.UI.Message_Dialogs;
   package SL    renames CuBit.UI.Status_Lines;
   package TT    renames CuBit.UI.Tooltips;
   package UI    renames CuBit.UI;
   package W     renames CuBit.UI.Widgets;
   use type Ctl.Pointer_Action, Codec.Decode_Status;
   use type FM.Nav_Filter, FM.Display_Mode;
   use type CF.Source_Kind, CF.Feedback_State;

   --  Unique Control & Widget IDs
   ID_Seg_Mode         : constant Ctl.Control_ID := 100; -- 100 .. 101
   ID_Btn_Subscribe    : constant Ctl.Control_ID := 104;
   ID_Btn_ExportPDF    : constant Ctl.Control_ID := 105;
   ID_Search_Field     : constant Ctl.Control_ID := 106;
   ID_Btn_Clear_Search : constant Ctl.Control_ID := 107;
   ID_Chk_Alerts       : constant Ctl.Control_ID := 108;
   ID_Btn_Refresh      : constant Ctl.Control_ID := 109;
   ID_Help_Shield      : constant Ctl.Control_ID := 110;
   ID_Help_Ranking     : constant Ctl.Control_ID := 111;
   ID_Help_OPML        : constant Ctl.Control_ID := 112;

   ID_Split_Outer      : constant Ctl.Control_ID := 120;
   ID_Split_Inner      : constant Ctl.Control_ID := 121;
   ID_Sidebar_Pane     : constant Ctl.Control_ID := 122;
   ID_Sidebar_Scroll   : constant Ctl.Control_ID := 123;
   ID_Stream_List      : constant Ctl.Control_ID := 124;
   ID_Stream_Scroll    : constant Ctl.Control_ID := 125;
   ID_Scroll_Reader    : constant Ctl.Control_ID := 126;
   ID_Scroll_Paper     : constant Ctl.Control_ID := 127;
   ID_Scroll_Empty     : constant Ctl.Control_ID := 128;
   ID_Status_Bar       : constant Ctl.Control_ID := 129;

   ID_Nav_Base         : constant Ctl.Control_ID := 200; -- 200 .. 206
   ID_Item_Base        : constant Ctl.Control_ID := 300; -- 300 .. 323

   ID_Btn_Interest     : constant Ctl.Control_ID := 401;
   ID_Btn_Less         : constant Ctl.Control_ID := 402;
   ID_Btn_SaveNote     : constant Ctl.Control_ID := 403;
   ID_Btn_CopyURL      : constant Ctl.Control_ID := 404;

   ID_Btn_Pod_Back     : constant Ctl.Control_ID := 501;
   ID_Btn_Pod_Play     : constant Ctl.Control_ID := 502;
   ID_Btn_Pod_Fwd      : constant Ctl.Control_ID := 503;
   ID_Pod_Progress     : constant Ctl.Control_ID := 504;
   ID_Btn_Pod_Speed    : constant Ctl.Control_ID := 505;

   ID_Sub_Title        : constant Ctl.Control_ID := 601;
   ID_Sub_URL          : constant Ctl.Control_ID := 602;
   ID_Chk_Sub_Pod      : constant Ctl.Control_ID := 603;
   ID_Btn_SubAdd       : constant Ctl.Control_ID := 604;
   ID_Btn_SubCanc      : constant Ctl.Control_ID := 605;
   ID_Sug_Base         : constant Ctl.Control_ID := 620; -- 620 .. 627

   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Hero_Base    : constant Natural := 32;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot <= Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last)
      then
         declare
            K_Idx : constant Toolbar_Icon_Kind :=
              Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K_Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot <= Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last)
      then
         declare
            K_Idx : constant Hero_Icon_Kind :=
              Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K_Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' '
              then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   function Display_Host (URL : String) return String is
      Start : Natural := URL'First;
      Stop  : Natural := URL'Last;
   begin
      if URL'Length > 8 and then URL (URL'First .. URL'First + 7) = "https://" then
         Start := URL'First + 8;
      elsif URL'Length > 7 and then URL (URL'First .. URL'First + 6) = "http://" then
         Start := URL'First + 7;
      end if;
      for I in Start .. URL'Last loop
         if URL (I) = '/' then
            Stop := I - 1;
            exit;
         end if;
      end loop;
      return (if Stop >= Start then URL (Start .. Stop) else URL);
   end Display_Host;

   function Source_Small_Icon (Kind : CF.Source_Kind) return Toolbar_Icon_Kind is
     (case Kind is
         when CF.Src_Mail    => Icon_Mail,
         when CF.Src_Signal  => Icon_Signal,
         when CF.Src_Notes   => Icon_Notes,
         when CF.Src_Podcast => Icon_Podcast,
         when CF.Src_Weather => Icon_Weather,
         when CF.Src_RSS     => Icon_Web);

   function Source_Hero_Icon (Kind : CF.Source_Kind) return Hero_Icon_Kind is
     (case Kind is
         when CF.Src_Mail    => Hero_Mail,
         when CF.Src_Signal  => Hero_Signal,
         when CF.Src_Notes   => Hero_Notes,
         when CF.Src_Podcast => Hero_Podcast,
         when CF.Src_Weather => Hero_Feeds,
         when CF.Src_RSS     => Hero_Web);

   function Nav_Icon (Nav : FM.Nav_Filter) return Toolbar_Icon_Kind is
     (case Nav is
         when FM.Nav_Briefing   => Icon_Feeds,
         when FM.Nav_All_Unread => Icon_Web,
         when FM.Nav_Podcasts   => Icon_Podcast,
         when FM.Nav_Saved      => Icon_Bookmark,
         when FM.Nav_Mail       => Icon_Mail,
         when FM.Nav_Signal     => Icon_Signal,
         when FM.Nav_Notes      => Icon_Notes);

   function Short_Nav_Label (Nav : FM.Nav_Filter) return String is
     (case Nav is
         when FM.Nav_Briefing   => "Daily Brief",
         when FM.Nav_All_Unread => "All Unread",
         when FM.Nav_Podcasts   => "Podcasts",
         when FM.Nav_Saved      => "Saved",
         when FM.Nav_Mail       => "Mail VIP",
         when FM.Nav_Signal     => "Signal",
         when FM.Nav_Notes      => "Notes");

   procedure Set_Sub_Error (V : in out View_State; Msg : String) is
      N : constant Natural := Natural'Min (Msg'Length, V.Sub_Error'Length);
   begin
      V.Sub_Error := [others => ' '];
      V.Sub_Error_Len := N;
      if N > 0 then
         V.Sub_Error (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
   end Set_Sub_Error;

   procedure Load_Cached_Icons (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;
      All_OK : Boolean := True;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Toolbar_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Toolbar_Icons (Slot));
               All_OK := False;
            end if;
         else
            All_OK := False;
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (V.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (V.Hero_Icons (Slot));
               All_OK := False;
            end if;
         else
            All_OK := False;
         end if;
      end Load_Hero;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB   (Icon_Feeds,       "feeds");
      Load_TB   (Icon_Pdf,         "file-pdf");
      Load_TB   (Icon_Web,         "web");
      Load_TB   (Icon_Sync,        "sync");
      Load_TB   (Icon_Clipboard,   "clipboard");
      Load_TB   (Icon_Notes,       "notes");
      Load_TB   (Icon_Bookmark,    "bookmark");
      Load_TB   (Icon_Mail,        "mail");
      Load_TB   (Icon_Signal,      "signal");
      Load_TB   (Icon_Podcast,     "podcast");
      Load_TB   (Icon_Media_Play,  "media-play");
      Load_TB   (Icon_Media_Pause, "media-pause");
      Load_TB   (Icon_Lock,        "lock");
      Load_TB   (Icon_Weather,     "weather");
      Load_TB   (Icon_Warning,     "warning");

      Load_Hero (Hero_Feeds,       "feeds");
      Load_Hero (Hero_Docs,        "docs");
      Load_Hero (Hero_Web,         "web");
      Load_Hero (Hero_Podcast,     "podcast");
      Load_Hero (Hero_Mail,        "mail");
      Load_Hero (Hero_Signal,      "signal");
      Load_Hero (Hero_Notes,       "notes");
      V.Icons_Loaded := All_OK;
   end Load_Cached_Icons;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
      Acc : Boolean := False;
   begin
      FM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      LE.Initialize (V.Search_Edit, "", Acc);
      LE.Initialize (V.Sub_Title, "", Acc);
      LE.Initialize (V.Sub_URL, "", Acc);
      pragma Unreferenced (Acc);
      V.Sub_Is_Podcast := False;
      V.Sub_Error_Len := 0;
      V.Focus := Focus_None;
      V.Show_Notice := False;
      V.Outer_Split := 212;
      V.Inner_Split := 332;
      V.Sidebar_Scroll := 0;
      V.Stream_Scroll := 0;
      V.Reader_Scroll := 0;
      V.Paper_Scroll := 0;
      V.Empty_Scroll := 0;
      V.Activate_Help_ID := Ctl.NO_CONTROL;
      TT.Clear (V.Tips);
      Load_Cached_Icons (V);
      V.Initialized := True;
   end Initialize;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      for K_Idx in Toolbar_Icon_Kind loop
         if not I.Is_Loaded (V.Toolbar_Icons (K_Idx)) then
            return False;
         end if;
      end loop;
      for H_Idx in Hero_Icon_Kind loop
         if not I.Is_Loaded (V.Hero_Icons (H_Idx)) then
            return False;
         end if;
      end loop;
      return True;
   end All_Icons_Loaded;

   --  Draw multi-line wrapped text using CuBit.UI.Boxes.Wrap (never calls
   --  Fit_UI_Text so truncation audit remains clean and lines break naturally).
   procedure Draw_Wrapped_Lines
     (C          : UI.Canvas;
      X, Y       : Natural;
      Width      : Natural;
      Max_Lines  : Positive;
      Text       : String;
      Style      : B.Text_Style;
      Fg         : UI.Color;
      Line_Step  : Positive;
      Lines_Used : out Natural)
   is
      Count : Natural := 0;
      Clip  : constant UI.Canvas := UI.With_Clip (C, (X, Y, Width, Max_Lines * Line_Step));

      procedure On_Line (First, Last : Natural) is
      begin
         if Count >= Max_Lines or else Last < First then
            return;
         end if;
         case Style is
            when B.Heading_Text =>
               UI.Draw_Emphasis_Text_Transparent
                 (Clip, X, Y + Count * Line_Step, Text (First .. Last), Fg);
            when B.Code_Text =>
               UI.Draw_Code_Text_Transparent
                 (Clip, X, Y + Count * Line_Step, Text (First .. Last), Fg);
            when B.Body_Text | B.Muted_Text =>
               UI.Draw_UI_Text_Transparent
                 (Clip, X, Y + Count * Line_Step, Text (First .. Last), Fg);
         end case;
         Count := Count + 1;
      end On_Line;

      procedure Do_Wrap is new B.Wrap (On_Line);
   begin
      Lines_Used := 0;
      if Width < 16 or else Text'Length = 0 then
         return;
      end if;
      Do_Wrap (Text, Style, Width);
      Lines_Used := Count;
   end Draw_Wrapped_Lines;

   --  Add multi-paragraph text to a Boxes container as separate Wrapping_Label
   --  leaves split on ASCII.LF so paragraphs have clean breathing room.
   procedure Add_Paragraphs (T : in out B.Tree; Text : String; Style : B.Text_Style := B.Body_Text) is
      Pos : Natural := Text'First;
   begin
      while Pos <= Text'Last loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Text'Last and then Text (EOL) /= ASCII.LF loop
               EOL := EOL + 1;
            end loop;
            if EOL > Pos then
               B.Add_Wrapping_Label (T, Text (Pos .. EOL - 1), Style);
            end if;
            Pos := EOL + 1;
         end;
      end loop;
   end Add_Paragraphs;

   ---------------------------------------------------------------------------
   --  Custom Block: Left Sources Sidebar (left-aligned isometric icon rows +
   --  plain muted unread counts + wrapped subscription list, auto-scrolling).
   ---------------------------------------------------------------------------
   procedure Draw_Sidebar_Pane
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctl.Control_Map;
      Colors : UI.Theme)
   is
      Box    : constant UI.Rect := V.Sidebar_Bounds;
      Inner  : UI.Rect;
      View_R : UI.Rect;
      Row_H  : constant Positive := 28;
      Head_H : constant Positive := 22;
      Sub_LH : constant Positive := M.Line_Height;
      Dark   : constant Boolean := UI.Is_Dark_Theme (Colors);
      Res    : UI.Widget_Result;
      pragma Warnings (Off, Res);

      --  Precompute total content height so we know whether a scrollbar is needed.
      function Compute_Height (Avail_W : Natural) return Natural is
         H_Acc  : Natural := 6 + 4 * (Row_H + 2) + 10 + Head_H + 3 * (Row_H + 2) + 10 + Head_H;
         Text_W : constant Natural := (if Avail_W > 34 then Avail_W - 34 else 40);
      begin
         if V.Model.Sub_Count = 0 then
            H_Acc := H_Acc + Sub_LH + 8;
         else
            for S_Idx in 1 .. V.Model.Sub_Count loop
               declare
                  S     : CF.Subscription renames V.Model.Subscriptions (S_Idx);
                  Lines : constant Natural :=
                    Natural'Max (1, Natural'Min (2, B.Line_Count (S.Title (1 .. S.Title_Len), B.Body_Text, Text_W)));
               begin
                  H_Acc := H_Acc + Lines * Sub_LH + 6;
               end;
            end loop;
         end if;
         return H_Acc + 8;
      end Compute_Height;

      Total_H : Natural;
      Need_SB : Boolean;
      Scroll  : Natural;
      Y_Off   : Integer;
      Clip_C  : UI.Canvas;

      procedure Draw_Nav_Item (Nav : FM.Nav_Filter) is
         R_Y    : constant Integer := Integer (View_R.y) + Y_Off;
         Is_Sel : constant Boolean := V.Model.Active_Nav = Nav;
         Cnt    : constant Natural := FM.Nav_Count (V.Model, Nav);
         CID    : constant Ctl.Control_ID := ID_Nav_Base + Ctl.Control_ID (FM.Nav_Filter'Pos (Nav));
         Lbl    : constant String := Short_Nav_Label (Nav);
         Icon_K : constant Toolbar_Icon_Kind := Nav_Icon (Nav);
      begin
         if R_Y + Integer (Row_H) > Integer (View_R.y)
           and then R_Y < Integer (View_R.y + View_R.h)
         then
            declare
               Vis_Top : constant Natural := Natural'Max (View_R.y, Natural (Integer'Max (0, R_Y)));
               Vis_Bot : constant Natural := Natural'Min (View_R.y + View_R.h, Natural (R_Y + Integer (Row_H)));
               Row_R   : constant UI.Rect := (View_R.x + 4, Vis_Top, UI.Sub_Clamp (View_R.w, 8),
                                              (if Vis_Bot > Vis_Top then Vis_Bot - Vis_Top else 0));
               Hot     : constant Boolean :=
                 UI_St.pointer.enabled and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Row_R);
               Full_R  : constant UI.Rect := (View_R.x + 4, Natural (Integer'Max (0, R_Y)),
                                              UI.Sub_Clamp (View_R.w, 8), Row_H);
               Text_Fg : constant UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
               Cnt_Fg  : constant UI.Color :=
                 (if Is_Sel then Colors.selectionText else Colors.muted);
               Text_Y  : constant Natural :=
                 Natural (Integer'Max (0, R_Y + Integer (Row_H - UI.UI_Text_Height) / 2));
               Icon_Y  : constant Natural := Natural (Integer'Max (0, R_Y + Integer (Row_H - 16) / 2));
            begin
               if not UI.Is_Empty (Row_R) and then R_Y >= Integer (View_R.y)
                 and then R_Y + Integer (Row_H) <= Integer (View_R.y + View_R.h)
               then
                  Ctl.Add_Button (Map, CID, Row_R, View_R);
                  Ctl.Record_Semantic
                    (Map, CID, A11y.Role_Tab, Row_R, Lbl,
                     state => (Selected => Is_Sel, others => False));
               end if;
               if Is_Sel then
                  UI.Fill_Rect (Clip_C, Full_R, Colors.selection);
                  UI.Stroke_Rect (Clip_C, Full_R, Colors.shadow, Colors.highlight);
               elsif Hot then
                  UI.Fill_Rect
                    (Clip_C, Full_R,
                     UI.Blend (Colors.highlight, Colors.field, (if Dark then 28 else 110)));
               end if;

               I.Draw_Icon (Clip_C, (Full_R.x + 6, Icon_Y, 16, 16), V.Toolbar_Icons (Icon_K));

               if Is_Sel then
                  UI.Draw_Emphasis_Text_Transparent (Clip_C, Full_R.x + 28, Text_Y, Lbl, Text_Fg);
               else
                  UI.Draw_UI_Text_Transparent (Clip_C, Full_R.x + 28, Text_Y, Lbl, Text_Fg);
               end if;

               if Cnt > 0 then
                  declare
                     Img : constant String := Trim_Img (Cnt);
                     CW  : constant Natural := UI.UI_Text_Width (Img);
                  begin
                     if Full_R.w > CW + 38 then
                        UI.Draw_UI_Text_Transparent
                          (Clip_C, Full_R.x + Full_R.w - CW - 8, Text_Y, Img, Cnt_Fg);
                     end if;
                  end;
               end if;
            end;
         end if;
         Y_Off := Y_Off + Integer (Row_H) + 2;
      end Draw_Nav_Item;

      procedure Draw_Group_Header (Title : String) is
         R_Y : constant Integer := Integer (View_R.y) + Y_Off;
      begin
         if R_Y >= Integer (View_R.y) - 10 and then R_Y < Integer (View_R.y + View_R.h) then
            UI.Fill_Rect
              (Clip_C, (View_R.x + 8, Natural (Integer'Max (0, R_Y + 2)),
                        UI.Sub_Clamp (View_R.w, 16), 1), Colors.edge);
            UI.Draw_Emphasis_Text_Transparent
              (Clip_C, View_R.x + 8, Natural (Integer'Max (0, R_Y + 8)), Title, Colors.muted);
         end if;
         Y_Off := Y_Off + 10 + Integer (Head_H);
      end Draw_Group_Header;
   begin
      if UI.Is_Empty (Box) or else Box.w < 40 or else Box.h < 40 then
         return;
      end if;
      UI.Draw_Sunken_Box (C, Box, Colors.field, Colors);
      Inner := (Box.x + 2, Box.y + 2, UI.Sub_Clamp (Box.w, 4), UI.Sub_Clamp (Box.h, 4));
      Total_H := Compute_Height (Inner.w);
      Need_SB := Total_H > Inner.h and then Inner.w > 24;
      if Need_SB then
         View_R := (Inner.x, Inner.y, Inner.w - 16, Inner.h);
         Total_H := Compute_Height (View_R.w);
         V.Sidebar_Max_Scr := (if Total_H > View_R.h then Total_H - View_R.h else 0);
         V.Sidebar_Scroll := Natural'Min (V.Sidebar_Scroll, V.Sidebar_Max_Scr);
         W.Vertical_Scrollbar
           (C, UI_St, Map, ID_Sidebar_Scroll,
            (Inner.x + Inner.w - 14, Inner.y, 14, Inner.h),
            Box, Colors, 0, Total_H - 1, V.Sidebar_Scroll, Res, View_R.h,
            retainedInput => True, wheelArea => Box, wheelStep => 28);
         V.Sidebar_Scroll := Natural'Min (V.Sidebar_Scroll, V.Sidebar_Max_Scr);
      else
         View_R := Inner;
         V.Sidebar_Max_Scr := 0;
         V.Sidebar_Scroll := 0;
      end if;

      Scroll := V.Sidebar_Scroll;
      Y_Off := 6 - Integer (Scroll);
      Clip_C := UI.With_Clip (C, View_R);

      Draw_Nav_Item (FM.Nav_Briefing);
      Draw_Nav_Item (FM.Nav_All_Unread);
      Draw_Nav_Item (FM.Nav_Podcasts);
      Draw_Nav_Item (FM.Nav_Saved);

      Draw_Group_Header ("From Your Apps");
      Draw_Nav_Item (FM.Nav_Mail);
      Draw_Nav_Item (FM.Nav_Signal);
      Draw_Nav_Item (FM.Nav_Notes);

      Draw_Group_Header ("Subscriptions");
      if V.Model.Sub_Count = 0 then
         declare
            R_Y : constant Integer := Integer (View_R.y) + Y_Off;
         begin
            if R_Y >= Integer (View_R.y) and then R_Y < Integer (View_R.y + View_R.h) then
               UI.Draw_UI_Text_Transparent (Clip_C, View_R.x + 10, Natural (R_Y), "None yet", Colors.muted);
            end if;
         end;
      else
         for S_Idx in 1 .. V.Model.Sub_Count loop
            declare
               S      : CF.Subscription renames V.Model.Subscriptions (S_Idx);
               R_Y    : constant Integer := Integer (View_R.y) + Y_Off;
               Text_W : constant Natural := UI.Sub_Clamp (View_R.w, 34);
               Lines  : Natural := 1;
               Icon_K : constant Toolbar_Icon_Kind :=
                 (if S.Is_Podcast then Icon_Podcast else Icon_Web);
            begin
               if R_Y + Integer (2 * Sub_LH) > Integer (View_R.y)
                 and then R_Y < Integer (View_R.y + View_R.h)
               then
                  I.Draw_Icon
                    (Clip_C,
                     (View_R.x + 8, Natural (Integer'Max (0, R_Y + 1)), 16, 16),
                     V.Toolbar_Icons (Icon_K));
                  Draw_Wrapped_Lines
                    (Clip_C, View_R.x + 28, Natural (Integer'Max (0, R_Y)),
                     Text_W, 2, S.Title (1 .. S.Title_Len), B.Body_Text,
                     Colors.text, Sub_LH, Lines);
               else
                  Lines := Natural'Max (1, Natural'Min (2, B.Line_Count (S.Title (1 .. S.Title_Len), B.Body_Text, Text_W)));
               end if;
               Y_Off := Y_Off + Integer (Natural'Max (1, Lines) * Sub_LH) + 6;
            end;
         end loop;
      end if;
   end Draw_Sidebar_Pane;

   ---------------------------------------------------------------------------
   --  Custom Block: Middle Ranked Story Stream (zero pills, isometric source
   --  icons, unread dot, 2-line wrapped headlines, theme-aware selection).
   ---------------------------------------------------------------------------
   procedure Draw_Stream_Pane
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctl.Control_Map;
      Colors : UI.Theme)
   is
      Box    : constant UI.Rect := V.Stream_Bounds;
      Inner  : UI.Rect;
      View_R : UI.Rect;
      Row_H  : constant Positive := 76;
      Total_H : constant Natural := V.Model.Visible_Count * Row_H;
      Need_SB : Boolean;
      Clip_C  : UI.Canvas;
      Dark    : constant Boolean := UI.Is_Dark_Theme (Colors);
      Res     : UI.Widget_Result;
      pragma Warnings (Off, Res);
   begin
      if UI.Is_Empty (Box) or else Box.w < 40 or else Box.h < 40 then
         return;
      end if;
      UI.Draw_Sunken_Box (C, Box, Colors.field, Colors);
      Inner := (Box.x + 2, Box.y + 2, UI.Sub_Clamp (Box.w, 4), UI.Sub_Clamp (Box.h, 4));
      Need_SB := Total_H > Inner.h and then Inner.w > 24;
      if Need_SB then
         View_R := (Inner.x, Inner.y, Inner.w - 16, Inner.h);
         V.Stream_Max_Scr := Total_H - View_R.h;
         V.Stream_Scroll := Natural'Min (V.Stream_Scroll, V.Stream_Max_Scr);
         W.Vertical_Scrollbar
           (C, UI_St, Map, ID_Stream_Scroll,
            (Inner.x + Inner.w - 14, Inner.y, 14, Inner.h),
            Box, Colors, 0, Total_H - 1, V.Stream_Scroll, Res, View_R.h,
            retainedInput => True, wheelArea => Box, wheelStep => Row_H);
         V.Stream_Scroll := Natural'Min (V.Stream_Scroll, V.Stream_Max_Scr);
      else
         View_R := Inner;
         V.Stream_Max_Scr := 0;
         V.Stream_Scroll := 0;
      end if;

      Clip_C := UI.With_Clip (C, View_R);
      for Pos in 1 .. V.Model.Visible_Count loop
         declare
            Idx    : constant Positive := V.Model.Visible_IDs (Pos);
            It     : CF.Feed_Item renames V.Model.Items (Idx);
            R_Y    : constant Integer := Integer (View_R.y) + (Pos - 1) * Integer (Row_H) - Integer (V.Stream_Scroll);
            Is_Sel : constant Boolean := V.Model.Selected_Item = Idx;
            CID    : constant Ctl.Control_ID := ID_Item_Base + Ctl.Control_ID (Pos - 1);
         begin
            if R_Y + Integer (Row_H) > Integer (View_R.y)
              and then R_Y < Integer (View_R.y + View_R.h)
            then
               declare
                  Y0      : constant Natural := Natural (Integer'Max (0, R_Y));
                  Full_R  : constant UI.Rect := (View_R.x, Y0, View_R.w, Row_H);
                  Hot     : constant Boolean :=
                    UI_St.pointer.enabled and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Full_R);
                  Fg_Head : constant UI.Color := (if Is_Sel then Colors.selectionText else Colors.text);
                  Fg_Meta : constant UI.Color :=
                    (if Is_Sel
                     then UI.Blend (Colors.selectionText, Colors.selection, 210)
                     else Colors.muted);
                  Icon_K  : constant Toolbar_Icon_Kind := Source_Small_Icon (It.Kind);
                  Src_L   : constant String := It.Source_Name (1 .. It.Source_Len);
                  Date_S  : constant String :=
                    (if It.Kind = CF.Src_Podcast and then It.Duration_Secs > 0
                     then Trim_Img (It.Duration_Secs / 60) & "m"
                     else It.Date_Text (1 .. It.Date_Len));
                  Date_W  : constant Natural := UI.UI_Text_Width (Date_S);
                  Src_W   : constant Natural := UI.Sub_Clamp (View_R.w, 46 + Date_W);
                  Head_W  : constant Natural := UI.Sub_Clamp (View_R.w, 22);
                  Lines   : Natural := 0;
               begin
                  if R_Y >= Integer (View_R.y)
                    and then R_Y + Integer (Row_H) <= Integer (View_R.y + View_R.h)
                  then
                     Ctl.Add_Button (Map, CID, Full_R, View_R);
                     Ctl.Record_Semantic
                       (Map, CID, A11y.Role_List_Item, Full_R,
                        It.Title (1 .. It.Title_Len),
                        state => (Selected => Is_Sel, others => False));
                  end if;

                  if Is_Sel then
                     UI.Fill_Rect (Clip_C, Full_R, Colors.selection);
                  elsif Hot then
                     UI.Fill_Rect
                       (Clip_C, Full_R,
                        UI.Blend (Colors.highlight, Colors.field, (if Dark then 24 else 110)));
                  end if;

                  --  Unread dot indicator (classic quiet feed reader affordance)
                  if It.Unread then
                     UI.Fill_Rect
                       (Clip_C, (View_R.x + 5, Y0 + 13, 5, 5),
                        (if Is_Sel then Colors.selectionText else Colors.accent));
                  end if;

                  --  Row 1: 16px isometric source icon + source name + right-aligned date/duration
                  I.Draw_Icon (Clip_C, (View_R.x + 14, Y0 + 7, 16, 16), V.Toolbar_Icons (Icon_K));
                  Draw_Wrapped_Lines
                    (Clip_C, View_R.x + 34, Y0 + 8, Src_W, 1, Src_L,
                     B.Muted_Text, Fg_Meta, M.Line_Height, Lines);
                  UI.Draw_UI_Text_Transparent
                    (Clip_C, View_R.x + UI.Sub_Clamp (View_R.w, Date_W + 8), Y0 + 8,
                     Date_S, Fg_Meta);

                  --  Row 2-3: 2-line wrapped headline (bold if unread, regular if read)
                  Draw_Wrapped_Lines
                    (Clip_C, View_R.x + 14, Y0 + 28, Head_W, 2,
                     It.Title (1 .. It.Title_Len),
                     (if It.Unread then B.Heading_Text else B.Body_Text),
                     Fg_Head, M.Line_Height, Lines);
                  pragma Unreferenced (Lines);

                  --  Subtle row separator
                  if not Is_Sel then
                     UI.Fill_Rect
                       (Clip_C, (View_R.x + 10, Y0 + Row_H - 1, UI.Sub_Clamp (View_R.w, 20), 1),
                        UI.Blend (Colors.edge, Colors.field, 140));
                  end if;
               end;
            end if;
         end;
      end loop;
   end Draw_Stream_Pane;

   ---------------------------------------------------------------------------
   --  Build Subscribe Modal Tree (auto-sized Begin_Modal + Begin_Form)
   ---------------------------------------------------------------------------
   procedure Render_Subscribe_Modal
     (V        : aliased in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      Bounds   : UI.Rect;
      Colors   : UI.Theme;
      Extras   : BR.Render_Extras;
      Action   : in out Host_Action)
   is
      Modal_Box : UI.Rect;
      Title_Txt : constant String := LE.Content (V.Sub_Title);
      URL_Txt   : constant String := LE.Content (V.Sub_URL);
      T_Rect    : UI.Rect;
      U_Rect    : UI.Rect;
   begin
      --  Clear background controls so Audit_Layout sees only the modal controls
      --  (zero overlap with controls underneath the modal).
      Ctl.Clear (Controls);
      TT.Clear (V.Tips);

      B.Clear (V.Modal_Layout);
      B.Begin_Modal (V.Modal_Layout, "Subscribe to Feed", Min_Width => 440);
         B.Begin_Row (V.Modal_Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
            B.Add_Icon (V.Modal_Layout, Hero_Slot (Hero_Web), Edge => 32);
            B.Add_Wrapping_Label
              (V.Modal_Layout,
               "Add an RSS 2.0, Atom 1.0, or Podcast XML feed. Content is fetched and sanitized locally with zero tracking.",
               B.Body_Text);
         B.End_Box (V.Modal_Layout);

         B.Begin_Form (V.Modal_Layout);
            B.Begin_Form_Row (V.Modal_Layout, "Name");
               B.Add_Block
                 (V.Modal_Layout, ID_Sub_Title,
                  B.Expand_Hint (Minimum => 200, Preferred => 280),
                  B.Fixed_Hint (M.Default_Input_Height));
            B.End_Box (V.Modal_Layout);

            B.Begin_Form_Row (V.Modal_Layout, "Feed URL");
               B.Add_Block
                 (V.Modal_Layout, ID_Sub_URL,
                  B.Expand_Hint (Minimum => 200, Preferred => 280),
                  B.Fixed_Hint (M.Default_Input_Height));
               B.Add_Context_Help
                 (V.Modal_Layout, ID_Help_OPML,
                  Title => "RSS, Atom & OPML",
                  Text  => "Supports standard RSS 2.0, Atom 1.0, and podcast enclosure feeds." & ASCII.LF
                           & "Subscriptions are stored locally under @home/Feeds/ and can be "
                           & "imported or exported as standard OPML 2.0 XML via feeds.export-opml.");
            B.End_Box (V.Modal_Layout);

            B.Begin_Form_Row (V.Modal_Layout, "Audio");
               B.Add_Checkbox
                 (V.Modal_Layout, "Podcast audio feed",
                  Checked => V.Sub_Is_Podcast, Id => ID_Chk_Sub_Pod);
            B.End_Box (V.Modal_Layout);
         B.End_Box (V.Modal_Layout);

         if V.Sub_Error_Len > 0 then
            B.Add_Badge (V.Modal_Layout, V.Sub_Error (1 .. V.Sub_Error_Len), B.Badge_Danger);
         end if;

         B.Begin_Action_Bar (V.Modal_Layout);
            B.Add_Button (V.Modal_Layout, "Cancel", ID_Btn_SubCanc);
            B.Add_Button (V.Modal_Layout, "Add Feed", ID_Btn_SubAdd, Tone => B.Button_Accent);
         B.End_Box (V.Modal_Layout);
      B.End_Box (V.Modal_Layout);

      B.Arrange_Modal (V.Modal_Layout, Bounds, Modal_Box);

      Current_View := V'Unchecked_Access;
      BR.Draw (C, UI_St, Controls, V.Modal_Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
      Current_View := null;

      T_Rect := B.Bounds (V.Modal_Layout, ID_Sub_Title);
      if not UI.Is_Empty (T_Rect) then
         Ctl.Add (Controls, ID_Sub_Title, T_Rect, Bounds, UI.Pointer_Text);
         Ctl.Record_Semantic (Controls, ID_Sub_Title, A11y.Role_Text_Field, T_Rect, "Feed Name");
         UI.Draw_Text_Edit_Field
           (C, T_Rect, Colors, Title_Txt,
            LE.Cursor (V.Sub_Title) - 1,
            LE.Selection_First (V.Sub_Title) - 1,
            LE.Selection_Last (V.Sub_Title) - 1,
            focused     => (V.Focus = Focus_Sub_Title),
            hot         => False,
            placeholder => "e.g. LWN.net / Rust Blog");
      end if;

      U_Rect := B.Bounds (V.Modal_Layout, ID_Sub_URL);
      if not UI.Is_Empty (U_Rect) then
         Ctl.Add (Controls, ID_Sub_URL, U_Rect, Bounds, UI.Pointer_Text);
         Ctl.Record_Semantic (Controls, ID_Sub_URL, A11y.Role_Text_Field, U_Rect, "Feed URL");
         UI.Draw_Text_Edit_Field
           (C, U_Rect, Colors, URL_Txt,
            LE.Cursor (V.Sub_URL) - 1,
            LE.Selection_First (V.Sub_URL) - 1,
            LE.Selection_Last (V.Sub_URL) - 1,
            focused     => (V.Focus = Focus_Sub_URL),
            hot         => False,
            placeholder => "https://example.org/feed.xml");
      end if;

      pragma Unreferenced (Modal_Box, Action);
   end Render_Subscribe_Modal;

   ---------------------------------------------------------------------------
   --  Main Render (Boxes App Shell: Toolbar + Splits + Reader + Podcast Bar)
   ---------------------------------------------------------------------------
   procedure Render
     (V        : aliased in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      Bounds   : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Action   : out Host_Action)
   is
      pragma Unreferenced (Damage);
      Ignored      : Boolean;
      Has_Modal    : constant Boolean :=
        V.Model.Active_Mode = FM.Mode_Subscribe or else MD.Is_Open (V.Help_Dialog);
      Search_Txt   : constant String := LE.Content (V.Search_Edit);
      Has_Search   : constant Boolean := Search_Txt'Length > 0;
      Has_Pod      : constant Boolean := V.Model.Podcast_Idx in 1 .. V.Model.Item_Count;
      Is_Paper     : constant Boolean := V.Model.Active_Mode = FM.Mode_Newspaper;
      Outer_Pos    : Natural;
      Inner_Pos    : Natural;
      Right_Est    : Natural;
   begin
      Action := Action_None;
      if not V.Initialized then
         Initialize (V);
      end if;

      --  Pull any retained drag/scroll values BEFORE clearing Control_Map.
      Ignored := BR.Pull_Value (Controls, ID_Split_Outer, V.Outer_Split);
      Ignored := BR.Pull_Value (Controls, ID_Split_Inner, V.Inner_Split);
      Ignored := BR.Pull_Value (Controls, ID_Sidebar_Scroll, V.Sidebar_Scroll);
      Ignored := BR.Pull_Value (Controls, ID_Stream_Scroll, V.Stream_Scroll);
      Ignored := BR.Pull_Value (Controls, ID_Scroll_Reader, V.Reader_Scroll);
      Ignored := BR.Pull_Value (Controls, ID_Scroll_Paper, V.Paper_Scroll);
      Ignored := BR.Pull_Value (Controls, ID_Scroll_Empty, V.Empty_Scroll);
      pragma Unreferenced (Ignored);

      Ctl.Clear (Controls);
      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Bounds, Colors.face);

      if Bounds.w < 680 or else Bounds.h < 340 then
         UI.Labels.Label
           (C, (16, 16, UI.Sub_Clamp (Bounds.w, 32), M.Default_Label_Height),
            Colors, "Enlarge this window to read Daily Brief.");
         return;
      end if;

      Outer_Pos := Natural'Max (180, Natural'Min (V.Outer_Split, Natural'Max (180, Bounds.w * 23 / 100)));
      Right_Est := UI.Sub_Clamp (Bounds.w, Outer_Pos + 32);
      Inner_Pos := Natural'Max (228, Natural'Min (V.Inner_Split, Natural'Max (228, Right_Est * 37 / 100)));

      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => M.Space_M, Spacing => M.Space_S);
         --------------------------------------------------------------------
         --  1. Machined Alloy Top Toolbar
         --------------------------------------------------------------------
         B.Begin_Toolbar (V.Layout, Spacing => M.Space_XS + 2, Pad_X => M.Space_S);
            B.Add_Segmented
              (V.Layout, "Stream|Newspaper",
               Selected_Index => (if Is_Paper then 1 else 0),
               First_Id       => ID_Seg_Mode);
            BR.Add_Icon_Button
              (V.Layout, "Subscribe", ID_Btn_Subscribe,
               Icon_Slot => Toolbar_Slot (Icon_Web),
               Icon_Size => 16);
            BR.Add_Icon_Button
              (V.Layout, "PDF", ID_Btn_ExportPDF,
               Icon_Slot       => Toolbar_Slot (Icon_Pdf),
               Icon_Size       => 16,
               Accessible_Name => "Export Morning Edition PDF");
            B.Add_Block
              (V.Layout, ID_Search_Field,
               B.Expand_Hint (Minimum => 84, Preferred => 220),
               B.Fixed_Hint (M.Default_Input_Height));
            if Has_Search then
               B.Add_Button (V.Layout, "Clear", ID_Btn_Clear_Search);
            end if;
            B.Add_Checkbox
              (V.Layout, "VIP Alerts",
               Checked => V.Model.VIP_Alerts,
               Id      => ID_Chk_Alerts);
            BR.Add_Icon_Button
              (V.Layout, "Refresh", ID_Btn_Refresh,
               Icon_Slot => Toolbar_Slot (Icon_Sync),
               Icon_Size => 16);
            B.Add_Context_Help
              (V.Layout, ID_Help_Shield,
               Title => "Reader Shield & Local Privacy",
               Text  => "Local-only RSS, Atom, and Podcast reader with zero tracking." & ASCII.LF
                        & "Scripts, styles, and remote tracker pixels are stripped before display. "
                        & "Daily Brief runs in a zero-exec sandbox (no browser or shell launch) and "
                        & "exports subscriptions as standard OPML 2.0 XML.");
         B.End_Box (V.Layout);

         --------------------------------------------------------------------
         --  2. Main Content Split: Sources Rail | Stream + Reader / Broadsheet
         --------------------------------------------------------------------
         B.Begin_Split
           (V.Layout, ID_Split_Outer,
            Position     => Outer_Pos,
            Min_First    => 180,
            Min_Second   => 500,
            Divider_Size => 7);

            --  Left pane: Sources sidebar
            B.Begin_Section (V.Layout, "Sources", Padding => M.Space_S, Height_Growth => B.Fill);
               B.Add_Block
                 (V.Layout, ID_Sidebar_Pane,
                  B.Expand_Hint (Minimum => 156),
                  B.Expand_Hint (Minimum => 120),
                  Scrolls => True);
            B.End_Box (V.Layout);

            --  Right side: Newspaper Broadsheet OR 2-Pane Stream + Reader
            if Is_Paper then
               B.Begin_Section (V.Layout, "Morning Edition", Padding => M.Space_S, Height_Growth => B.Fill);
                  B.Begin_Scroll
                    (V.Layout, ID_Scroll_Paper,
                     Scroll_Y => V.Paper_Scroll,
                     Padding  => M.Space_M,
                     Spacing  => M.Space_S,
                     Sunken   => True);
                     --  Broadsheet Masthead
                     B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Hero_Slot (Hero_Docs), Edge => 32);
                        B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                           B.Add_Wrapping_Label (V.Layout, "THE CUBIT DAILY BRIEF", B.Heading_Text);
                           declare
                              DL : constant String :=
                                V.Model.Dateline (1 .. V.Model.Dateline_Len)
                                & (if V.Model.Weather_Len > 0
                                   then "  ·  " & V.Model.Weather_Text (1 .. V.Model.Weather_Len)
                                   else "")
                                & "  ·  Zero Trackers";
                           begin
                              B.Add_Wrapping_Label (V.Layout, DL, B.Muted_Text);
                           end;
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     B.Add_Separator (V.Layout);

                     --  At a Glance Card
                     B.Begin_Card (V.Layout, Padding => M.Space_S, Spacing => M.Space_XS);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           (if V.Model.LLM_Brief_Used
                            then "At a Glance — Local LLM Briefing"
                            else "At a Glance"),
                           B.Heading_Text);
                        if V.Model.Bullet_1_Len > 0 then
                           B.Add_Wrapping_Label (V.Layout, "• " & V.Model.Bullet_1 (1 .. V.Model.Bullet_1_Len), B.Body_Text);
                        end if;
                        if V.Model.Bullet_2_Len > 0 then
                           B.Add_Wrapping_Label (V.Layout, "• " & V.Model.Bullet_2 (1 .. V.Model.Bullet_2_Len), B.Body_Text);
                        end if;
                        if V.Model.Bullet_3_Len > 0 then
                           B.Add_Wrapping_Label (V.Layout, "• " & V.Model.Bullet_3 (1 .. V.Model.Bullet_3_Len), B.Body_Text);
                        end if;
                     B.End_Box (V.Layout);

                     if V.Model.Item_Count = 0 then
                        B.Add_Wrapping_Label
                          (V.Layout,
                           "No stories for today's edition yet. Switch to Stream view to follow feeds.",
                           B.Muted_Text);
                     else
                        for Idx in 1 .. Natural'Min (V.Model.Item_Count, 8) loop
                           declare
                              It : CF.Feed_Item renames V.Model.Items (Idx);
                           begin
                              B.Add_Separator (V.Layout);
                              B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Toolbar_Slot (Source_Small_Icon (It.Kind)), Edge => 16);
                                 B.Add_Wrapping_Label
                                   (V.Layout,
                                    (if Idx = 1 then "Lead Story · " else "")
                                    & It.Source_Name (1 .. It.Source_Len)
                                    & " · " & It.Date_Text (1 .. It.Date_Len)
                                    & " · " & Trim_Img (It.Score_Pct) & "% match",
                                    B.Muted_Text);
                              B.End_Box (V.Layout);
                              B.Add_Wrapping_Label (V.Layout, It.Title (1 .. It.Title_Len), B.Heading_Text);
                              Add_Paragraphs (V.Layout, It.Body_Text (1 .. It.Body_Len), B.Body_Text);
                           end;
                        end loop;
                     end if;
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            else
               B.Begin_Split
                 (V.Layout, ID_Split_Inner,
                  Position     => Inner_Pos,
                  Min_First    => 228,
                  Min_Second   => 272,
                  Divider_Size => 7);

                  --  Middle Pane: Story Stream List
                  B.Begin_Section
                    (V.Layout, FM.Nav_Label (V.Model.Active_Nav),
                     Padding => M.Space_S, Height_Growth => B.Fill);
                     if V.Model.Visible_Count = 0 then
                        B.Begin_Scroll
                          (V.Layout, ID_Scroll_Empty,
                           Scroll_Y => V.Empty_Scroll,
                           Padding  => M.Space_S,
                           Spacing  => M.Space_S,
                           Sunken   => True);
                           B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                              B.Add_Icon (V.Layout, Hero_Slot (Hero_Feeds), Edge => 32);
                              B.Add_Label (V.Layout, "No stories yet", B.Heading_Text);
                           B.End_Box (V.Layout);
                           B.Add_Wrapping_Label
                             (V.Layout,
                              (if Has_Search
                               then "No stories match the current filter. Clear the filter to see all stories."
                               elsif V.Model.Sub_Count = 0
                               then "Follow a feed from Suggested Feeds on the right, or click Subscribe to add any RSS, Atom, or Podcast URL."
                               else "Subscribed to " & Trim_Img (V.Model.Sub_Count)
                                    & " feed(s). Click Refresh to fetch the latest stories."),
                              B.Muted_Text);
                        B.End_Box (V.Layout);
                     else
                        B.Add_Block
                          (V.Layout, ID_Stream_List,
                           B.Expand_Hint (Minimum => 196),
                           B.Expand_Hint (Minimum => 120),
                           Scrolls => True);
                     end if;
                  B.End_Box (V.Layout);

                  --  Right Pane: Morning Briefing + Article Reader OR Suggested Feeds
                  B.Begin_Section
                    (V.Layout,
                     (if V.Model.Selected_Item in 1 .. V.Model.Item_Count
                      then "Reader" else "Suggested Feeds"),
                     Padding => M.Space_S, Height_Growth => B.Fill);
                     B.Begin_Scroll
                       (V.Layout, ID_Scroll_Reader,
                        Scroll_Y => V.Reader_Scroll,
                        Padding  => M.Space_M,
                        Spacing  => M.Space_S,
                        Sunken   => True);

                        --  At a Glance Morning Briefing card (on Briefing view or empty welcome)
                        if V.Model.Active_Nav = FM.Nav_Briefing or else V.Model.Selected_Item = 0 then
                           B.Begin_Card (V.Layout, Padding => M.Space_S, Spacing => M.Space_XS);
                              B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Toolbar_Slot (Icon_Feeds), Edge => 16);
                                 B.Add_Wrapping_Label
                                   (V.Layout,
                                    (if V.Model.Dateline_Len > 0
                                     then V.Model.Dateline (1 .. V.Model.Dateline_Len)
                                     else "Daily Brief"),
                                    B.Heading_Text);
                                 B.Add_Context_Help
                                   (V.Layout, ID_Help_Ranking,
                                    Title => "Private Local Ranking",
                                    Text  => "Stories are ranked on-device with zero cloud uploads." & ASCII.LF
                                             & "Use More or Less on any story to train your local topic weights. "
                                             & "When a local LLM provider updates feeds.set-briefing, At a Glance "
                                             & "bullets are synthesized entirely on this machine.");
                              B.End_Box (V.Layout);

                              if V.Model.Weather_Len > 0 then
                                 B.Begin_Row (V.Layout, Spacing => M.Space_XS, Align => B.Align_Center, Width_Growth => B.Fill);
                                    B.Add_Icon (V.Layout, Toolbar_Slot (Icon_Weather), Edge => 16);
                                    B.Add_Wrapping_Label
                                      (V.Layout, V.Model.Weather_Text (1 .. V.Model.Weather_Len), B.Muted_Text);
                                 B.End_Box (V.Layout);
                              end if;

                              if V.Model.Bullet_1_Len > 0 then
                                 B.Add_Wrapping_Label (V.Layout, "• " & V.Model.Bullet_1 (1 .. V.Model.Bullet_1_Len), B.Body_Text);
                              end if;
                              if V.Model.Bullet_2_Len > 0 then
                                 B.Add_Wrapping_Label (V.Layout, "• " & V.Model.Bullet_2 (1 .. V.Model.Bullet_2_Len), B.Body_Text);
                              end if;
                              if V.Model.Bullet_3_Len > 0 then
                                 B.Add_Wrapping_Label (V.Layout, "• " & V.Model.Bullet_3 (1 .. V.Model.Bullet_3_Len), B.Body_Text);
                              end if;
                           B.End_Box (V.Layout);
                        end if;

                        if V.Model.Selected_Item in 1 .. V.Model.Item_Count then
                           declare
                              It     : CF.Feed_Item renames V.Model.Items (V.Model.Selected_Item);
                              Byline : constant String :=
                                It.Source_Name (1 .. It.Source_Len)
                                & " · " & It.Date_Text (1 .. It.Date_Len)
                                & " · " & Trim_Img (It.Score_Pct) & "% match"
                                & (if It.Blocked_Trackers = 1 then " · 1 tracker stripped"
                                   elsif It.Blocked_Trackers > 1
                                   then " · " & Trim_Img (It.Blocked_Trackers) & " trackers stripped"
                                   else "");
                              Int_L  : constant String :=
                                (if It.Vote = CF.Vote_Interesting then "More *" else "More");
                              Less_L : constant String :=
                                (if It.Vote = CF.Vote_Less then "Less *" else "Less");
                              Save_L : constant String :=
                                (if It.Saved then "Saved" else "Save");
                           begin
                              --  Article Hero Header with 32px CuBit Isometric source icon
                              B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Hero_Slot (Source_Hero_Icon (It.Kind)), Edge => 32);
                                 B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                                    B.Add_Wrapping_Label (V.Layout, It.Title (1 .. It.Title_Len), B.Heading_Text);
                                    B.Add_Wrapping_Label (V.Layout, Byline, B.Muted_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              --  Direct Action Row (wraps cleanly on narrow windows)
                              B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
                                 B.Add_Button
                                   (V.Layout, Int_L, ID_Btn_Interest,
                                    Tone => (if It.Vote = CF.Vote_Interesting then B.Button_Accent else B.Button_Normal));
                                 B.Add_Button
                                   (V.Layout, Less_L, ID_Btn_Less,
                                    Tone => (if It.Vote = CF.Vote_Less then B.Button_Danger else B.Button_Normal));
                                 BR.Add_Icon_Button
                                   (V.Layout, Save_L, ID_Btn_SaveNote,
                                    Icon_Slot => Toolbar_Slot (Icon_Bookmark),
                                    Icon_Size => 16,
                                    Selected  => It.Saved);
                                 if It.Link_Len > 0 then
                                    BR.Add_Icon_Button
                                      (V.Layout, "Copy URL", ID_Btn_CopyURL,
                                       Icon_Slot => Toolbar_Slot (Icon_Clipboard),
                                       Icon_Size => 16);
                                 end if;
                              B.End_Box (V.Layout);

                              B.Add_Separator (V.Layout);
                              Add_Paragraphs (V.Layout, It.Body_Text (1 .. It.Body_Len), B.Body_Text);
                              B.Add_Separator (V.Layout);

                              B.Add_Wrapping_Label
                                (V.Layout,
                                 "Learned affinities: " & CF.Format_Top_Affinities (V.Model.Profile),
                                 B.Muted_Text);
                           end;
                        else
                           --  Calm Suggested Feeds Catalog (zero category or "Subscribed" pills)
                           B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                              B.Add_Icon (V.Layout, Hero_Slot (Hero_Web), Edge => 32);
                              B.Begin_Column (V.Layout, Spacing => M.Space_XS, Width_Growth => B.Fill);
                                 B.Add_Wrapping_Label (V.Layout, "Choose Feeds to Follow", B.Heading_Text);
                                 B.Add_Wrapping_Label
                                   (V.Layout,
                                    "Follow any curated feed below, or use Subscribe in the toolbar for a custom URL.",
                                    B.Muted_Text);
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);

                           for S_Idx in FM.Suggested_Feed_Index loop
                              declare
                                 Title_S : constant String := FM.Suggested_Title (S_Idx);
                                 URL_S   : constant String := FM.Suggested_URL (S_Idx);
                                 Cat_S   : constant String := FM.Suggested_Category (S_Idx);
                                 Subbed  : constant Boolean := FM.Is_Subscribed_URL (V.Model, URL_S);
                                 Icon_K  : constant Toolbar_Icon_Kind :=
                                   (if FM.Suggested_Is_Podcast (S_Idx) then Icon_Podcast else Icon_Web);
                              begin
                                 B.Begin_Card (V.Layout, Padding => M.Space_S, Spacing => M.Space_XS);
                                    B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                                       B.Add_Icon (V.Layout, Toolbar_Slot (Icon_K), Edge => 16);
                                       B.Add_Wrapping_Label (V.Layout, Title_S, B.Heading_Text);
                                    B.End_Box (V.Layout);
                                    B.Add_Wrapping_Label (V.Layout, Display_Host (URL_S), B.Muted_Text);
                                    B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                                       B.Add_Label (V.Layout, Cat_S, B.Muted_Text);
                                       B.Add_Glue (V.Layout);
                                       if Subbed then
                                          B.Add_Label (V.Layout, "Following", B.Muted_Text);
                                       else
                                          B.Add_Button
                                            (V.Layout, "Follow",
                                             ID_Sug_Base + Ctl.Control_ID (FM.Suggested_Feed_Index'Pos (S_Idx) - 1));
                                       end if;
                                    B.End_Box (V.Layout);
                                 B.End_Box (V.Layout);
                              end;
                           end loop;
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end if;
         B.End_Box (V.Layout);

         --------------------------------------------------------------------
         --  3. Slim Full-Width Podcast Transport Bar (only when available)
         --------------------------------------------------------------------
         if Has_Pod then
            declare
               Pod     : CF.Feed_Item renames V.Model.Items (V.Model.Podcast_Idx);
               Dur     : constant Natural := (if Pod.Duration_Secs > 0 then Pod.Duration_Secs else 2895);
               Pos_S   : constant Natural := Natural'Min (V.Model.Podcast_Pos_S, Dur);
               Time_S  : constant String := CF.Format_Duration (Pos_S) & " / " & CF.Format_Duration (Dur);
               Play_L  : constant String := (if V.Model.Podcast_Playing then "Pause" else "Play");
               Speed_L : constant String := FM.Speed_Label (V.Model.Podcast_Speed);
               Title_S : constant String :=
                 Pod.Source_Name (1 .. Pod.Source_Len) & " — " & Pod.Title (1 .. Pod.Title_Len);
            begin
               B.Begin_Panel (V.Layout, Padding => M.Space_XS + 2, Spacing => M.Space_XS);
                  B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Icon (V.Layout, Toolbar_Slot (Icon_Podcast), Edge => 16);
                     B.Add_Wrapping_Label (V.Layout, Title_S, B.Body_Text);
                     B.Add_Button (V.Layout, "-15s", ID_Btn_Pod_Back);
                     BR.Add_Icon_Button
                       (V.Layout, Play_L, ID_Btn_Pod_Play,
                        Icon_Slot => Toolbar_Slot
                          (if V.Model.Podcast_Playing then Icon_Media_Pause else Icon_Media_Play),
                        Icon_Size => 16,
                        Tone => (if V.Model.Podcast_Playing then B.Button_Accent else B.Button_Normal));
                     B.Add_Button (V.Layout, "+30s", ID_Btn_Pod_Fwd);
                     B.Add_Block (V.Layout, ID_Pod_Progress, B.Fixed_Hint (84), B.Fixed_Hint (10));
                     B.Add_Label (V.Layout, Time_S, B.Muted_Text);
                     B.Add_Button (V.Layout, Speed_L, ID_Btn_Pod_Speed);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end;
         end if;

         --------------------------------------------------------------------
         --  4. Quiet Bottom Status Bar
         --------------------------------------------------------------------
         B.Add_Status_Bar (V.Layout, ID_Status_Bar);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Bounds);
      BR.Clamp_Scroll (V.Layout, ID_Scroll_Reader, V.Reader_Scroll);
      BR.Clamp_Scroll (V.Layout, ID_Scroll_Paper, V.Paper_Scroll);
      BR.Clamp_Scroll (V.Layout, ID_Scroll_Empty, V.Empty_Scroll);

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
         Idle_St : UI.State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Has_Modal then
            BR.Draw (C, Idle_St, Controls, V.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Controls, V.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctl.NO_CONTROL;

         --  Handle immediate-mode toolbar activations (Segmented & Icon_Button).
         if not Has_Modal then
            if BR.Activated (V.Layout, ID_Seg_Mode) then
               declare
                  Sel : constant Natural := BR.Value_Of (V.Layout, ID_Seg_Mode);
               begin
                  V.Model.Active_Mode := (if Sel = 1 then FM.Mode_Newspaper else FM.Mode_Stream);
                  V.Show_Notice := True;
                  Action := Action_State_Changed;
               end;
            elsif BR.Activated (V.Layout, ID_Btn_Subscribe) then
               V.Model.Active_Mode := FM.Mode_Subscribe;
               V.Focus := Focus_Sub_Title;
               V.Sub_Error_Len := 0;
               Action := Action_State_Changed;
            elsif BR.Activated (V.Layout, ID_Btn_ExportPDF) then
               V.Show_Notice := True;
               Action := Action_Export_PDF;
            elsif BR.Activated (V.Layout, ID_Btn_Refresh) then
               FM.Recompute_Scores_And_Sort (V.Model);
               FM.Rebuild_Visible (V.Model);
               V.Show_Notice := True;
               Action := Action_State_Changed;
            elsif BR.Activated (V.Layout, ID_Btn_SaveNote) then
               FM.Save_Selected_To_Notes (V.Model);
               V.Show_Notice := True;
               Action := Action_State_Changed;
            elsif BR.Activated (V.Layout, ID_Btn_CopyURL) then
               FM.Copy_Selected_URL (V.Model);
               V.Show_Notice := True;
               Action := Action_State_Changed;
            elsif BR.Activated (V.Layout, ID_Btn_Pod_Play) then
               FM.Toggle_Podcast_Play (V.Model);
               V.Show_Notice := True;
               Action := Action_State_Changed;
            end if;
         end if;

         --  Toolbar live search field
         declare
            FR : constant UI.Rect := B.Bounds (V.Layout, ID_Search_Field);
         begin
            if not UI.Is_Empty (FR) then
               Ctl.Add (Controls, ID_Search_Field, FR, Bounds, UI.Pointer_Text);
               Ctl.Record_Semantic (Controls, ID_Search_Field, A11y.Role_Text_Field, FR, "Filter feeds");
               UI.Draw_Text_Edit_Field
                 (C, FR, Colors, Search_Txt,
                  LE.Cursor (V.Search_Edit) - 1,
                  LE.Selection_First (V.Search_Edit) - 1,
                  LE.Selection_Last (V.Search_Edit) - 1,
                  focused     => (V.Focus = Focus_Search and then not Has_Modal),
                  hot         => False,
                  placeholder => "Filter...");
            end if;
         end;

         --  Custom panes (Sources rail & Story list)
         V.Sidebar_Bounds := B.Bounds (V.Layout, ID_Sidebar_Pane);
         if Has_Modal then
            Draw_Sidebar_Pane (V, C, Idle_St, Controls, Colors);
         else
            Draw_Sidebar_Pane (V, C, UI_St, Controls, Colors);
         end if;

         if not Is_Paper and then V.Model.Visible_Count > 0 then
            V.Stream_Bounds := B.Bounds (V.Layout, ID_Stream_List);
            if Has_Modal then
               Draw_Stream_Pane (V, C, Idle_St, Controls, Colors);
            else
               Draw_Stream_Pane (V, C, UI_St, Controls, Colors);
            end if;
         else
            V.Stream_Bounds := (others => 0);
         end if;

         --  Podcast progress bar block
         if Has_Pod then
            declare
               PR    : constant UI.Rect := B.Bounds (V.Layout, ID_Pod_Progress);
               Pod   : CF.Feed_Item renames V.Model.Items (V.Model.Podcast_Idx);
               Dur   : constant Natural := (if Pod.Duration_Secs > 0 then Pod.Duration_Secs else 2895);
               Pos_S : constant Natural := Natural'Min (V.Model.Podcast_Pos_S, Dur);
               Fill  : constant Natural := (if Dur > 0 and then PR.w > 2 then (PR.w * Pos_S) / Dur else 0);
            begin
               if not UI.Is_Empty (PR) then
                  UI.Draw_Sunken_Box (C, PR, Colors.field, Colors);
                  if Fill > 2 then
                     UI.Fill_Rect
                       (C, (PR.x + 1, PR.y + 1, Natural'Min (Fill, PR.w - 2), UI.Sub_Clamp (PR.h, 2)),
                        Colors.accent);
                  end if;
               end if;
            end;
         end if;

         --  Quiet Status Bar (raised keycaps + count; transient notice only after user action)
         declare
            Hints : SL.Line;
            Lead  : constant String :=
              (if V.Show_Notice and then V.Model.Status_Len > 0
               then V.Model.Status_Note (1 .. V.Model.Status_Len)
               else "");
            Right : constant String :=
              Trim_Img (V.Model.Sub_Count)
              & (if V.Model.Sub_Count = 1 then " feed · " else " feeds · ")
              & Trim_Img (FM.Total_Unread (V.Model)) & " unread";
         begin
            SL.Clear (Hints);
            SL.Add_Hint (Hints, K."+" (K.J), "next");
            SL.Add_Hint (Hints, K."+" (K.K), "prev");
            SL.Add_Hint (Hints, K."+" (K.P), "paper");
            SL.Add_Hint (Hints, K."+" (K.G), "pdf");
            SL.Add_Hint (Hints, K."+" (K.F5), "refresh");
            SL.Draw (C, B.Bounds (V.Layout, ID_Status_Bar), Colors, Lead, Hints, Right);
         end;

         --  Overlay Subscribe Modal OR Contextual Help Dialog / Tooltip
         if V.Model.Active_Mode = FM.Mode_Subscribe and then not MD.Is_Open (V.Help_Dialog) then
            Render_Subscribe_Modal (V, C, UI_St, Controls, Bounds, Colors, Extras, Action);
         end if;

         if MD.Is_Open (V.Help_Dialog) then
            Ctl.Clear (Controls);
            MD.Draw (C, V.Help_Dialog, Bounds, Colors, UI_St.pointer.x, UI_St.pointer.y);
         else
            TT.Draw (C, V.Tip, V.Tips, Bounds, Colors);
         end if;
      end;
   end Render;

   ---------------------------------------------------------------------------
   --  Subscribe Modal Submission Helper
   ---------------------------------------------------------------------------
   procedure Submit_Subscribe (V : in out View_State; Action : out Host_Action) is
      Added : Boolean := False;
      Acc   : Boolean := False;
      Title : constant String := LE.Content (V.Sub_Title);
      URL   : constant String := LE.Content (V.Sub_URL);
   begin
      Action := Action_None;
      if Title'Length = 0 or else URL'Length = 0 then
         Set_Sub_Error (V, "Enter both a feed name and URL");
         return;
      end if;
      FM.Subscribe (V.Model, Title, URL, V.Sub_Is_Podcast, Added);
      if Added then
         LE.Initialize (V.Sub_Title, "", Acc);
         LE.Initialize (V.Sub_URL, "", Acc);
         pragma Unreferenced (Acc);
         V.Sub_Is_Podcast := False;
         V.Sub_Error_Len := 0;
         V.Model.Active_Mode := FM.Mode_Stream;
         V.Focus := Focus_None;
         V.Show_Notice := True;
         Action := Action_State_Changed;
      else
         Set_Sub_Error (V, "Subscription limit reached");
      end if;
   end Submit_Subscribe;

   ---------------------------------------------------------------------------
   --  Keyboard, Text, Pointer, Wheel & Tooltip Handling
   ---------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Chg     : Boolean := False;
      Tip_Dmg : UI.Rect;
      use type CuBit.Keys.Key;
   begin
      Handled := False;
      Action := Action_None;
      TT.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => Key, Modifiers => Mods), Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if Mods (K.Ctrl) and then not Mods (K.Alt) and then not Mods (K.Shift) and then Key = K.Q then
         Action := Action_Close;
         Handled := True;
         return;
      end if;

      if Mods (K.Ctrl) and then not Mods (K.Alt) and then Key = K.F
        and then V.Model.Active_Mode /= FM.Mode_Subscribe
      then
         V.Focus := Focus_Search;
         LE.Select_All (V.Search_Edit);
         Handled := True;
         return;
      end if;

      if Key = K.Escape then
         if V.Model.Active_Mode = FM.Mode_Subscribe then
            V.Model.Active_Mode := FM.Mode_Stream;
            V.Focus := Focus_None;
            V.Sub_Error_Len := 0;
            Handled := True;
            Action := Action_State_Changed;
            return;
         elsif V.Focus /= Focus_None then
            V.Focus := Focus_None;
            Handled := True;
            return;
         elsif V.Model.Active_Mode = FM.Mode_Newspaper then
            V.Model.Active_Mode := FM.Mode_Stream;
            V.Show_Notice := False;
            Handled := True;
            Action := Action_State_Changed;
            return;
         elsif V.Show_Notice then
            V.Show_Notice := False;
            Handled := True;
            return;
         end if;
      end if;

      if V.Model.Active_Mode = FM.Mode_Subscribe then
         if Key = K.Tab then
            V.Focus := (if V.Focus = Focus_Sub_Title then Focus_Sub_URL else Focus_Sub_Title);
            Handled := True;
            return;
         elsif Key = K.Enter then
            Submit_Subscribe (V, Action);
            Handled := True;
            return;
         end if;
      end if;

      if V.Focus /= Focus_None then
         if Key = K.Backspace or else Key = K.Delete then
            case V.Focus is
               when Focus_Search =>
                  if Key = K.Backspace then LE.Backspace (V.Search_Edit, Chg);
                  else LE.Delete_Forward (V.Search_Edit, Chg); end if;
                  if Chg then FM.Set_Search (V.Model, LE.Content (V.Search_Edit)); end if;
               when Focus_Sub_Title =>
                  if Key = K.Backspace then LE.Backspace (V.Sub_Title, Chg);
                  else LE.Delete_Forward (V.Sub_Title, Chg); end if;
                  V.Sub_Error_Len := 0;
               when Focus_Sub_URL =>
                  if Key = K.Backspace then LE.Backspace (V.Sub_URL, Chg);
                  else LE.Delete_Forward (V.Sub_URL, Chg); end if;
                  V.Sub_Error_Len := 0;
               when Focus_None =>
                  null;
            end case;
            Handled := True;
            if Chg then Action := Action_State_Changed; end if;
            return;
         elsif Key = K.Left or else Key = K.Right then
            case V.Focus is
               when Focus_Search =>
                  LE.Move (V.Search_Edit, (if Key = K.Left then LE.Move_Left else LE.Move_Right),
                           Extend_Selection => Mods (K.Shift));
               when Focus_Sub_Title =>
                  LE.Move (V.Sub_Title, (if Key = K.Left then LE.Move_Left else LE.Move_Right),
                           Extend_Selection => Mods (K.Shift));
               when Focus_Sub_URL =>
                  LE.Move (V.Sub_URL, (if Key = K.Left then LE.Move_Left else LE.Move_Right),
                           Extend_Selection => Mods (K.Shift));
               when Focus_None =>
                  null;
            end case;
            Handled := True;
            return;
         elsif Key = K.Enter and then V.Focus = Focus_Search then
            V.Focus := Focus_None;
            Handled := True;
            return;
         end if;
      end if;

      if V.Focus = Focus_None and then not Mods (K.Ctrl) and then not Mods (K.Alt) then
         if Key = K.J or else Key = K.Down then
            FM.Step_Item (V.Model, 1);
            V.Reader_Scroll := 0;
            V.Show_Notice := False;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.K or else Key = K.Up then
            FM.Step_Item (V.Model, -1);
            V.Reader_Scroll := 0;
            V.Show_Notice := False;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.B then
            V.Model.Active_Mode := FM.Mode_Stream;
            FM.Select_Nav (V.Model, FM.Nav_Briefing);
            V.Show_Notice := False;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.P then
            FM.Toggle_Newspaper_Mode (V.Model);
            V.Paper_Scroll := 0;
            V.Show_Notice := True;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.G then
            V.Show_Notice := True;
            Handled := True;
            Action := Action_Export_PDF;
         elsif Key = K.N then
            V.Model.Active_Mode := FM.Mode_Subscribe;
            V.Focus := Focus_Sub_Title;
            V.Sub_Error_Len := 0;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.F5 then
            FM.Recompute_Scores_And_Sort (V.Model);
            FM.Rebuild_Visible (V.Model);
            V.Show_Notice := True;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.Equals then
            FM.Vote_Selected (V.Model, CF.Vote_Interesting);
            V.Show_Notice := True;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.Minus then
            FM.Vote_Selected (V.Model, CF.Vote_Less);
            V.Show_Notice := True;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.S then
            FM.Save_Selected_To_Notes (V.Model);
            V.Show_Notice := True;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.Space then
            FM.Toggle_Podcast_Play (V.Model);
            V.Show_Notice := True;
            Handled := True;
            Action := Action_State_Changed;
         elsif Key = K.Slash then
            V.Focus := Focus_Search;
            Handled := True;
         end if;
      end if;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Ch      : Character;
      Handled : out Boolean)
   is
      Chg : Boolean := False;
   begin
      case V.Focus is
         when Focus_Search =>
            LE.Insert (V.Search_Edit, [1 => Ch], Chg);
            if Chg then FM.Set_Search (V.Model, LE.Content (V.Search_Edit)); end if;
         when Focus_Sub_Title =>
            LE.Insert (V.Sub_Title, [1 => Ch], Chg);
            if Chg then V.Sub_Error_Len := 0; end if;
         when Focus_Sub_URL =>
            LE.Insert (V.Sub_URL, [1 => Ch], Chg);
            if Chg then V.Sub_Error_Len := 0; end if;
         when Focus_None =>
            null;
      end case;
      Handled := Chg;
   end Handle_Text;

   procedure Handle_Pointer
     (V        : in out View_State;
      Controls : in out Ctl.Control_Map;
      Hit      : Ctl.Control_ID;
      Act      : Ctl.Pointer_Action;
      X, Y     : Natural;
      Handled  : out Boolean;
      Host_Act : out Host_Action;
      Now_Ms   : Unsigned_64 := 0)
   is
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Host_Act := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, Act, X, Y, Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if Act = Ctl.Pointer_Move then
         TT.Pointer_At (V.Tip, V.Tips, Controls, X, Y, Now_Ms, Tip_Dmg);
         if not UI.Is_Empty (Tip_Dmg) then
            Handled := True;
         end if;
         return;
      end if;

      if Act = Ctl.Pointer_Press then
         TT.Dismiss (V.Tip, Tip_Dmg);
         if Hit = ID_Search_Field then
            V.Focus := Focus_Search;
            Handled := True;
         elsif Hit = ID_Sub_Title then
            V.Focus := Focus_Sub_Title;
            Handled := True;
         elsif Hit = ID_Sub_URL then
            V.Focus := Focus_Sub_URL;
            Handled := True;
         else
            if V.Focus /= Focus_None then
               V.Focus := Focus_None;
               Handled := True;
            end if;
         end if;
         return;
      end if;

      --  Pointer_Release: consume retained button/checkbox/list activations.
      if Act = Ctl.Pointer_Release and then Ctl.Take_Activated (Controls, Hit) then
         if Hit = ID_Help_Shield or else Hit = ID_Help_Ranking or else Hit = ID_Help_OPML then
            V.Activate_Help_ID := Hit;
            Handled := True;
         elsif Hit = ID_Btn_Clear_Search then
            declare
               Acc : Boolean := False;
            begin
               LE.Initialize (V.Search_Edit, "", Acc);
               pragma Unreferenced (Acc);
               FM.Set_Search (V.Model, "");
               V.Focus := Focus_None;
               Handled := True;
               Host_Act := Action_State_Changed;
            end;
         elsif Hit = ID_Chk_Alerts then
            FM.Toggle_VIP_Alerts (V.Model);
            V.Show_Notice := True;
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Chk_Sub_Pod then
            V.Sub_Is_Podcast := not V.Sub_Is_Podcast;
            Handled := True;
         elsif Hit = ID_Btn_SubAdd then
            Submit_Subscribe (V, Host_Act);
            Handled := True;
         elsif Hit = ID_Btn_SubCanc then
            V.Model.Active_Mode := FM.Mode_Stream;
            V.Focus := Focus_None;
            V.Sub_Error_Len := 0;
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Btn_Interest then
            FM.Vote_Selected (V.Model, CF.Vote_Interesting);
            V.Show_Notice := True;
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Btn_Less then
            FM.Vote_Selected (V.Model, CF.Vote_Less);
            V.Show_Notice := True;
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Btn_Pod_Back then
            FM.Skip_Podcast (V.Model, -15);
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Btn_Pod_Play then
            FM.Toggle_Podcast_Play (V.Model);
            V.Show_Notice := True;
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Btn_Pod_Fwd then
            FM.Skip_Podcast (V.Model, 30);
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit = ID_Btn_Pod_Speed then
            FM.Cycle_Podcast_Speed (V.Model);
            V.Show_Notice := True;
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit in ID_Nav_Base .. ID_Nav_Base + 6 then
            V.Focus := Focus_None;
            V.Stream_Scroll := 0;
            V.Reader_Scroll := 0;
            V.Show_Notice := False;
            FM.Select_Nav (V.Model, FM.Nav_Filter'Val (Natural (Hit - ID_Nav_Base)));
            Handled := True;
            Host_Act := Action_State_Changed;
         elsif Hit in ID_Item_Base .. ID_Item_Base + Ctl.Control_ID (FM.Max_Items - 1) then
            declare
               Pos : constant Positive := Positive (Hit - ID_Item_Base) + 1;
            begin
               if Pos <= V.Model.Visible_Count then
                  V.Focus := Focus_None;
                  V.Reader_Scroll := 0;
                  V.Show_Notice := False;
                  FM.Select_Item (V.Model, V.Model.Visible_IDs (Pos));
                  Handled := True;
                  Host_Act := Action_State_Changed;
               end if;
            end;
         elsif Hit in ID_Sug_Base .. ID_Sug_Base + Ctl.Control_ID (FM.Suggested_Feed_Count - 1) then
            declare
               S_Idx : constant FM.Suggested_Feed_Index :=
                 FM.Suggested_Feed_Index (Natural (Hit - ID_Sug_Base) + 1);
               Added : Boolean := False;
            begin
               FM.Subscribe_Suggested (V.Model, S_Idx, Added);
               if Added then
                  V.Show_Notice := True;
                  Handled := True;
                  Host_Act := Action_State_Changed;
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
      Target : constant B.Widget_Id := B.Scroll_Target (V.Layout, X, Y);
      Step   : constant Natural := 48;

      procedure Adjust (Scroll : in out Natural; Max_S : Natural) is
         Old : constant Natural := Scroll;
      begin
         if Delta_Y > 0 then
            Scroll := (if Scroll > Step then Scroll - Step else 0);
         elsif Delta_Y < 0 then
            Scroll := Natural'Min (Max_S, Scroll + Step);
         end if;
         Handled := Scroll /= Old;
      end Adjust;

      procedure Adjust_Box (Id : B.Widget_Id; Scroll : in out Natural) is
         VP, SB : UI.Rect;
         CH, Max_S, Clamped : Natural;
         Needs : Boolean;
      begin
         B.Scroll_Info (V.Layout, Id, VP, SB, CH, Max_S, Clamped, Needs);
         pragma Unreferenced (VP, SB, CH, Clamped);
         if Needs then
            Adjust (Scroll, Max_S);
         end if;
      end Adjust_Box;
   begin
      Handled := False;
      if V.Model.Active_Mode = FM.Mode_Subscribe or else MD.Is_Open (V.Help_Dialog) then
         return;
      end if;
      if Target = ID_Sidebar_Pane then
         Adjust (V.Sidebar_Scroll, V.Sidebar_Max_Scr);
      elsif Target = ID_Stream_List then
         Adjust (V.Stream_Scroll, V.Stream_Max_Scr);
      elsif Target = ID_Scroll_Reader then
         Adjust_Box (ID_Scroll_Reader, V.Reader_Scroll);
      elsif Target = ID_Scroll_Paper then
         Adjust_Box (ID_Scroll_Paper, V.Paper_Scroll);
      elsif Target = ID_Scroll_Empty then
         Adjust_Box (ID_Scroll_Empty, V.Empty_Scroll);
      end if;
   end Handle_Wheel;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip
     (V      : in out View_State;
      Damage : out UI.Rect)
   is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;

end Feeds_View;
