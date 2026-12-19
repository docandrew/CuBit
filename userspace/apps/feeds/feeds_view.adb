------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Feeds_View: 3-pane Alloy Daily Brief stream, calm
--  broadsheet Morning Edition Newspaper Reader mode + PDF 1.4 export, and
--  built-in Podcast transport bar (strictly existing CuBit.UI widgets).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Feeds;
with CuBit.Keys;
with CuBit.UI.Icons;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;

package body Feeds_View is
   package UI  renames CuBit.UI;
   package W   renames CuBit.UI.Widgets;
   package Ctl renames CuBit.UI.Controls;
   package Menus renames CuBit.UI.Menus;
   package SL  renames CuBit.UI.Status_Lines;
   package LE  renames Field_Edits;
   package FM  renames Feeds_Model;
   package CF  renames CuBit.Feeds;
   use type Ctl.Pointer_Action;
   use type FM.Nav_Filter, FM.Display_Mode;
   use type CF.Source_Kind, CF.Feedback_State;

   --  Control IDs
   ID_Btn_Brief     : constant Ctl.Control_ID := 101;
   ID_Btn_Newspaper : constant Ctl.Control_ID := 102;
   ID_Btn_ExportPDF : constant Ctl.Control_ID := 103;
   ID_Btn_Subscribe : constant Ctl.Control_ID := 104;
   ID_Search_Field  : constant Ctl.Control_ID := 105;
   ID_Btn_Alerts    : constant Ctl.Control_ID := 106;
   ID_Btn_Refresh   : constant Ctl.Control_ID := 107;

   ID_Nav_Base      : constant Ctl.Control_ID := 200; -- 200 .. 206
   ID_Item_Base     : constant Ctl.Control_ID := 300; -- 300 .. 323

   ID_Btn_Interest  : constant Ctl.Control_ID := 401;
   ID_Btn_Less      : constant Ctl.Control_ID := 402;
   ID_Btn_SaveNote  : constant Ctl.Control_ID := 403;
   ID_Btn_CopyURL   : constant Ctl.Control_ID := 404;

   ID_Btn_Pod_Back  : constant Ctl.Control_ID := 501;
   ID_Btn_Pod_Play  : constant Ctl.Control_ID := 502;
   ID_Btn_Pod_Fwd   : constant Ctl.Control_ID := 503;
   ID_Btn_Pod_Speed : constant Ctl.Control_ID := 504;

   ID_Sub_Title     : constant Ctl.Control_ID := 601;
   ID_Sub_URL       : constant Ctl.Control_ID := 602;
   ID_Btn_SubAdd    : constant Ctl.Control_ID := 603;
   ID_Btn_SubCanc   : constant Ctl.Control_ID := 604;
   ID_Sug_Base      : constant Ctl.Control_ID := 620; -- 620 .. 627
   ID_MENU_BASE     : constant Menus.ID_Base  := 700;

   MENU_HEIGHT      : constant Positive := 24;
   CMD_SUB          : constant Natural := 1;
   CMD_EXPORT_PDF   : constant Natural := 2;
   CMD_REFRESH      : constant Natural := 3;
   CMD_CLOSE        : constant Natural := 4;
   CMD_BRIEF        : constant Natural := 10;
   CMD_NEWSPAPER    : constant Natural := 11;
   CMD_ALERTS       : constant Natural := 12;

   M_FEEDS_TXT      : aliased constant String := "Daily Brief";
   M_VIEW_TXT       : aliased constant String := "View";
   MI_SUB_TXT       : aliased constant String := "Subscribe to Feed...";
   MI_PDF_TXT       : aliased constant String := "Export Newspaper PDF";
   MI_REF_TXT       : aliased constant String := "Refresh All";
   MI_CLOSE_TXT     : aliased constant String := "Close";
   MI_BRIEF_TXT     : aliased constant String := "Morning Briefing";
   MI_NEWS_TXT      : aliased constant String := "Newspaper Mode";
   MI_ALT_TXT       : aliased constant String := "VIP Alerts";
   CHORD_CLOSE      : constant CuBit.Keys.Chord := CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_FEEDS_TXT'Access, Mnemonic => 'D');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 7;
      Mdl.Items (1) := (Parent => 1, Caption => MI_SUB_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.N), Mnemonic => 'S', Command => CMD_SUB, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_PDF_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.G), Mnemonic => 'E', Command => CMD_EXPORT_PDF, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_REF_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.F5), Mnemonic => 'R', Command => CMD_REFRESH, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_BRIEF_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.B), Mnemonic => 'B', Command => CMD_BRIEF, Checked => V.Model.Active_Mode = FM.Mode_Stream, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_NEWS_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.P), Mnemonic => 'N', Command => CMD_NEWSPAPER, Checked => V.Model.Active_Mode = FM.Mode_Newspaper, Separator => True, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_ALT_TXT'Access, Mnemonic => 'A', Command => CMD_ALERTS, Checked => V.Model.VIP_Alerts, others => <>);
      return Mdl;
   end Build_Menu_Model;

   --  Alloy semantic palette + warm archival newsprint paper for Newspaper Mode
   Cobalt_Fill   : constant UI.Color := UI.Color (16#FF_2F5EA8#);
   Cobalt_Dark   : constant UI.Color := UI.Color (16#FF_21447B#);
   Paper_White   : constant UI.Color := UI.Color (16#FF_FFFFFF#);
   Newsprint_Bg  : constant UI.Color := UI.Color (16#FF_FAF7EE#);
   Newsprint_Box : constant UI.Color := UI.Color (16#FF_F1ECE0#);
   Newsprint_Ink : constant UI.Color := UI.Color (16#FF_1E222A#);
   Newsprint_Sub : constant UI.Color := UI.Color (16#FF_565C66#);
   Newsprint_Rule : constant UI.Color := UI.Color (16#FF_424852#);
   Header_Tint   : constant UI.Color := UI.Color (16#FF_F4F7FB#);
   Card_Tint     : constant UI.Color := UI.Color (16#FF_EDF2F8#);
   Green_Bg      : constant UI.Color := UI.Color (16#FF_DCF4E4#);
   Green_Text    : constant UI.Color := UI.Color (16#FF_1A6B3A#);
   Green_Dot     : constant UI.Color := UI.Color (16#FF_2E9E56#);
   Amber_Bg      : constant UI.Color := UI.Color (16#FF_FCECD2#);
   Amber_Text    : constant UI.Color := UI.Color (16#FF_96520B#);
   Cyan_Bg       : constant UI.Color := UI.Color (16#FF_D9EEF8#);
   Cyan_Text     : constant UI.Color := UI.Color (16#FF_185F82#);
   Purple_Bg     : constant UI.Color := UI.Color (16#FF_EAE2F8#);
   Purple_Text   : constant UI.Color := UI.Color (16#FF_5A3696#);

   Chord_B  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.B);
   Chord_P  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.P);
   Chord_G  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.G);
   Chord_N  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.N);
   Chord_S  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.S);
   Chord_F5 : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.F5);
   Chord_J  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.J);
   Chord_K  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.K);

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   procedure Draw_Pill
     (C     : UI.Canvas;
      X, Y  : Natural;
      Text  : String;
      Bg    : UI.Color;
      Fg    : UI.Color;
      Edge  : UI.Color;
      Width : out Natural)
   is
      TW     : constant Natural := UI.UI_Text_Width (Text);
      W_Box  : constant Natural := TW + 14;
      H_Box  : constant Natural := 22;
      Text_Y : constant Natural :=
        (if H_Box > UI.UI_Text_Height then Y + (H_Box - UI.UI_Text_Height) / 2 else Y);
   begin
      Width := W_Box;
      UI.Fill_Rect (C, (X, Y, W_Box, H_Box), Bg);
      UI.Stroke_Rect (C, (X, Y, W_Box, H_Box), Edge, Edge);
      UI.Draw_UI_Text_Transparent (C, X + 7, Text_Y, Text, Fg);
   end Draw_Pill;

   procedure Draw_Line_Box
     (C           : UI.Canvas;
      Map         : in out Ctl.Control_Map;
      ID          : Ctl.Control_ID;
      R           : UI.Rect;
      Colors      : UI.Theme;
      Text        : String;
      Placeholder : String;
      Focused     : Boolean)
   is
      Max_W : constant Natural := (if R.w > 16 then R.w - 16 else 40);
      Show  : constant String := (if Text'Length > 0 then Text else Placeholder);
      Col   : constant UI.Color := (if Text'Length > 0 then Colors.text else Colors.muted);
   begin
      UI.Draw_Sunken_Box (C, R, Colors.field, Colors);
      if Focused then
         UI.Stroke_Rect (C, R, Cobalt_Fill, Cobalt_Fill);
      end if;
      Ctl.Add_Surface (Map, ID, R);
      UI.Draw_UI_Text_Transparent (C, R.x + 8, R.y + 6, UI.Fit_UI_Text (Show, Max_W), Col);
   end Draw_Line_Box;

   procedure Draw_Wrapped_Text
     (C      : UI.Canvas;
      Area   : UI.Rect;
      Text   : String;
      Fg     : UI.Color;
      Line_H : Positive := 20;
      Bold   : Boolean := False;
      End_Y  : out Natural)
   is
      Y     : Natural := Area.y;
      Pos   : Natural := Text'First;
      Max_Y : constant Natural := Area.y + Area.h;
   begin
      End_Y := Y;
      while Pos <= Text'Last and then Y + Line_H <= Max_Y loop
         if Text (Pos) = ASCII.LF then
            Y := Y + Line_H / 2 + 4;
            Pos := Pos + 1;
         elsif Text (Pos) = ASCII.CR then
            Pos := Pos + 1;
         else
            declare
               EOL : Natural := Pos;
            begin
               while EOL <= Text'Last and then Text (EOL) not in ASCII.LF | ASCII.CR loop
                  EOL := EOL + 1;
               end loop;
               declare
                  Seg_Start : Natural := Pos;
                  Seg_End   : constant Natural := EOL - 1;
               begin
                  while Seg_Start <= Seg_End and then Y + Line_H <= Max_Y loop
                     declare
                        Best_End : Natural := Seg_Start;
                        Last_Sp  : Natural := 0;
                        K        : Natural := Seg_Start;
                     begin
                        while K <= Seg_End loop
                           declare
                              W_Now : constant Natural :=
                                (if Bold then UI.Emphasis_Text_Width (Text (Seg_Start .. K))
                                 else UI.UI_Text_Width (Text (Seg_Start .. K)));
                           begin
                              exit when W_Now > Area.w and then K > Seg_Start;
                              Best_End := K;
                              if Text (K) = ' ' then Last_Sp := K; end if;
                              K := K + 1;
                           end;
                        end loop;
                        if Best_End < Seg_End and then Last_Sp > Seg_Start then
                           Best_End := Last_Sp - 1;
                        end if;
                        declare
                           Last_Line : constant Boolean := Y + 2 * Line_H > Max_Y;
                           More_Text : constant Boolean := Best_End < Seg_End or else EOL <= Text'Last;
                        begin
                           if Bold then
                              UI.Draw_Emphasis_Text_Transparent (C, Area.x, Y, Text (Seg_Start .. Best_End), Fg);
                           elsif Last_Line and then More_Text then
                              UI.Draw_UI_Text_Transparent
                                (C, Area.x, Y, UI.Fit_UI_Text (Text (Seg_Start .. Seg_End), Area.w), Fg);
                           else
                              UI.Draw_UI_Text_Transparent (C, Area.x, Y, Text (Seg_Start .. Best_End), Fg);
                           end if;
                        end;
                        Y := Y + Line_H;
                        if Best_End < Seg_End and then Last_Sp > Seg_Start then
                           Seg_Start := Last_Sp + 1;
                        else
                           Seg_Start := Best_End + 1;
                        end if;
                        while Seg_Start <= Seg_End and then Text (Seg_Start) = ' ' loop
                           Seg_Start := Seg_Start + 1;
                        end loop;
                     end;
                  end loop;
               end;
               Pos := EOL;
               if Pos <= Text'Last and then Text (Pos) = ASCII.LF then Pos := Pos + 1; end if;
            end;
         end if;
      end loop;
      End_Y := Y;
   end Draw_Wrapped_Text;

   procedure Draw_Podcast_Bar
     (V        : in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      R        : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Action   : in out Host_Action)
   is
      Res : UI.Widget_Result;
   begin
      if V.Model.Podcast_Idx not in 1 .. V.Model.Item_Count then
         return;
      end if;
      declare
         Pod     : CF.Feed_Item renames V.Model.Items (V.Model.Podcast_Idx);
         Dur     : constant Natural := (if Pod.Duration_Secs > 0 then Pod.Duration_Secs else 2895);
         Pos_S   : constant Natural := Natural'Min (V.Model.Podcast_Pos_S, Dur);
         Time_S  : constant String := CF.Format_Duration (Pos_S) & " / " & CF.Format_Duration (Dur);
         Speed_L : constant String := FM.Speed_Label (V.Model.Podcast_Speed);
         Play_L  : constant String := (if V.Model.Podcast_Playing then "Pause" else "Play");
         Spd_W   : constant Natural := W.Button_Width (Speed_L);
         Time_W  : constant Natural := UI.UI_Text_Width (Time_S);
         B_W     : constant Natural := W.Button_Width ("-15s");
         P_W     : constant Natural := W.Button_Width (Play_L);
         F_W     : constant Natural := W.Button_Width ("+30s");
         Title_S : constant String :=
           "Podcast: " & Pod.Source_Name (1 .. Pod.Source_Len) & " — " &
           Pod.Title (1 .. Pod.Title_Len);
         BY      : constant Natural := R.y + 8;
         Spd_X   : constant Natural := R.x + R.w - Spd_W - 10;
         Time_X  : constant Natural := Spd_X - Time_W - 10;
         Bar_W   : constant Natural := 110;
         Bar_X   : constant Natural := (if Time_X > Bar_W + 12 then Time_X - Bar_W - 10 else R.x + 280);
         Fwd_X   : constant Natural := (if Bar_X > F_W + 8 then Bar_X - F_W - 8 else R.x + 200);
         Play_X  : constant Natural := (if Fwd_X > P_W + 6 then Fwd_X - P_W - 6 else R.x + 140);
         Back_X  : constant Natural := (if Play_X > B_W + 6 then Play_X - B_W - 6 else R.x + 90);
         Max_TW  : constant Natural := (if Back_X > R.x + 20 then Back_X - R.x - 20 else 120);
      begin
         UI.Draw_Raised_Box (C, R, Colors);
         UI.Draw_Emphasis_Text_Transparent
           (C, R.x + 10, R.y + 13, UI.Fit_UI_Text (Title_S, Max_TW), Colors.text);

         W.Button (C, UI_St, Controls, ID_Btn_Pod_Back, (Back_X, BY, B_W, 26), Damage, Colors, "-15s", Res);
         if Res.activated then FM.Skip_Podcast (V.Model, -15); Action := Action_State_Changed; end if;

         W.Button (C, UI_St, Controls, ID_Btn_Pod_Play, (Play_X, BY, P_W, 26), Damage, Colors, Play_L, Res);
         if Res.activated then FM.Toggle_Podcast_Play (V.Model); Action := Action_State_Changed; end if;

         W.Button (C, UI_St, Controls, ID_Btn_Pod_Fwd, (Fwd_X, BY, F_W, 26), Damage, Colors, "+30s", Res);
         if Res.activated then FM.Skip_Podcast (V.Model, 30); Action := Action_State_Changed; end if;

         --  Sunken progress bar
         declare
            PR   : constant UI.Rect := (Bar_X, R.y + 17, Bar_W, 8);
            Fill : constant Natural := (if Dur > 0 then (PR.w * Pos_S) / Dur else 0);
         begin
            UI.Draw_Sunken_Box (C, PR, Colors.field, Colors);
            if Fill > 2 then
               UI.Fill_Rect (C, (PR.x + 1, PR.y + 1, Natural'Min (Fill, PR.w - 2), PR.h - 2), Cobalt_Fill);
            end if;
         end;

         UI.Draw_UI_Text_Transparent (C, Time_X, R.y + 13, Time_S, Colors.muted);

         W.Button (C, UI_St, Controls, ID_Btn_Pod_Speed, (Spd_X, BY, Spd_W, 26), Damage, Colors, Speed_L, Res);
         if Res.activated then FM.Cycle_Podcast_Speed (V.Model); Action := Action_State_Changed; end if;
      end;
   end Draw_Podcast_Bar;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False) is
      Acc : Boolean := False;
   begin
      FM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      LE.Initialize (V.Search_Edit, "", Acc);
      LE.Initialize (V.Sub_Title, "", Acc);
      LE.Initialize (V.Sub_URL, "", Acc);
      pragma Unreferenced (Acc);
      V.Focus := Focus_None;
   end Initialize;

   ---------------------------------------------------------------------------
   --  Main Render (3-Pane Stream OR Calm Broadsheet Newspaper Mode)
   ---------------------------------------------------------------------------
   procedure Render
     (V        : in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      Bounds   : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Action   : out Host_Action)
   is
      Menu_Rect : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Toolbar_H : constant Natural := 44;
      Status_H  : constant Natural := 28;
      Body_Y    : constant Natural := Bounds.y + Menu_Rect.h + Toolbar_H;
      Body_H    : constant Natural :=
        (if Bounds.h > Menu_Rect.h + Toolbar_H + Status_H
         then Bounds.h - Menu_Rect.h - Toolbar_H - Status_H else 120);
      Left_W    : constant Natural := 208;
      Mid_W     : constant Natural := 332;
      Res       : UI.Widget_Result;
      Menu_Def  : constant Menus.Model := Build_Menu_Model (V);
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Bounds, Colors.panel);
      if Bounds.w < 240 or else Bounds.h < 180 then
         return;
      end if;

      -----------------------------------------------------------------------
      --  1. Top 3D Beveled Toolbar
      -----------------------------------------------------------------------
      declare
         TB         : constant UI.Rect := (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w, Toolbar_H);
         X          : Natural := Bounds.x + 8;
         Y          : constant Natural := Bounds.y + Menu_Rect.h + 8;
         BH         : constant Natural := 28;
         Right_Edge : constant Natural := Bounds.x + Bounds.w - 8;
         Ref_W      : constant Natural := W.Button_Width ("     Refresh", Chord_F5);
         Alert_L    : constant String := (if V.Model.VIP_Alerts then "Alerts: VIP" else "Alerts: Off");
         Alert_W    : constant Natural := W.Button_Width (Alert_L);
         News_L     : constant String :=
           (if V.Model.Active_Mode = FM.Mode_Newspaper then "Stream View" else "Newspaper");
         BW         : Natural;
      begin
         UI.Draw_Raised_Box (C, TB, Colors);

         BW := W.Button_Width ("Daily Brief", Chord_B);
         W.Button (C, UI_St, Controls, ID_Btn_Brief, (X, Y, BW, BH), Damage, Colors,
                   "Daily Brief", Res, hint => Chord_B);
         if Res.activated then
            V.Model.Active_Mode := FM.Mode_Stream;
            FM.Select_Nav (V.Model, FM.Nav_Briefing);
            Action := Action_State_Changed;
         end if;
         X := X + BW + 6;

         BW := W.Button_Width (News_L, Chord_P);
         W.Button (C, UI_St, Controls, ID_Btn_Newspaper, (X, Y, BW, BH), Damage, Colors,
                   News_L, Res, hint => Chord_P);
         if Res.activated then
            FM.Toggle_Newspaper_Mode (V.Model);
            Action := Action_State_Changed;
         end if;
         X := X + BW + 6;

         BW := W.Button_Width ("Export PDF", Chord_G);
         W.Button (C, UI_St, Controls, ID_Btn_ExportPDF, (X, Y, BW, BH), Damage, Colors,
                   "Export PDF", Res, hint => Chord_G);
         if Res.activated then
            Action := Action_Export_PDF;
         end if;
         X := X + BW + 6;

         BW := W.Button_Width ("+ Subscribe", Chord_N);
         W.Button (C, UI_St, Controls, ID_Btn_Subscribe, (X, Y, BW, BH), Damage, Colors,
                   "+ Subscribe", Res, hint => Chord_N);
         if Res.activated then
            V.Model.Active_Mode :=
              (if V.Model.Active_Mode = FM.Mode_Subscribe then FM.Mode_Stream else FM.Mode_Subscribe);
            if V.Model.Active_Mode = FM.Mode_Subscribe then V.Focus := Focus_Sub_Title; end if;
            Action := Action_State_Changed;
         end if;
         X := X + BW + 10;

         declare
            Ref_X    : constant Natural := Right_Edge - Ref_W;
            Alert_X  : constant Natural := Ref_X - Alert_W - 6;
            Search_W : constant Natural := (if Alert_X > X + 12 then Alert_X - X - 10 else 120);
         begin
            Draw_Line_Box
              (C, Controls, ID_Search_Field, (X, Y, Search_W, BH), Colors,
               LE.Content (V.Search_Edit), "Filter feeds, mail, signal, podcasts...",
               Focused => (V.Focus = Focus_Search));

            W.Button (C, UI_St, Controls, ID_Btn_Alerts, (Alert_X, Y, Alert_W, BH), Damage, Colors,
                      Alert_L, Res);
            if Res.activated then
               FM.Toggle_VIP_Alerts (V.Model);
               Action := Action_State_Changed;
            end if;

            W.Button (C, UI_St, Controls, ID_Btn_Refresh, (Ref_X, Y, Ref_W, BH), Damage, Colors,
                      "     Refresh", Res, hint => Chord_F5);
            CuBit.UI.Icons.Draw (C, Ref_X + 6, Y + 6, CuBit.UI.Icons.Refresh);
            if Res.activated then
               FM.Recompute_Scores_And_Sort (V.Model);
               FM.Rebuild_Visible (V.Model);
               Action := Action_State_Changed;
            end if;
         end;
      end;

      -----------------------------------------------------------------------
      --  2. Left Sidebar: Views, Live OS Outlets, RSS & Podcasts
      -----------------------------------------------------------------------
      declare
         Rail  : constant UI.Rect := (Bounds.x + 6, Body_Y + 6, UI.Sub_Clamp (Left_W, 6), UI.Sub_Clamp (Body_H, 12));
         RY    : Natural := Rail.y + 6;
         Row_H : constant Natural := 30;

         procedure Draw_Nav_Row (Nav : FM.Nav_Filter; Dot : Boolean := False) is
            R      : constant UI.Rect := (Rail.x + 4, RY, UI.Sub_Clamp (Rail.w, 8), Row_H);
            Is_Sel : constant Boolean := V.Model.Active_Nav = Nav;
            Cnt    : constant Natural := FM.Nav_Count (V.Model, Nav);
            CID    : constant Ctl.Control_ID := ID_Nav_Base + Ctl.Control_ID (FM.Nav_Filter'Pos (Nav));
            TX     : constant Natural := (if Dot then R.x + 22 else R.x + 10);
         begin
            Ctl.Add_Surface (Controls, CID, R);
            if Is_Sel then
               UI.Fill_Rect (C, R, Cobalt_Fill);
               UI.Stroke_Rect (C, R, Cobalt_Dark, Cobalt_Dark);
            end if;
            if Dot then
               UI.Fill_Rect (C, (R.x + 9, R.y + 11, 7, 7), (if Is_Sel then Paper_White else Green_Dot));
            end if;
            declare
               Max_W : constant Natural := (if R.w > 54 then R.w - 54 else 90);
            begin
               if Is_Sel then
                  UI.Draw_Emphasis_Text_Transparent
                    (C, TX, R.y + 7, UI.Fit_UI_Text (FM.Nav_Label (Nav), Max_W), Paper_White);
               else
                  UI.Draw_UI_Text_Transparent
                    (C, TX, R.y + 7, UI.Fit_UI_Text (FM.Nav_Label (Nav), Max_W), Colors.text);
               end if;
            end;
            if Cnt > 0 then
               declare
                  Img    : constant String := Trim_Img (Cnt);
                  BW     : constant Natural := UI.UI_Text_Width (Img) + 12;
                  BX     : constant Natural := R.x + R.w - BW - 6;
                  BH     : constant Natural := 20;
                  BY     : constant Natural := R.y + 5;
                  Text_Y : constant Natural :=
                    (if BH > UI.UI_Text_Height then BY + (BH - UI.UI_Text_Height) / 2 else BY);
               begin
                  UI.Fill_Rect (C, (BX, BY, BW, BH), (if Is_Sel then Paper_White else Colors.field));
                  UI.Stroke_Rect (C, (BX, BY, BW, BH), Colors.edge, Colors.edge);
                  UI.Draw_UI_Text_Transparent
                    (C, BX + 6, Text_Y, Img, (if Is_Sel then Cobalt_Fill else Colors.text));
               end;
            end if;
            RY := RY + Row_H + 2;
         end Draw_Nav_Row;
      begin
         UI.Draw_Sunken_Box (C, Rail, Colors.panel, Colors);

         Draw_Nav_Row (FM.Nav_Briefing);
         Draw_Nav_Row (FM.Nav_All_Unread);
         Draw_Nav_Row (FM.Nav_Podcasts);
         Draw_Nav_Row (FM.Nav_Saved);

         RY := RY + 8;
         UI.Fill_Rect (C, (Rail.x + 10, RY, UI.Sub_Clamp (Rail.w, 20), 1), Colors.edge);
         RY := RY + 10;
         UI.Draw_Emphasis_Text_Transparent (C, Rail.x + 10, RY, "FROM YOUR APPS", Colors.muted);
         RY := RY + 22;

         Draw_Nav_Row (FM.Nav_Mail,   Dot => True);
         Draw_Nav_Row (FM.Nav_Signal, Dot => True);
         Draw_Nav_Row (FM.Nav_Notes,  Dot => True);

         RY := RY + 8;
         UI.Fill_Rect (C, (Rail.x + 10, RY, UI.Sub_Clamp (Rail.w, 20), 1), Colors.edge);
         RY := RY + 10;
         UI.Draw_Emphasis_Text_Transparent (C, Rail.x + 10, RY, "RSS & PODCASTS", Colors.muted);
         RY := RY + 22;

         for I in 1 .. V.Model.Sub_Count loop
            exit when RY + 24 > Rail.y + UI.Sub_Clamp (Rail.h, 60);
            declare
               S : CF.Subscription renames V.Model.Subscriptions (I);
            begin
               UI.Draw_UI_Text_Transparent
                 (C, Rail.x + 10, RY, UI.Fit_UI_Text (S.Title (1 .. S.Title_Len), UI.Sub_Clamp (Rail.w, 20)), Colors.text);
               RY := RY + 23;
            end;
         end loop;

         --  Bottom Reader Shield card
         if RY + 54 < Rail.y + Rail.h and then Rail.h >= 60 then
            declare
               Card : constant UI.Rect := (Rail.x + 8, Rail.y + UI.Sub_Clamp (Rail.h, 54), UI.Sub_Clamp (Rail.w, 16), 46);
            begin
               UI.Fill_Rect (C, Card, Header_Tint);
               UI.Stroke_Rect (C, Card, Colors.edge, Colors.edge);
               UI.Draw_Emphasis_Text_Transparent (C, Card.x + 8, Card.y + 6, "Reader Shield", Cobalt_Fill);
               UI.Draw_UI_Text_Transparent (C, Card.x + 8, Card.y + 24, "Links & scripts blocked", Colors.muted);
            end;
         end if;
      end;

      -----------------------------------------------------------------------
      --  3A. CALM NEWSPAPER READER MODE ("THE CUBIT DAILY BRIEF" Broadsheet)
      -----------------------------------------------------------------------
      if V.Model.Active_Mode = FM.Mode_Newspaper then
         declare
            Stage : constant UI.Rect :=
              (Bounds.x + Left_W + 8, Body_Y + 6,
               (if Bounds.w > Left_W + 14 then Bounds.w - Left_W - 14 else 400),
               UI.Sub_Clamp (Body_H, 12));
            Pod_H : constant Natural := 42;
            Paper : constant UI.Rect := (Stage.x, Stage.y, Stage.w, UI.Sub_Clamp (Stage.h, Pod_H + 6));
            Mast   : constant String := "THE CUBIT DAILY BRIEF";
            Mast_W : constant Natural := UI.Styled_Text_Width (Mast, UI.Emphasis_Face, UI.Heading_Size);
            CY    : Natural := Paper.y + 14;
            End_Y : Natural := CY;
            Col_Gap : constant Natural := 24;
            Col_W : constant Natural := UI.Sub_Clamp (Paper.w, 48 + Col_Gap) / 2;
            Left_X : constant Natural := Paper.x + 24;
            Mid_Rule_X : constant Natural := Left_X + Col_W + Col_Gap / 2;
            Right_Col_X : constant Natural := Mid_Rule_X + Col_Gap / 2;
         begin
            UI.Draw_Sunken_Box (C, Paper, Newsprint_Bg, Colors);

            --  Double horizontal editorial rules + Classic Broadsheet Masthead
            UI.Fill_Rect (C, (Paper.x + 20, CY, UI.Sub_Clamp (Paper.w, 40), 2), Newsprint_Rule);
            UI.Fill_Rect (C, (Paper.x + 20, CY + 4, UI.Sub_Clamp (Paper.w, 40), 1), Newsprint_Rule);
            CY := CY + 12;

            UI.Draw_Styled_Text_Transparent
              (C, Paper.x + (if Paper.w > Mast_W then (Paper.w - Mast_W) / 2 else 24),
               CY, Mast, Newsprint_Ink, UI.Emphasis_Face, UI.Heading_Size);
            CY := CY + 40;

            --  Dateline + Weather + Print/PDF callout
            declare
               DL : constant String :=
                 "Vol. I  |  " & V.Model.Dateline (1 .. V.Model.Dateline_Len) &
                 "  |  " & V.Model.Weather_Text (1 .. V.Model.Weather_Len) &
                 "  |  Zero Trackers · Private Local Ranking";
            begin
               UI.Draw_UI_Text_Transparent
                 (C, Paper.x + 24, CY, UI.Fit_UI_Text (DL, UI.Sub_Clamp (Paper.w, 48)), Newsprint_Sub);
            end;
            CY := CY + 24;
            UI.Fill_Rect (C, (Paper.x + 20, CY, UI.Sub_Clamp (Paper.w, 40), 2), Newsprint_Rule);
            CY := CY + 14;

            --  Shaded "AT A GLANCE" Executive Digest box (airy vertical rhythm)
            declare
               Glance : constant UI.Rect := (Paper.x + 24, CY, Paper.w - 48, 102);
            begin
               UI.Fill_Rect (C, Glance, Newsprint_Box);
               UI.Stroke_Rect (C, Glance, Newsprint_Rule, Newsprint_Rule);
               UI.Draw_Emphasis_Text_Transparent
                 (C, Glance.x + 14, Glance.y + 10,
                  (if V.Model.LLM_Brief_Used then "AT A GLANCE — LOCAL LLM MORNING BRIEFING"
                   else "AT A GLANCE — MORNING EXECUTIVE BRIEFING"),
                  Cobalt_Dark);
               UI.Draw_UI_Text_Transparent
                 (C, Glance.x + 14, Glance.y + 34,
                  UI.Fit_UI_Text ("• " & V.Model.Bullet_1 (1 .. V.Model.Bullet_1_Len), Glance.w - 28),
                  Newsprint_Ink);
               UI.Draw_UI_Text_Transparent
                 (C, Glance.x + 14, Glance.y + 56,
                  UI.Fit_UI_Text ("• " & V.Model.Bullet_2 (1 .. V.Model.Bullet_2_Len), Glance.w - 28),
                  Newsprint_Ink);
               UI.Draw_UI_Text_Transparent
                 (C, Glance.x + 14, Glance.y + 78,
                  UI.Fit_UI_Text ("• " & V.Model.Bullet_3 (1 .. V.Model.Bullet_3_Len), Glance.w - 28),
                  Newsprint_Ink);
               CY := CY + 116;
            end;

            --  Lead Story Hero Block (Item 1)
            if V.Model.Item_Count >= 1 then
               declare
                  Lead : CF.Feed_Item renames V.Model.Items (1);
               begin
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Left_X, CY,
                     "LEAD STORY  —  " & Lead.Source_Name (1 .. Lead.Source_Len) &
                     " (" & Trim_Img (Lead.Score_Pct) & "% match)",
                     Cobalt_Fill);
                  CY := CY + 24;
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Left_X, CY,
                     UI.Fit_UI_Text (Lead.Title (1 .. Lead.Title_Len), Paper.w - 48),
                     Newsprint_Ink);
                  CY := CY + 26;
                  Draw_Wrapped_Text
                    (C, (Left_X, CY, Paper.w - 48, 50),
                     Lead.Body_Text (1 .. Lead.Body_Len), Newsprint_Sub,
                     Line_H => 23, End_Y => End_Y);
                  CY := End_Y + 12;
                  UI.Fill_Rect (C, (Paper.x + 20, CY, Paper.w - 40, 1), Newsprint_Rule);
                  CY := CY + 14;
               end;
            end if;

            --  2-Column Broadsheet Grid (RSS/Advisories Left | Comms/Podcasts/Notes Right)
            declare
               Col_Bottom : constant Natural := Paper.y + Paper.h - 14;
               LY : Natural := CY;
               RY : Natural := CY;
            begin
               if Col_Bottom > CY + 30 then
                  UI.Fill_Rect (C, (Mid_Rule_X, CY, 1, Col_Bottom - CY), Colors.edge);
                  UI.Draw_Emphasis_Text_Transparent (C, Left_X, LY, "TOP STORIES & ADVISORIES", Cobalt_Dark);
                  LY := LY + 28;
                  UI.Draw_Emphasis_Text_Transparent (C, Right_Col_X, RY, "COMMS, PODCASTS & ACTION", Cobalt_Dark);
                  RY := RY + 28;

                  for I in 2 .. Natural'Min (V.Model.Item_Count, 7) loop
                     declare
                        It : CF.Feed_Item renames V.Model.Items (I);
                        In_Right : constant Boolean :=
                          It.Kind in CF.Src_Mail | CF.Src_Signal | CF.Src_Notes | CF.Src_Podcast;
                        CX : constant Natural := (if In_Right then Right_Col_X else Left_X);
                        Y0 : Natural := (if In_Right then RY else LY);
                     begin
                        if Y0 + 82 <= Col_Bottom then
                           UI.Draw_UI_Text_Transparent
                             (C, CX, Y0,
                              CF.Source_Badge_Label (It.Kind) & " · " &
                              It.Source_Name (1 .. It.Source_Len) & " (" &
                              Trim_Img (It.Score_Pct) & "%)",
                              Newsprint_Sub);
                           Y0 := Y0 + 21;
                           UI.Draw_Emphasis_Text_Transparent
                             (C, CX, Y0, UI.Fit_UI_Text (It.Title (1 .. It.Title_Len), Col_W), Newsprint_Ink);
                           Y0 := Y0 + 23;
                           Draw_Wrapped_Text
                             (C, (CX, Y0, Col_W, Natural'Min (44, Col_Bottom - Y0)),
                              It.Body_Text (1 .. It.Body_Len), Newsprint_Sub,
                              Line_H => 22, End_Y => End_Y);
                           Y0 := End_Y + 18;
                           if In_Right then RY := Y0; else LY := Y0; end if;
                        end if;
                     end;
                  end loop;
               end if;
            end;

            --  Slim Podcast Bar underneath broadsheet
            Draw_Podcast_Bar
              (V, C, UI_St, Controls,
               (Stage.x, Paper.y + Paper.h + 6, Stage.w, Pod_H), Damage, Colors, Action);
         end;

      -----------------------------------------------------------------------
      --  3B. STANDARD 3-PANE DAILY BRIEF & FEEDS STREAM (Matches Mockup)
      -----------------------------------------------------------------------
      else
         declare
            Mid     : constant UI.Rect := (Bounds.x + Left_W + 6, Body_Y + 6, Mid_W, Body_H - 12);
            Right_X : constant Natural := Bounds.x + Left_W + Mid_W + 12;
            Right_W : constant Natural :=
              (if Bounds.w > Left_W + Mid_W + 18 then Bounds.w - Left_W - Mid_W - 18 else 320);
            Pane    : constant UI.Rect := (Right_X, Body_Y + 6, Right_W, Body_H - 12);
            MY      : Natural := Mid.y + 8;
         begin
            --  Middle ranked stream list
            UI.Draw_Sunken_Box (C, Mid, Paper_White, Colors);
            declare
               Head_Base : constant String :=
                 (if V.Model.Dateline_Len > 0
                  then V.Model.Dateline (1 .. V.Model.Dateline_Len)
                  else "Daily Brief");
               Edition : constant String :=
                 UI.Fit_UI_Text
                   ((if V.Model.Weather_Len > 0
                     then Head_Base & "  ·  " & V.Model.Weather_Text (1 .. V.Model.Weather_Len)
                     else Head_Base),
                    (if Mid.w > 36 then Mid.w - 36 else 180));
               Dummy_W : Natural := 0;
            begin
               Draw_Pill (C, Mid.x + 10, MY, Edition, Header_Tint, Colors.text, Colors.edge, Dummy_W);
               pragma Unreferenced (Dummy_W);
               MY := MY + 30;
               UI.Fill_Rect (C, (Mid.x + 4, MY, Mid.w - 8, 1), Colors.edge);
               MY := MY + 6;
            end;

            if V.Model.Visible_Count = 0 then
               UI.Draw_Emphasis_Text_Transparent
                 (C, Mid.x + 14, MY + 14, "No stories yet", Colors.text);
               declare
                  End_Y : Natural := MY + 36;
               begin
                  Draw_Wrapped_Text
                    (C, (Mid.x + 14, MY + 38, Mid.w - 28, 120),
                     (if V.Model.Sub_Count = 0
                      then "Subscribe to one of the real RSS, Atom, or Podcast feeds on the right, or click + Subscribe to enter any feed URL."
                      else "Subscribed to " & Trim_Img (V.Model.Sub_Count) &
                           " feed(s). Click Refresh [F5] to fetch the latest stories."),
                     Colors.muted, Line_H => 20, End_Y => End_Y);
                  pragma Unreferenced (End_Y);
               end;
            end if;

            for Pos in 1 .. V.Model.Visible_Count loop
               exit when MY + 82 > Mid.y + Mid.h - 4;
               declare
                  Idx : constant Positive := V.Model.Visible_IDs (Pos);
                  It  : CF.Feed_Item renames V.Model.Items (Idx);
                  R   : constant UI.Rect := (Mid.x + 4, MY, Mid.w - 8, 78);
                  Sel : constant Boolean := V.Model.Selected_Item = Idx;
                  Fg_Main : constant UI.Color := (if Sel then Paper_White else Colors.text);
                  Fg_Sub  : constant UI.Color := (if Sel then Header_Tint else Colors.muted);
                  PX  : Natural := R.x + 10;
                  W1, W2 : Natural := 0;
               begin
                  Ctl.Add_Surface (Controls, ID_Item_Base + Ctl.Control_ID (Pos - 1), R);
                  if Sel then
                     UI.Fill_Rect (C, R, Cobalt_Fill);
                     UI.Stroke_Rect (C, R, Cobalt_Dark, Cobalt_Dark);
                  end if;

                  --  Row 1: Source badge + Match/Duration/VIP pill
                  Draw_Pill (C, PX, R.y + 6, CF.Source_Badge_Label (It.Kind),
                             (if Sel then Paper_White else Card_Tint),
                             (if Sel then Cobalt_Fill else Colors.text),
                             Colors.edge, W1);
                  PX := PX + W1 + 6;

                  if It.Kind = CF.Src_Podcast and then It.Duration_Secs > 0 then
                     Draw_Pill (C, PX, R.y + 6, Trim_Img (It.Duration_Secs / 60) & " min",
                                Purple_Bg, Purple_Text, Purple_Text, W2);
                  elsif It.Is_VIP and then It.Kind = CF.Src_Signal then
                     Draw_Pill (C, PX, R.y + 6, "VIP", Cyan_Bg, Cyan_Text, Cyan_Text, W2);
                  elsif It.Score_Pct >= 90 then
                     Draw_Pill (C, PX, R.y + 6, Trim_Img (It.Score_Pct) & "% match",
                                Green_Bg, Green_Text, Green_Text, W2);
                  else
                     Draw_Pill (C, PX, R.y + 6, Trim_Img (It.Score_Pct) & "%",
                                Amber_Bg, Amber_Text, Amber_Text, W2);
                  end if;
                  pragma Unreferenced (W2);

                  --  Row 2: Bold headline
                  UI.Draw_Emphasis_Text_Transparent
                    (C, R.x + 10, R.y + 32, UI.Fit_UI_Text (It.Title (1 .. It.Title_Len), R.w - 20), Fg_Main);

                  --  Row 3: Date + Source subline
                  declare
                     Sub : constant String :=
                       It.Date_Text (1 .. It.Date_Len) & " · " & It.Source_Name (1 .. It.Source_Len);
                  begin
                     UI.Draw_UI_Text_Transparent
                       (C, R.x + 10, R.y + 54, UI.Fit_UI_Text (Sub, R.w - 20), Fg_Sub);
                  end;

                  UI.Fill_Rect (C, (Mid.x + 8, R.y + R.h + 1, Mid.w - 16, 1), Colors.edge);
                  MY := MY + 80;
               end;
            end loop;

            --  Right pane: Subscribe Form OR Morning Briefing + Clean Reader + Podcast Bar
            if V.Model.Active_Mode = FM.Mode_Subscribe then
               UI.Draw_Sunken_Box (C, Pane, Header_Tint, Colors);
               declare
                  Y  : Natural := Pane.y + 18;
                  FW : constant Natural := Pane.w - 120;
               begin
                  UI.Draw_Emphasis_Text_Transparent (C, Pane.x + 16, Y, "Subscribe to RSS 2.0 / Atom / Podcast Feed", Colors.text);
                  Y := Y + 36;
                  UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "Feed Name:", Colors.muted);
                  Draw_Line_Box (C, Controls, ID_Sub_Title, (Pane.x + 104, Y, FW, 28), Colors,
                                 LE.Content (V.Sub_Title), "e.g. Lobsters / Rust Blog",
                                 Focused => (V.Focus = Focus_Sub_Title));
                  Y := Y + 40;
                  UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "Feed URL:", Colors.muted);
                  Draw_Line_Box (C, Controls, ID_Sub_URL, (Pane.x + 104, Y, FW, 28), Colors,
                                 LE.Content (V.Sub_URL), "https://example.org/feed.xml",
                                 Focused => (V.Focus = Focus_Sub_URL));
                  Y := Y + 46;
                  W.Button (C, UI_St, Controls, ID_Btn_SubAdd, (Pane.x + 104, Y, 128, 28), Damage, Colors,
                            "Add Feed", Res);
                  if Res.activated then
                     declare
                        Added, Acc : Boolean := False;
                     begin
                        FM.Subscribe (V.Model, LE.Content (V.Sub_Title), LE.Content (V.Sub_URL), False, Added);
                        if Added then
                           LE.Initialize (V.Sub_Title, "", Acc);
                           LE.Initialize (V.Sub_URL, "", Acc);
                           if Acc then V.Model.Active_Mode := FM.Mode_Stream; end if;
                           Action := Action_State_Changed;
                        end if;
                     end;
                  end if;
                  W.Button (C, UI_St, Controls, ID_Btn_SubCanc, (Pane.x + 240, Y, 90, 28), Damage, Colors,
                            "Cancel", Res);
                  if Res.activated then V.Model.Active_Mode := FM.Mode_Stream; end if;
               end;
            else
               declare
                  Has_Pod  : constant Boolean := V.Model.Podcast_Idx in 1 .. V.Model.Item_Count;
                  Pod_H    : constant Natural := (if Has_Pod then 42 else 0);
                  Brief_H  : constant Natural := 152;
                  Brief_R  : constant UI.Rect := (Pane.x, Pane.y, Pane.w, Brief_H);
                  Art_Y    : constant Natural := Pane.y + Brief_H + 8;
                  Art_H    : constant Natural :=
                    (if Pane.h > Brief_H + Pod_H + (if Has_Pod then 22 else 8)
                     then Pane.h - Brief_H - Pod_H - (if Has_Pod then 14 else 8)
                     else 160);
                  Art_R    : constant UI.Rect := (Pane.x, Art_Y, Pane.w, Art_H);
                  W_P1, W_P2 : Natural := 0;
                  PX_R     : Natural := Brief_R.x + Brief_R.w - 12;
               begin
                  --  Top Morning Briefing Masthead + At a Glance card
                  UI.Draw_Raised_Box (C, Brief_R, Colors);
                  UI.Fill_Rect (C, (Brief_R.x + 2, Brief_R.y + 2, Brief_R.w - 4, Brief_R.h - 4), Header_Tint);

                  UI.Draw_Emphasis_Text_Transparent
                    (C, Brief_R.x + 14, Brief_R.y + 12,
                     (if V.Model.Dateline_Len > 0
                      then V.Model.Dateline (1 .. V.Model.Dateline_Len)
                      else "Daily Brief"),
                     Colors.text);

                  declare
                     Engine_L : constant String :=
                       (if V.Model.LLM_Brief_Used then "Local LLM Briefing (Private)"
                        else "Private Ranking");
                     W_Text : constant String := V.Model.Weather_Text (1 .. V.Model.Weather_Len);
                  begin
                     PX_R := PX_R - (UI.UI_Text_Width (Engine_L) + 14);
                     Draw_Pill (C, PX_R, Brief_R.y + 8, Engine_L, Card_Tint, Colors.muted, Colors.edge, W_P1);
                     if W_Text'Length > 0 then
                        PX_R := PX_R - (UI.UI_Text_Width (W_Text) + 20);
                        Draw_Pill (C, PX_R, Brief_R.y + 8, W_Text, Cyan_Bg, Cyan_Text, Cyan_Text, W_P2);
                     end if;
                  end;
                  pragma Unreferenced (W_P1, W_P2);

                  declare
                     Glance : constant UI.Rect :=
                       (Brief_R.x + 12, Brief_R.y + 38, Brief_R.w - 24, 102);
                  begin
                     UI.Draw_Sunken_Box (C, Glance, Card_Tint, Colors);
                     UI.Draw_Emphasis_Text_Transparent (C, Glance.x + 12, Glance.y + 9, "At a Glance", Colors.text);
                     UI.Draw_UI_Text_Transparent
                       (C, Glance.x + 12, Glance.y + 32,
                        UI.Fit_UI_Text ("• " & V.Model.Bullet_1 (1 .. V.Model.Bullet_1_Len), Glance.w - 24),
                        Colors.text);
                     UI.Draw_UI_Text_Transparent
                       (C, Glance.x + 12, Glance.y + 54,
                        UI.Fit_UI_Text ("• " & V.Model.Bullet_2 (1 .. V.Model.Bullet_2_Len), Glance.w - 24),
                        Colors.text);
                     UI.Draw_UI_Text_Transparent
                       (C, Glance.x + 12, Glance.y + 76,
                        UI.Fit_UI_Text ("• " & V.Model.Bullet_3 (1 .. V.Model.Bullet_3_Len), Glance.w - 24),
                        Colors.text);
                  end;

                  --  Ad-free Article Reader + Interest Training Controls
                  UI.Draw_Sunken_Box (C, Art_R, Paper_White, Colors);
                  if V.Model.Selected_Item in 1 .. V.Model.Item_Count then
                     declare
                        It : CF.Feed_Item renames V.Model.Items (V.Model.Selected_Item);
                        AY : Natural := Art_R.y + 14;
                        BX : Natural := Art_R.x + 14;
                        BW : Natural;
                        End_Y : Natural := AY;
                        Sub : constant String :=
                          It.Source_Name (1 .. It.Source_Len) & " · " &
                          It.Date_Text (1 .. It.Date_Len) & " · " &
                          Trim_Img (It.Score_Pct) & "% match · " &
                          (if It.Blocked_Trackers > 0
                           then Trim_Img (It.Blocked_Trackers) & " tracker blocked"
                           else "Zero trackers");
                     begin
                        UI.Draw_Emphasis_Text_Transparent
                          (C, Art_R.x + 14, AY, UI.Fit_UI_Text (It.Title (1 .. It.Title_Len), Art_R.w - 28), Colors.text);
                        AY := AY + 22;
                        UI.Draw_UI_Text_Transparent
                          (C, Art_R.x + 14, AY, UI.Fit_UI_Text (Sub, Art_R.w - 28), Colors.muted);
                        AY := AY + 26;

                        --  Interest training + Notes + Copy URL strip
                        declare
                           Int_L : constant String :=
                             (if It.Vote = CF.Vote_Interesting then "More *" else "More");
                           Less_L : constant String :=
                             (if It.Vote = CF.Vote_Less then "Less *" else "Less");
                           Save_L : constant String :=
                             (if It.Saved then "Saved" else "Save");
                        begin
                           BW := W.Button_Width (Int_L);
                           W.Button (C, UI_St, Controls, ID_Btn_Interest, (BX, AY, BW, 26), Damage, Colors, Int_L, Res);
                           if Res.activated then FM.Vote_Selected (V.Model, CF.Vote_Interesting); Action := Action_State_Changed; end if;
                           BX := BX + BW + 6;

                           BW := W.Button_Width (Less_L);
                           W.Button (C, UI_St, Controls, ID_Btn_Less, (BX, AY, BW, 26), Damage, Colors, Less_L, Res);
                           if Res.activated then FM.Vote_Selected (V.Model, CF.Vote_Less); Action := Action_State_Changed; end if;
                           BX := BX + BW + 6;

                           BW := W.Button_Width (Save_L, Chord_S);
                           W.Button (C, UI_St, Controls, ID_Btn_SaveNote, (BX, AY, BW, 26), Damage, Colors,
                                     Save_L, Res, hint => Chord_S);
                           if Res.activated then FM.Save_Selected_To_Notes (V.Model); Action := Action_State_Changed; end if;
                           BX := BX + BW + 6;

                           if It.Link_Len > 0 then
                              BW := W.Button_Width ("Copy URL");
                              if BX + BW <= Art_R.x + Art_R.w - 8 then
                                 W.Button (C, UI_St, Controls, ID_Btn_CopyURL, (BX, AY, BW, 26), Damage, Colors, "Copy URL", Res);
                                 if Res.activated then FM.Copy_Selected_URL (V.Model); Action := Action_State_Changed; end if;
                              end if;
                           end if;
                        end;

                        AY := AY + 42;
                        Draw_Wrapped_Text
                          (C, (Art_R.x + 14, AY, Art_R.w - 28,
                               (if Art_R.y + Art_R.h > AY + 48 then Art_R.y + Art_R.h - AY - 48 else 60)),
                           It.Body_Text (1 .. It.Body_Len), Colors.text, Line_H => 24, End_Y => End_Y);
                        pragma Unreferenced (End_Y);

                        --  Learned Affinities footer inside article reader
                        declare
                           Aff_R : constant UI.Rect :=
                             (Art_R.x + 12, Art_R.y + Art_R.h - 34, Art_R.w - 24, 24);
                           Aff_S : constant String :=
                             "Learned affinities: " & CF.Format_Top_Affinities (V.Model.Profile);
                        begin
                           UI.Fill_Rect (C, Aff_R, Header_Tint);
                           UI.Stroke_Rect (C, Aff_R, Colors.edge, Colors.edge);
                           UI.Draw_UI_Text_Transparent
                             (C, Aff_R.x + 10, Aff_R.y + 4, UI.Fit_UI_Text (Aff_S, Aff_R.w - 20), Colors.muted);
                        end;
                     end;
                  else
                     --  Starter Suggested Real Feeds Catalog (compact rows so all 8 fit at 640px)
                     declare
                        SY   : Natural := Art_R.y + 10;
                        RowH : constant Natural := 36;
                        BtnW : constant Natural := W.Button_Width ("+ Subscribe");
                     begin
                        UI.Draw_Emphasis_Text_Transparent
                          (C, Art_R.x + 14, SY, "Suggested Feeds — Choose What to Follow", Colors.text);
                        SY := SY + 20;
                        UI.Draw_UI_Text_Transparent
                          (C, Art_R.x + 14, SY,
                           UI.Fit_UI_Text
                             ("Click + Subscribe on any feed below, or use + Subscribe above for a custom URL.",
                              Art_R.w - 28),
                           Colors.muted);
                        SY := SY + 22;
                        UI.Fill_Rect (C, (Art_R.x + 12, SY, Art_R.w - 24, 1), Colors.edge);
                        SY := SY + 6;

                        for S_Idx in FM.Suggested_Feed_Index loop
                           exit when SY + RowH > Art_R.y + Art_R.h - 4;
                           declare
                              Title_S : constant String := FM.Suggested_Title (S_Idx);
                              URL_S   : constant String := FM.Suggested_URL (S_Idx);
                              Cat_S   : constant String := FM.Suggested_Category (S_Idx);
                              Subbed  : constant Boolean := FM.Is_Subscribed_URL (V.Model, URL_S);
                              Cat_W   : Natural := 0;
                              Title_W : constant Natural := UI.UI_Text_Width (Title_S);
                              Btn_X   : constant Natural :=
                                (if Art_R.w > BtnW + 24 then Art_R.x + Art_R.w - BtnW - 14 else Art_R.x + 260);
                              Text_W  : constant Natural :=
                                (if Btn_X > Art_R.x + 26 then Btn_X - Art_R.x - 24 else 140);
                              Added   : Boolean := False;
                           begin
                              UI.Draw_Emphasis_Text_Transparent
                                (C, Art_R.x + 14, SY + 2, UI.Fit_UI_Text (Title_S, Text_W), Colors.text);
                              if Title_W + 100 < Text_W then
                                 Draw_Pill
                                   (C, Art_R.x + 22 + Title_W, SY + 1, Cat_S,
                                    (if FM.Suggested_Is_Podcast (S_Idx) then Purple_Bg else Header_Tint),
                                    (if FM.Suggested_Is_Podcast (S_Idx) then Purple_Text else Colors.muted),
                                    Colors.edge, Cat_W);
                              end if;
                              pragma Unreferenced (Cat_W);
                              UI.Draw_UI_Text_Transparent
                                (C, Art_R.x + 14, SY + 18, UI.Fit_UI_Text (URL_S, Text_W), Colors.muted);

                              if Subbed then
                                 declare
                                    SW : Natural := 0;
                                 begin
                                    Draw_Pill (C, Btn_X + 10, SY + 6, "Subscribed", Green_Bg, Green_Text, Green_Text, SW);
                                    pragma Unreferenced (SW);
                                 end;
                              else
                                 W.Button
                                   (C, UI_St, Controls,
                                    ID_Sug_Base + Ctl.Control_ID (FM.Suggested_Feed_Index'Pos (S_Idx) - 1),
                                    (Btn_X, SY + 4, BtnW, 26), Damage, Colors, "+ Subscribe", Res);
                                 if Res.activated then
                                    FM.Subscribe_Suggested (V.Model, S_Idx, Added);
                                    if Added then
                                       Action := Action_State_Changed;
                                    end if;
                                 end if;
                              end if;

                              UI.Fill_Rect (C, (Art_R.x + 14, SY + RowH - 2, Art_R.w - 28, 1), Colors.edge);
                              SY := SY + RowH;
                           end;
                        end loop;
                     end;
                  end if;

                  --  Slim Podcast Transport Bar (only when an episode is available)
                  if Has_Pod then
                     Draw_Podcast_Bar
                       (V, C, UI_St, Controls,
                        (Pane.x, Art_R.y + Art_R.h + 6, Pane.w, Pod_H), Damage, Colors, Action);
                  end if;
               end;
            end if;
         end;
      end if;

      -----------------------------------------------------------------------
      --  4. Bottom Alloy Status Line
      -----------------------------------------------------------------------
      declare
         SR   : constant UI.Rect := (Bounds.x, Bounds.y + Bounds.h - Status_H, Bounds.w, Status_H);
         Line : SL.Line;
         Right_S : constant String :=
           "OPML ready | " & Trim_Img (FM.Total_Unread (V.Model)) & " unread";
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_J, "next");
         SL.Add_Hint (Line, Chord_K, "prev");
         SL.Add_Hint (Line, Chord_P, "newspaper");
         SL.Add_Hint (Line, Chord_G, "pdf");
         SL.Draw (C, SR, Colors, V.Model.Status_Note (1 .. V.Model.Status_Len), Line, Right_S);
      end;

      Menus.Draw
        (C, Controls, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));
   end Render;

   ---------------------------------------------------------------------------
   --  Keyboard & Pointer Handling
   ---------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Key     : CuBit.Keys.Key;
      Mods    : CuBit.Keys.Modifier_Set;
      Handled : out Boolean;
      Action  : out Host_Action)
   is
      Chg : Boolean := False;
      K   : constant CuBit.Keys.Key := Key;
      use type CuBit.Keys.Key;
   begin
      Handled := False;
      Action := Action_None;

      if Mods (CuBit.Keys.Ctrl) and then not Mods (CuBit.Keys.Alt)
        and then not Mods (CuBit.Keys.Shift) and then K = CuBit.Keys.Q
      then
         Action := Action_Close;
         Handled := True;
         return;
      end if;

      if V.Focus = Focus_None then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_SUB        =>
                     V.Model.Active_Mode :=
                       (if V.Model.Active_Mode = FM.Mode_Subscribe then FM.Mode_Stream else FM.Mode_Subscribe);
                     if V.Model.Active_Mode = FM.Mode_Subscribe then V.Focus := Focus_Sub_Title; end if;
                     Action := Action_State_Changed;
                  when CMD_EXPORT_PDF => Action := Action_Export_PDF;
                  when CMD_REFRESH    => FM.Recompute_Scores_And_Sort (V.Model); FM.Rebuild_Visible (V.Model); Action := Action_State_Changed;
                  when CMD_CLOSE      => Action := Action_Close;
                  when CMD_BRIEF      => V.Model.Active_Mode := FM.Mode_Stream; FM.Select_Nav (V.Model, FM.Nav_Briefing); Action := Action_State_Changed;
                  when CMD_NEWSPAPER  => FM.Toggle_Newspaper_Mode (V.Model); Action := Action_State_Changed;
                  when CMD_ALERTS     => FM.Toggle_VIP_Alerts (V.Model); Action := Action_State_Changed;
                  when others         => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if K = CuBit.Keys.Escape then
         if V.Focus /= Focus_None then
            V.Focus := Focus_None; Handled := True; return;
         elsif V.Model.Active_Mode /= FM.Mode_Stream then
            V.Model.Active_Mode := FM.Mode_Stream; Handled := True; Action := Action_State_Changed; return;
         end if;
      end if;

      if (K = CuBit.Keys.Backspace or else K = CuBit.Keys.Delete) and then V.Focus /= Focus_None then
         case V.Focus is
            when Focus_Search =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Search_Edit, Chg);
               else LE.Delete_Forward (V.Search_Edit, Chg); end if;
               if Chg then FM.Set_Search (V.Model, LE.Content (V.Search_Edit)); end if;
            when Focus_Sub_Title =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Sub_Title, Chg);
               else LE.Delete_Forward (V.Sub_Title, Chg); end if;
            when Focus_Sub_URL =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Sub_URL, Chg);
               else LE.Delete_Forward (V.Sub_URL, Chg); end if;
            when Focus_None =>
               null;
         end case;
         Handled := True;
         if Chg then Action := Action_State_Changed; end if;
         return;
      end if;

      if K = CuBit.Keys.Tab and then V.Model.Active_Mode = FM.Mode_Subscribe then
         V.Focus := (if V.Focus = Focus_Sub_Title then Focus_Sub_URL else Focus_Sub_Title);
         Handled := True;
         return;
      end if;

      if V.Focus = Focus_None and then not Mods (CuBit.Keys.Ctrl) and then not Mods (CuBit.Keys.Alt) then
         if K = CuBit.Keys.J then
            FM.Step_Item (V.Model, 1); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.K then
            FM.Step_Item (V.Model, -1); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.P then
            FM.Toggle_Newspaper_Mode (V.Model); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.G then
            Handled := True; Action := Action_Export_PDF;
         elsif K = CuBit.Keys.Equals then
            FM.Vote_Selected (V.Model, CF.Vote_Interesting); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.Minus then
            FM.Vote_Selected (V.Model, CF.Vote_Less); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.S then
            FM.Save_Selected_To_Notes (V.Model); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.Space then
            FM.Toggle_Podcast_Play (V.Model); Handled := True; Action := Action_State_Changed;
         elsif K = CuBit.Keys.Slash then
            V.Focus := Focus_Search; Handled := True;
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
         when Focus_Sub_URL =>
            LE.Insert (V.Sub_URL, [1 => Ch], Chg);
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
      Host_Act : out Host_Action)
   is
      pragma Unreferenced (X, Y);
   begin
      Handled := False;
      Host_Act := Action_None;

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Hit) then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Controls, ID_MENU_BASE, Hit, Act, Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_SUB        =>
                     V.Model.Active_Mode :=
                       (if V.Model.Active_Mode = FM.Mode_Subscribe then FM.Mode_Stream else FM.Mode_Subscribe);
                     if V.Model.Active_Mode = FM.Mode_Subscribe then V.Focus := Focus_Sub_Title; end if;
                     Host_Act := Action_State_Changed;
                  when CMD_EXPORT_PDF => Host_Act := Action_Export_PDF;
                  when CMD_REFRESH    => FM.Recompute_Scores_And_Sort (V.Model); FM.Rebuild_Visible (V.Model); Host_Act := Action_State_Changed;
                  when CMD_CLOSE      => Host_Act := Action_Close;
                  when CMD_BRIEF      => V.Model.Active_Mode := FM.Mode_Stream; FM.Select_Nav (V.Model, FM.Nav_Briefing); Host_Act := Action_State_Changed;
                  when CMD_NEWSPAPER  => FM.Toggle_Newspaper_Mode (V.Model); Host_Act := Action_State_Changed;
                  when CMD_ALERTS     => FM.Toggle_VIP_Alerts (V.Model); Host_Act := Action_State_Changed;
                  when others         => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Act /= Ctl.Pointer_Press then return; end if;

      if Hit = ID_Search_Field then
         V.Focus := Focus_Search; Handled := True;
      elsif Hit = ID_Sub_Title then
         V.Focus := Focus_Sub_Title; Handled := True;
      elsif Hit = ID_Sub_URL then
         V.Focus := Focus_Sub_URL; Handled := True;
      elsif Hit in ID_Nav_Base .. ID_Nav_Base + 6 then
         V.Focus := Focus_None;
         FM.Select_Nav (V.Model, FM.Nav_Filter'Val (Natural (Hit - ID_Nav_Base)));
         Handled := True;
         Host_Act := Action_State_Changed;
      elsif Hit in ID_Item_Base .. ID_Item_Base + Ctl.Control_ID (FM.Max_Items - 1) then
         declare
            Pos : constant Positive := Positive (Hit - ID_Item_Base) + 1;
         begin
            if Pos <= V.Model.Visible_Count then
               V.Focus := Focus_None;
               FM.Select_Item (V.Model, V.Model.Visible_IDs (Pos));
               Handled := True;
               Host_Act := Action_State_Changed;
            end if;
         end;
      end if;
   end Handle_Pointer;

end Feeds_View;
