------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of the 3-pane Alloy 3D-beveled UI for CuBit Mail & Contacts
--  (mail.app, APP-010.16). Built strictly with CuBit.UI widgets.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.Mail;
with CuBit.UI.Icons;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;

package body Mail_View is
   package UI  renames CuBit.UI;
   package W   renames CuBit.UI.Widgets;
   package Ctl renames CuBit.UI.Controls;
   package Menus renames CuBit.UI.Menus;
   package SL  renames CuBit.UI.Status_Lines;
   package LE  renames Field_Edits;
   package MM  renames Mail_Model;
   package CM  renames CuBit.Mail;
   use type Ctl.Pointer_Action;
   use type MM.Mailbox_Kind, MM.View_Mode;
   use type CM.Security_Verdict, CM.Link_Risk, CM.Auth_Status;

   --  Control IDs
   ID_Btn_Compose   : constant Ctl.Control_ID := 101;
   ID_Btn_Reply     : constant Ctl.Control_ID := 102;
   ID_Btn_Archive   : constant Ctl.Control_ID := 103;
   ID_Btn_Delete    : constant Ctl.Control_ID := 104;
   ID_Search_Field  : constant Ctl.Control_ID := 105;
   ID_Btn_Alerts    : constant Ctl.Control_ID := 106;
   ID_Btn_Contacts    : constant Ctl.Control_ID := 107;
   ID_Btn_Sync        : constant Ctl.Control_ID := 108;
   ID_Btn_WelcomeComp : constant Ctl.Control_ID := 109;

   ID_Box_Base      : constant Ctl.Control_ID := 200; -- 200 .. 205
   ID_Thread_Base   : constant Ctl.Control_ID := 300; -- 300 .. 331
   ID_Contact_Base  : constant Ctl.Control_ID := 400; -- 400 .. 423

   ID_Btn_Todo      : constant Ctl.Control_ID := 501;
   ID_Btn_Calendar  : constant Ctl.Control_ID := 502;
   ID_Btn_Source    : constant Ctl.Control_ID := 503;
   ID_Btn_Quarant   : constant Ctl.Control_ID := 504;
   ID_Btn_AcceptICS : constant Ctl.Control_ID := 505;
   ID_Btn_CopyURL   : constant Ctl.Control_ID := 506;
   ID_Btn_NextLink  : constant Ctl.Control_ID := 507;
   ID_Reply_Field   : constant Ctl.Control_ID := 508;
   ID_Btn_SendReply : constant Ctl.Control_ID := 509;

   ID_Comp_To       : constant Ctl.Control_ID := 601;
   ID_Comp_Subj     : constant Ctl.Control_ID := 602;
   ID_Comp_Body     : constant Ctl.Control_ID := 603;
   ID_Btn_CompSend  : constant Ctl.Control_ID := 604;
   ID_Btn_CompCanc  : constant Ctl.Control_ID := 605;
   ID_Btn_CompToCtc : constant Ctl.Control_ID := 606;
   ID_MENU_BASE     : constant Menus.ID_Base  := 700;

   MENU_HEIGHT      : constant Positive := 24;
   CMD_COMPOSE      : constant Natural := 1;
   CMD_REPLY        : constant Natural := 2;
   CMD_SYNC         : constant Natural := 3;
   CMD_CLOSE        : constant Natural := 4;
   CMD_ARCHIVE      : constant Natural := 10;
   CMD_DELETE       : constant Natural := 11;
   CMD_TODO         : constant Natural := 12;
   CMD_CALENDAR     : constant Natural := 13;
   CMD_CONTACTS     : constant Natural := 20;
   CMD_ALERTS       : constant Natural := 21;

   M_MAIL_TXT       : aliased constant String := "Mail";
   M_MSG_TXT        : aliased constant String := "Message";
   M_VIEW_TXT       : aliased constant String := "View";
   MI_COMP_TXT      : aliased constant String := "Compose";
   MI_REP_TXT       : aliased constant String := "Reply";
   MI_SYNC_TXT      : aliased constant String := "Sync Mail";
   MI_CLOSE_TXT     : aliased constant String := "Close";
   MI_ARCH_TXT      : aliased constant String := "Archive";
   MI_DEL_TXT       : aliased constant String := "Delete";
   MI_TODO_TXT      : aliased constant String := "Add to Notes To-Dos";
   MI_CAL_TXT       : aliased constant String := "Add to Calendar";
   MI_CTC_TXT       : aliased constant String := "Contacts";
   MI_ALT_TXT       : aliased constant String := "Desktop Alerts";
   CHORD_CLOSE      : constant CuBit.Keys.Chord := CuBit.Keys."+" (CuBit.Keys.Ctrl, CuBit.Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_MAIL_TXT'Access, Mnemonic => 'M');
      Mdl.Menus (2) := (Caption => M_MSG_TXT'Access, Mnemonic => 'e');
      Mdl.Menus (3) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 10;
      Mdl.Items (1) := (Parent => 1, Caption => MI_COMP_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.C), Mnemonic => 'C', Command => CMD_COMPOSE, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_REP_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.R), Mnemonic => 'R', Command => CMD_REPLY, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_SYNC_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.F5), Mnemonic => 'S', Command => CMD_SYNC, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_ARCH_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.E), Mnemonic => 'A', Command => CMD_ARCHIVE, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => MI_DEL_TXT'Access, Mnemonic => 'D', Command => CMD_DELETE, Separator => True, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => MI_TODO_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.T), Mnemonic => 'T', Command => CMD_TODO, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => MI_CAL_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.A), Mnemonic => 'l', Command => CMD_CALENDAR, others => <>);
      Mdl.Items (9) := (Parent => 3, Caption => MI_CTC_TXT'Access, Mnemonic => 'C', Command => CMD_CONTACTS, Checked => V.Model.Active_Mode = MM.Mode_Contacts, others => <>);
      Mdl.Items (10) := (Parent => 3, Caption => MI_ALT_TXT'Access, Mnemonic => 'A', Command => CMD_ALERTS, Checked => V.Model.Alerts_Enabled, others => <>);
      return Mdl;
   end Build_Menu_Model;

   --  Alloy semantic accents
   Cobalt_Fill  : constant UI.Color := UI.Color (16#FF_2F5EA8#);
   Cobalt_Dark  : constant UI.Color := UI.Color (16#FF_21447B#);
   Paper_White  : constant UI.Color := UI.Color (16#FF_FFFFFF#);
   Header_Tint  : constant UI.Color := UI.Color (16#FF_F4F7FB#);
   Card_Tint    : constant UI.Color := UI.Color (16#FF_EDF2F8#);
   Green_Bg     : constant UI.Color := UI.Color (16#FF_DCF4E4#);
   Green_Text   : constant UI.Color := UI.Color (16#FF_1A6B3A#);
   Green_Dot    : constant UI.Color := UI.Color (16#FF_2E9E56#);
   Amber_Bg     : constant UI.Color := UI.Color (16#FF_FCECD2#);
   Amber_Text   : constant UI.Color := UI.Color (16#FF_96520B#);
   Crimson_Bg   : constant UI.Color := UI.Color (16#FF_FADDDD#);
   Crimson_Text : constant UI.Color := UI.Color (16#FF_A12020#);
   Cyan_Bg      : constant UI.Color := UI.Color (16#FF_D9EEF8#);
   Cyan_Text    : constant UI.Color := UI.Color (16#FF_185F82#);

   Chord_C  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.C);
   Chord_R  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.R);
   Chord_E  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.E);
   Chord_T  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.T);
   Chord_A  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.A);
   Chord_F5 : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.F5);
   Chord_J  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.J);
   Chord_K  : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.K);

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      if S'Length > 1 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Img;

   function Format_Size (Bytes : Natural) return String is
   begin
      if Bytes >= 1024 then
         return Trim_Img (Bytes / 1024) & " KB";
      else
         return Trim_Img (Bytes) & " B";
      end if;
   end Format_Size;

   procedure Draw_Pill
     (C      : UI.Canvas;
      X, Y   : Natural;
      Text   : String;
      Bg     : UI.Color;
      Fg     : UI.Color;
      Edge   : UI.Color;
      Width  : out Natural)
   is
      TW    : constant Natural := UI.UI_Text_Width (Text);
      W_Box : constant Natural := TW + 14;
      H_Box : constant Natural := 22;
   begin
      Width := W_Box;
      UI.Fill_Rect (C, (X, Y, W_Box, H_Box), Bg);
      UI.Stroke_Rect (C, (X, Y, W_Box, H_Box), Edge, Edge);
      UI.Draw_UI_Text_Transparent (C, X + 7, Y + 4, Text, Fg);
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
      if Focused then
         declare
            CX : constant Natural :=
              R.x + 8 + (if Text'Length > 0 then UI.UI_Text_Width (UI.Fit_UI_Text (Text, Max_W)) else 0);
         begin
            if CX + 2 < R.x + R.w then
               UI.Fill_Rect (C, (CX + 1, R.y + 5, 2, (if R.h > 10 then R.h - 10 else 14)), Cobalt_Fill);
            end if;
         end;
      end if;
   end Draw_Line_Box;

   procedure Draw_Wrapped_Text
     (C      : UI.Canvas;
      Area   : UI.Rect;
      Text   : String;
      Fg     : UI.Color;
      Line_H : Positive := 20;
      Mono   : Boolean := False;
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
                                (if Mono then UI.Code_Text_Width (Text (Seg_Start .. K))
                                 else UI.UI_Text_Width (Text (Seg_Start .. K)));
                           begin
                              exit when W_Now > Area.w and then K > Seg_Start;
                              Best_End := K;
                              if Text (K) = ' ' then
                                 Last_Sp := K;
                              end if;
                              K := K + 1;
                           end;
                        end loop;
                        if Best_End < Seg_End and then Last_Sp > Seg_Start then
                           Best_End := Last_Sp - 1;
                        end if;
                        if Mono then
                           UI.Draw_Code_Text_Transparent
                             (C, Area.x, Y, Text (Seg_Start .. Best_End), Fg);
                        else
                           UI.Draw_UI_Text_Transparent
                             (C, Area.x, Y, Text (Seg_Start .. Best_End), Fg);
                        end if;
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
               if Pos <= Text'Last and then Text (Pos) = ASCII.LF then
                  Pos := Pos + 1;
               end if;
            end;
         end if;
      end loop;
      End_Y := Y;
   end Draw_Wrapped_Text;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False) is
      Acc : Boolean := False;
   begin
      MM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      LE.Initialize (V.Search_Edit, "", Acc);
      LE.Initialize (V.Reply_Edit, "", Acc);
      LE.Initialize (V.Comp_To_Edit, "", Acc);
      LE.Initialize (V.Comp_Subj, "", Acc);
      LE.Initialize (V.Comp_Body, "", Acc);
      pragma Unreferenced (Acc);
      V.Focus := Focus_None;
   end Initialize;

   ---------------------------------------------------------------------------
   --  Main 3-Pane Render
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

      Left_W    : constant Natural := 206;
      Mid_W     : constant Natural := 326;
      Right_X   : constant Natural := Bounds.x + Left_W + Mid_W + 12;
      Right_W   : constant Natural :=
        (if Bounds.w > Left_W + Mid_W + 18
         then Bounds.w - Left_W - Mid_W - 18 else 320);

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
         Sync_W     : constant Natural := W.Button_Width ("     Sync", Chord_F5);
         Contacts_L : constant String :=
           (if V.Model.Active_Mode = MM.Mode_Contacts then "Mail" else "Contacts");
         Contacts_W : constant Natural := W.Button_Width (Contacts_L);
         Alerts_L   : constant String :=
           (if V.Model.Alerts_Enabled then "Alerts: On" else "Alerts: Off");
         Alerts_W   : constant Natural := W.Button_Width (Alerts_L);
         BW         : Natural;
      begin
         UI.Draw_Raised_Box (C, TB, Colors);

         BW := W.Button_Width ("Compose", Chord_C);
         W.Button (C, UI_St, Controls, ID_Btn_Compose, (X, Y, BW, BH), Damage, Colors,
                   "Compose", Res, hint => Chord_C);
         if Res.activated then
            V.Model.Active_Mode := MM.Mode_Compose;
            V.Focus := Focus_Compose_To;
            Action := Action_State_Changed;
         end if;
         X := X + BW + 6;

         BW := W.Button_Width ("Reply", Chord_R);
         W.Button (C, UI_St, Controls, ID_Btn_Reply, (X, Y, BW, BH), Damage, Colors,
                   "Reply", Res, hint => Chord_R);
         if Res.activated then
            if V.Model.Selected_Thread in 1 .. V.Model.Thread_Count then
               V.Model.Active_Mode := MM.Mode_Mail;
               V.Focus := Focus_Reply;
            else
               V.Model.Active_Mode := MM.Mode_Compose;
               V.Focus := Focus_Compose_To;
            end if;
            Action := Action_State_Changed;
         end if;
         X := X + BW + 6;

         BW := W.Button_Width ("Archive", Chord_E);
         W.Button (C, UI_St, Controls, ID_Btn_Archive, (X, Y, BW, BH), Damage, Colors,
                   "Archive", Res, hint => Chord_E);
         if Res.activated then
            MM.Archive_Selected (V.Model);
            Action := Action_State_Changed;
         end if;
         X := X + BW + 6;

         BW := W.Button_Width ("     Delete");
         W.Button (C, UI_St, Controls, ID_Btn_Delete, (X, Y, BW, BH), Damage, Colors,
                   "     Delete", Res);
         CuBit.UI.Icons.Draw (C, X + 6, Y + 6, CuBit.UI.Icons.Trash);
         if Res.activated then
            MM.Delete_Selected (V.Model);
            Action := Action_State_Changed;
         end if;
         X := X + BW + 10;

         declare
            Sync_X     : constant Natural := Right_Edge - Sync_W;
            Contacts_X : constant Natural := Sync_X - Contacts_W - 6;
            Alerts_X   : constant Natural := Contacts_X - Alerts_W - 6;
            Search_W   : constant Natural :=
              (if Alerts_X > X + 18 then Alerts_X - X - 10 else 0);
         begin
            if Search_W >= 60 then
               Draw_Line_Box
                 (C, Controls, ID_Search_Field, (X, Y, Search_W, BH), Colors,
                  LE.Content (V.Search_Edit), "Search mail...",
                  Focused => (V.Focus = Focus_Search));
            end if;

            W.Button (C, UI_St, Controls, ID_Btn_Alerts, (Alerts_X, Y, Alerts_W, BH), Damage, Colors,
                      Alerts_L, Res);
            if Res.activated then
               MM.Toggle_Alerts (V.Model);
               Action := Action_State_Changed;
            end if;

            W.Button (C, UI_St, Controls, ID_Btn_Contacts, (Contacts_X, Y, Contacts_W, BH), Damage, Colors,
                      Contacts_L, Res);
            if Res.activated then
               V.Model.Active_Mode :=
                 (if V.Model.Active_Mode = MM.Mode_Contacts then MM.Mode_Mail else MM.Mode_Contacts);
               Action := Action_State_Changed;
            end if;

            W.Button (C, UI_St, Controls, ID_Btn_Sync, (Sync_X, Y, Sync_W, BH), Damage, Colors,
                      "     Sync", Res, hint => Chord_F5);
            CuBit.UI.Icons.Draw (C, Sync_X + 6, Y + 6, CuBit.UI.Icons.Refresh);
            if Res.activated then
               V.Model.Synced_Secs_Ago := 0;
               Action := Action_State_Changed;
            end if;
         end;
      end;

      -----------------------------------------------------------------------
      --  2. Left Slim Mailboxes & Accounts Rail
      -----------------------------------------------------------------------
      declare
         Rail  : constant UI.Rect := (Bounds.x + 6, Body_Y + 6, UI.Sub_Clamp (Left_W, 6), UI.Sub_Clamp (Body_H, 12));
         RY    : Natural := Rail.y + 6;
         Row_H : constant Natural := 32;
      begin
         UI.Draw_Sunken_Box (C, Rail, Colors.panel, Colors);

         for Box in MM.Mailbox_Kind loop
            declare
               R      : constant UI.Rect := (Rail.x + 4, RY, UI.Sub_Clamp (Rail.w, 8), Row_H);
               Is_Sel : constant Boolean :=
                 V.Model.Active_Mode = MM.Mode_Mail and then V.Model.Active_Mailbox = Box;
               Cnt    : constant Natural :=
                 (if Box in MM.Box_Inbox | MM.Box_VIP then MM.Unread_Count (V.Model, Box)
                  else MM.Mailbox_Count (V.Model, Box));
               CID    : constant Ctl.Control_ID := ID_Box_Base + Ctl.Control_ID (MM.Mailbox_Kind'Pos (Box));
            begin
               Ctl.Add_Surface (Controls, CID, R);
               if Is_Sel then
                  UI.Fill_Rect (C, R, Cobalt_Fill);
                  UI.Stroke_Rect (C, R, Cobalt_Dark, Cobalt_Dark);
                  UI.Draw_Emphasis_Text_Transparent (C, R.x + 12, R.y + 8, MM.Mailbox_Label (Box), Paper_White);
               else
                  UI.Draw_UI_Text_Transparent (C, R.x + 12, R.y + 8, MM.Mailbox_Label (Box), Colors.text);
               end if;
               if Cnt > 0 then
                  declare
                     Img : constant String := Trim_Img (Cnt);
                     BW  : constant Natural := UI.UI_Text_Width (Img) + 12;
                     BX  : constant Natural := R.x + R.w - BW - 8;
                     BY  : constant Natural := R.y + 6;
                     Bg  : constant UI.Color :=
                       (if Box = MM.Box_Quarantine then Amber_Bg
                        elsif Is_Sel then Paper_White
                        else Colors.field);
                     Fg  : constant UI.Color :=
                       (if Box = MM.Box_Quarantine then Amber_Text
                        elsif Is_Sel then Cobalt_Fill
                        else Colors.text);
                  begin
                     UI.Fill_Rect (C, (BX, BY, BW, 20), Bg);
                     UI.Stroke_Rect (C, (BX, BY, BW, 20), Colors.edge, Colors.edge);
                     UI.Draw_UI_Text_Transparent (C, BX + 6, BY + 3, Img, Fg);
                  end;
               end if;
               RY := RY + Row_H + 2;
            end;
         end loop;

         --  Accounts section
         RY := RY + 10;
         UI.Fill_Rect (C, (Rail.x + 10, RY, UI.Sub_Clamp (Rail.w, 20), 1), Colors.edge);
         RY := RY + 12;
         UI.Draw_Emphasis_Text_Transparent (C, Rail.x + 12, RY, "ACCOUNTS", Colors.muted);
         RY := RY + 24;

         for I in 1 .. V.Model.Account_Count loop
            declare
               Acc   : MM.Account_Info renames V.Model.Accounts (I);
               PW    : Natural := 0;
               Proto : constant String := Acc.Protocol (1 .. Acc.Proto_Len);
               Addr  : constant String := Acc.Address (1 .. Acc.Addr_Len);
               P_W   : constant Natural := UI.UI_Text_Width (Proto) + 14;
               Max_W : constant Natural := (if Rail.w > P_W + 34 then Rail.w - P_W - 34 else 72);
            begin
               UI.Fill_Rect (C, (Rail.x + 12, RY + 5, 7, 7), Green_Dot);
               UI.Draw_UI_Text_Transparent
                 (C, Rail.x + 24, RY, UI.Fit_UI_Text (Addr, Max_W), Colors.text);
               Draw_Pill (C, Rail.x + Rail.w - P_W - 8, RY - 2,
                          Proto, Header_Tint, Colors.muted, Colors.edge, PW);
               pragma Unreferenced (PW);
               RY := RY + 28;
            end;
         end loop;

         --  Link protection indicator card in bottom of rail
         if RY + 58 < Rail.y + Rail.h and then Rail.h >= 60 then
            declare
               Card : constant UI.Rect :=
                 (Rail.x + 8, Rail.y + UI.Sub_Clamp (Rail.h, 56), UI.Sub_Clamp (Rail.w, 16), 48);
            begin
               UI.Fill_Rect (C, Card, Header_Tint);
               UI.Stroke_Rect (C, Card, Colors.edge, Colors.edge);
               UI.Draw_Emphasis_Text_Transparent (C, Card.x + 8, Card.y + 6, "Link Protection", Cobalt_Fill);
               UI.Draw_UI_Text_Transparent (C, Card.x + 8, Card.y + 25, "Links open safely", Colors.muted);
            end;
         end if;
      end;

      -----------------------------------------------------------------------
      --  3. Middle Thread List (or Contacts List)
      -----------------------------------------------------------------------
      declare
         Mid : constant UI.Rect := (Bounds.x + Left_W + 6, Body_Y + 6, Mid_W, UI.Sub_Clamp (Body_H, 12));
         Y   : Natural := Mid.y + 4;
      begin
         UI.Draw_Sunken_Box (C, Mid, Paper_White, Colors);

         if V.Model.Active_Mode = MM.Mode_Contacts then
            declare
               Hdr : constant UI.Rect := (Mid.x + 2, Mid.y + 2, UI.Sub_Clamp (Mid.w, 4), 32);
            begin
               UI.Fill_Rect (C, Hdr, Header_Tint);
               UI.Draw_Emphasis_Text_Transparent
                 (C, Hdr.x + 12, Hdr.y + 8, "vCard 4.0 Contacts (" & Trim_Img (V.Model.Contact_Count) & ")",
                  Colors.text);
               UI.Fill_Rect (C, (Hdr.x, Hdr.y + Hdr.h, Hdr.w, 1), Colors.edge);
               Y := Hdr.y + Hdr.h + 4;
            end;
            for I in 1 .. V.Model.Contact_Count loop
               exit when Y + 54 > Mid.y + UI.Sub_Clamp (Mid.h, 4);
               declare
                  Ctc : CM.Contact_Record renames V.Model.Contacts (I);
                  R   : constant UI.Rect := (Mid.x + 4, Y, UI.Sub_Clamp (Mid.w, 8), 52);
                  Sel : constant Boolean := V.Model.Selected_Contact = I;
                  PW  : Natural := 0;
               begin
                  Ctl.Add_Surface (Controls, ID_Contact_Base + Ctl.Control_ID (I - 1), R);
                  if Sel then
                     UI.Fill_Rect (C, R, Cobalt_Fill);
                     UI.Draw_Emphasis_Text_Transparent
                       (C, R.x + 12, R.y + 8, Ctc.Name (1 .. Ctc.Name_Len), Paper_White);
                     UI.Draw_UI_Text_Transparent
                       (C, R.x + 12, R.y + 28, Ctc.Email (1 .. Ctc.Email_Len), Header_Tint);
                  else
                     UI.Draw_Emphasis_Text_Transparent
                       (C, R.x + 12, R.y + 8, Ctc.Name (1 .. Ctc.Name_Len), Colors.text);
                     UI.Draw_UI_Text_Transparent
                       (C, R.x + 12, R.y + 28, Ctc.Email (1 .. Ctc.Email_Len), Colors.muted);
                  end if;
                  if Ctc.Is_VIP then
                     Draw_Pill (C, R.x + R.w - 44, R.y + 8, "VIP", Amber_Bg, Amber_Text, Colors.edge, PW);
                     pragma Unreferenced (PW);
                  end if;
                  UI.Fill_Rect (C, (Mid.x + 8, R.y + R.h, Mid.w - 16, 1), Colors.edge);
                  Y := Y + 54;
               end;
            end loop;
         else
            if V.Model.Visible_Count = 0 then
               UI.Draw_Emphasis_Text_Transparent
                 (C, Mid.x + 16, Mid.y + 18,
                  (if V.Model.Thread_Count = 0 then "No messages yet" else "No matching messages"),
                  Colors.text);
               UI.Draw_UI_Text_Transparent
                 (C, Mid.x + 16, Mid.y + 40,
                  (if V.Model.Account_Count = 0
                   then "No mail accounts configured."
                   else "Your inbox is empty."),
                  Colors.muted);
            else
               for Pos in 1 .. V.Model.Visible_Count loop
                  exit when Y + 74 > Mid.y + Mid.h - 4;
                  declare
                     Idx    : constant Positive := V.Model.Visible_IDs (Pos);
                     T      : MM.Thread_Item renames V.Model.Threads (Idx);
                     R      : constant UI.Rect := (Mid.x + 4, Y, Mid.w - 8, 70);
                     Sel    : constant Boolean := V.Model.Selected_Thread = Idx;
                     Date_S : constant String := T.Parsed.Date_Text (1 .. T.Parsed.Date_Len);
                     Date_W : constant Natural := UI.UI_Text_Width (Date_S);
                     Sender_Max : constant Natural :=
                       (if R.w > Date_W + 58 then R.w - Date_W - 58 else 110);
                     Fg_Main : constant UI.Color := (if Sel then Paper_White else Colors.text);
                     Fg_Sub  : constant UI.Color := (if Sel then Header_Tint else Colors.muted);
                     Pill_X  : Natural := R.x + R.w - 8;
                     PW      : Natural := 0;
                  begin
                     Ctl.Add_Surface (Controls, ID_Thread_Base + Ctl.Control_ID (Pos - 1), R);
                     if Sel then
                        UI.Fill_Rect (C, R, Cobalt_Fill);
                        UI.Stroke_Rect (C, R, Cobalt_Dark, Cobalt_Dark);
                     end if;

                     if T.Unread then
                        UI.Fill_Rect (C, (R.x + 8, R.y + 13, 8, 8),
                                      (if Sel then Paper_White else Cobalt_Fill));
                     end if;

                     declare
                        Sender_Label : constant String :=
                          (if T.Parsed.Verdict = CM.Verdict_Phishing
                           then T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & " <" &
                                CM.Domain_Of_Address (T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len)) & ">"
                           else T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len));
                     begin
                        if T.Unread or else Sel then
                           UI.Draw_Emphasis_Text_Transparent
                             (C, R.x + 22, R.y + 9, UI.Fit_UI_Text (Sender_Label, Sender_Max), Fg_Main);
                        else
                           UI.Draw_UI_Text_Transparent
                             (C, R.x + 22, R.y + 9, UI.Fit_UI_Text (Sender_Label, Sender_Max), Fg_Main);
                        end if;
                     end;
                     UI.Draw_UI_Text_Transparent
                       (C, R.x + R.w - Date_W - 10, R.y + 10, Date_S, Fg_Sub);

                     if T.Parsed.Verdict = CM.Verdict_Phishing then
                        Pill_X := Pill_X - (UI.UI_Text_Width ("Phish") + 14);
                        Draw_Pill (C, Pill_X, R.y + 36, "Phish", Crimson_Bg, Crimson_Text, Crimson_Text, PW);
                        Pill_X := Pill_X - 4;
                     elsif T.Parsed.SMIME_Signed then
                        Pill_X := Pill_X - (UI.UI_Text_Width ("S/MIME") + 14);
                        Draw_Pill (C, Pill_X, R.y + 36, "S/MIME", Green_Bg, Green_Text, Green_Text, PW);
                        Pill_X := Pill_X - 4;
                     elsif T.Parsed.DKIM = CM.Auth_Pass then
                        Pill_X := Pill_X - (UI.UI_Text_Width ("DKIM") + 14);
                        Draw_Pill (C, Pill_X, R.y + 36, "DKIM", Green_Bg, Green_Text, Green_Text, PW);
                        Pill_X := Pill_X - 4;
                     end if;
                     if T.Parsed.Invite.Present then
                        Pill_X := Pill_X - (UI.UI_Text_Width (".ics") + 14);
                        Draw_Pill (C, Pill_X, R.y + 36, ".ics", Cyan_Bg, Cyan_Text, Cyan_Text, PW);
                        Pill_X := Pill_X - 4;
                     end if;
                     pragma Unreferenced (PW);

                     declare
                        Subj_Max : constant Natural :=
                          (if Pill_X > R.x + 28 then Pill_X - (R.x + 28) else 100);
                     begin
                        UI.Draw_UI_Text_Transparent
                          (C, R.x + 22, R.y + 38,
                           UI.Fit_UI_Text (T.Parsed.Subject (1 .. T.Parsed.Subject_Len), Subj_Max),
                           Fg_Main);
                     end;

                     UI.Fill_Rect (C, (Mid.x + 8, R.y + R.h + 1, Mid.w - 16, 1), Colors.edge);
                     Y := Y + 72;
                  end;
               end loop;
            end if;
         end if;
      end;

      -----------------------------------------------------------------------
      --  4. Right Pane: Reader / Contacts Detail / Compose
      -----------------------------------------------------------------------
      declare
         Pane : constant UI.Rect := (Right_X, Body_Y + 6, Right_W, Body_H - 12);
      begin
         if V.Model.Active_Mode = MM.Mode_Contacts then
            UI.Draw_Sunken_Box (C, Pane, Paper_White, Colors);
            if V.Model.Selected_Contact in 1 .. V.Model.Contact_Count then
               declare
                  Ctc   : CM.Contact_Record renames V.Model.Contacts (V.Model.Selected_Contact);
                  Hdr   : constant UI.Rect := (Pane.x + 2, Pane.y + 2, Pane.w - 4, 72);
                  CY    : Natural := Hdr.y + Hdr.h + 16;
                  VCard : constant String := CM.Format_VCard (Ctc);
                  BW    : constant Natural := W.Button_Width ("Compose Email");
               begin
                  UI.Fill_Rect (C, Hdr, Header_Tint);
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Hdr.x + 16, Hdr.y + 14, Ctc.Name (1 .. Ctc.Name_Len), Colors.text);
                  UI.Draw_UI_Text_Transparent
                    (C, Hdr.x + 16, Hdr.y + 40,
                     Ctc.Email (1 .. Ctc.Email_Len) & "   |   " & Ctc.Org (1 .. Ctc.Org_Len),
                     Colors.muted);
                  W.Button (C, UI_St, Controls, ID_Btn_CompToCtc,
                            (Hdr.x + Hdr.w - BW - 14, Hdr.y + 22, BW, 28), Damage, Colors,
                            "Compose Email", Res);
                  if Res.activated then
                     declare
                        Acc : Boolean := False;
                     begin
                        LE.Initialize (V.Comp_To_Edit, Ctc.Email (1 .. Ctc.Email_Len), Acc);
                        pragma Unreferenced (Acc);
                     end;
                     V.Model.Active_Mode := MM.Mode_Compose;
                     V.Focus := Focus_Compose_Subj;
                     Action := Action_State_Changed;
                  end if;
                  UI.Fill_Rect (C, (Hdr.x, Hdr.y + Hdr.h, Hdr.w, 1), Colors.edge);

                  UI.Draw_Emphasis_Text_Transparent (C, Pane.x + 16, CY, "Contact Notes", Colors.text);
                  CY := CY + 24;
                  UI.Draw_UI_Text_Transparent (C, Pane.x + 16, CY, Ctc.Note (1 .. Ctc.Note_Len), Colors.muted);
                  CY := CY + 36;

                  UI.Draw_Emphasis_Text_Transparent (C, Pane.x + 16, CY, "RFC 6350 vCard 4.0 Record", Colors.text);
                  CY := CY + 24;
                  declare
                     Box   : constant UI.Rect := (Pane.x + 16, CY, Pane.w - 32, 188);
                     Dummy : Natural := 0;
                  begin
                     UI.Draw_Sunken_Box (C, Box, Header_Tint, Colors);
                     Draw_Wrapped_Text
                       (C, (Box.x + 12, Box.y + 10, Box.w - 24, Box.h - 20),
                        VCard, Colors.text, Line_H => 20, Mono => True, End_Y => Dummy);
                     pragma Unreferenced (Dummy);
                  end;
               end;
            else
               declare
                  Dummy : Natural := 0;
               begin
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Pane.x + 28, Pane.y + 30, "Contacts", Colors.text);
                  Draw_Wrapped_Text
                    (C, (Pane.x + 28, Pane.y + 56, UI.Sub_Clamp (Pane.w, 56), 60),
                     "No contacts saved yet. Contacts from synced accounts or composed recipients will appear here.",
                     Colors.muted, Line_H => 22, End_Y => Dummy);
                  pragma Unreferenced (Dummy);
               end;
            end if;

         elsif V.Model.Active_Mode = MM.Mode_Compose then
            UI.Draw_Sunken_Box (C, Pane, Header_Tint, Colors);
            declare
               Y  : Natural := Pane.y + 18;
               FW : constant Natural := Pane.w - 112;
            begin
               UI.Draw_Emphasis_Text_Transparent (C, Pane.x + 16, Y, "New Message", Colors.text);
               Y := Y + 34;

               UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "To:", Colors.muted);
               Draw_Line_Box (C, Controls, ID_Comp_To, (Pane.x + 92, Y, FW, 28), Colors,
                              LE.Content (V.Comp_To_Edit), "recipient@cubit-os.com",
                              Focused => (V.Focus = Focus_Compose_To));
               Y := Y + 38;

               UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "Subject:", Colors.muted);
               Draw_Line_Box (C, Controls, ID_Comp_Subj, (Pane.x + 92, Y, FW, 28), Colors,
                              LE.Content (V.Comp_Subj), "Subject line...",
                              Focused => (V.Focus = Focus_Compose_Subj));
               Y := Y + 38;

               UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "Message:", Colors.muted);
               Draw_Line_Box (C, Controls, ID_Comp_Body, (Pane.x + 92, Y, FW, 28), Colors,
                              LE.Content (V.Comp_Body), "Write plain-text message...",
                              Focused => (V.Focus = Focus_Compose_Body));
               Y := Y + 48;

               W.Button (C, UI_St, Controls, ID_Btn_CompSend, (Pane.x + 92, Y, 132, 30), Damage, Colors,
                         "Send Message", Res);
               if Res.activated then
                  declare
                     Sent : Boolean := False;
                     Acc  : Boolean := False;
                  begin
                     MM.Send_Composed
                       (V.Model, LE.Content (V.Comp_To_Edit), LE.Content (V.Comp_Subj),
                        LE.Content (V.Comp_Body), Sent);
                     if Sent then
                        LE.Initialize (V.Comp_To_Edit, "", Acc);
                        LE.Initialize (V.Comp_Subj, "", Acc);
                        LE.Initialize (V.Comp_Body, "", Acc);
                        pragma Unreferenced (Acc);
                        V.Model.Active_Mode := MM.Mode_Mail;
                        Action := Action_State_Changed;
                     end if;
                  end;
               end if;

               W.Button (C, UI_St, Controls, ID_Btn_CompCanc, (Pane.x + 232, Y, 90, 30), Damage, Colors,
                         "Cancel", Res);
               if Res.activated then
                  V.Model.Active_Mode := MM.Mode_Mail;
                  Action := Action_State_Changed;
               end if;
            end;

         elsif V.Model.Selected_Thread in 1 .. V.Model.Thread_Count then
            declare
               T       : MM.Thread_Item renames V.Model.Threads (V.Model.Selected_Thread);
               Hdr_H   : constant Natural := 94;
               Reply_H : constant Natural := 42;
               Guard_H : constant Natural := (if T.Parsed.Link_Count > 0 then 60 else 0);
               Hdr_R   : constant UI.Rect := (Pane.x, Pane.y, Pane.w, Hdr_H);
               Paper_Y : constant Natural := Pane.y + Hdr_H + 6;
               Bottom_Reserved : constant Natural :=
                 Reply_H + (if Guard_H > 0 then Guard_H + 6 else 0) + 6;
               Paper_H : constant Natural :=
                 (if Pane.h > Hdr_H + Bottom_Reserved + 40
                  then Pane.h - Hdr_H - Bottom_Reserved - 6 else 120);
               Paper_R : constant UI.Rect := (Pane.x, Paper_Y, Pane.w, Paper_H);
               PW      : Natural := 0;
               Pill_X  : Natural := Hdr_R.x + Hdr_R.w - 12;
               Btn_X   : Natural := Hdr_R.x + 12;
               BW      : Natural;
            begin
               UI.Draw_Raised_Box (C, Hdr_R, Colors);
               UI.Fill_Rect (C, (Hdr_R.x + 2, Hdr_R.y + 2, Hdr_R.w - 4, Hdr_R.h - 4), Header_Tint);

               if T.Parsed.Blocked_Trackers > 0 then
                  declare
                     TL : constant String :=
                       Trim_Img (T.Parsed.Blocked_Trackers) &
                       (if T.Parsed.Blocked_Trackers = 1 then " Tracker Blocked" else " Trackers Blocked");
                  begin
                     Pill_X := Pill_X - (UI.UI_Text_Width (TL) + 14);
                     Draw_Pill (C, Pill_X, Hdr_R.y + 32, TL, Card_Tint, Colors.muted, Colors.edge, PW);
                     Pill_X := Pill_X - 6;
                  end;
               end if;

               declare
                  VL  : constant String := CM.Verdict_Label (T.Parsed.Verdict);
                  VBg : constant UI.Color :=
                    (case T.Parsed.Verdict is
                        when CM.Verdict_Verified => Green_Bg,
                        when CM.Verdict_Phishing => Crimson_Bg,
                        when CM.Verdict_Caution  => Amber_Bg,
                        when CM.Verdict_Neutral  => Card_Tint);
                  VFg : constant UI.Color :=
                    (case T.Parsed.Verdict is
                        when CM.Verdict_Verified => Green_Text,
                        when CM.Verdict_Phishing => Crimson_Text,
                        when CM.Verdict_Caution  => Amber_Text,
                        when CM.Verdict_Neutral  => Colors.muted);
               begin
                  Pill_X := Pill_X - (UI.UI_Text_Width (VL) + 14);
                  Draw_Pill (C, Pill_X, Hdr_R.y + 32, VL, VBg, VFg, VFg, PW);
               end;
               pragma Unreferenced (PW);

               UI.Draw_Emphasis_Text_Transparent
                 (C, Hdr_R.x + 12, Hdr_R.y + 10,
                  UI.Fit_UI_Text (T.Parsed.Subject (1 .. T.Parsed.Subject_Len), Hdr_R.w - 28),
                  Colors.text);
               declare
                  Meta : constant String :=
                    "From: " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) &
                    " <" & T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len) & ">" &
                    "  |  " & T.Parsed.Date_Text (1 .. T.Parsed.Date_Len);
                  Meta_Max : constant Natural :=
                    (if Pill_X > Hdr_R.x + 22 then Pill_X - (Hdr_R.x + 22) else 180);
               begin
                  UI.Draw_UI_Text_Transparent
                    (C, Hdr_R.x + 12, Hdr_R.y + 34, UI.Fit_UI_Text (Meta, Meta_Max), Colors.muted);
               end;

               declare
                  Todo_L : constant String :=
                    (if T.Todo_Pushed then "In Notes" else "+ To-Do");
               begin
                  BW := W.Button_Width (Todo_L, Chord_T);
                  W.Button (C, UI_St, Controls, ID_Btn_Todo, (Btn_X, Hdr_R.y + 60, BW, 26),
                            Damage, Colors, Todo_L, Res, hint => Chord_T);
                  if Res.activated then
                     MM.Push_Selected_To_Notes (V.Model);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + BW + 6;
               end;

               if T.Parsed.Invite.Present then
                  declare
                     Cal_L : constant String :=
                       (if T.Invite_Added then "In Cal" else "+ Calendar");
                  begin
                     BW := W.Button_Width (Cal_L, Chord_A);
                     W.Button (C, UI_St, Controls, ID_Btn_Calendar, (Btn_X, Hdr_R.y + 60, BW, 26),
                               Damage, Colors, Cal_L, Res, hint => Chord_A);
                     if Res.activated then
                        MM.Accept_Selected_Invite (V.Model);
                        Action := Action_State_Changed;
                     end if;
                     Btn_X := Btn_X + BW + 6;
                  end;
               end if;

               declare
                  Src_L : constant String :=
                    (if V.Model.Show_Source then "Clean" else "Source");
               begin
                  BW := W.Button_Width (Src_L);
                  W.Button (C, UI_St, Controls, ID_Btn_Source, (Btn_X, Hdr_R.y + 60, BW, 26),
                            Damage, Colors, Src_L, Res);
                  if Res.activated then
                     MM.Toggle_Source (V.Model);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + BW + 6;
               end;

               if T.Parsed.Verdict = CM.Verdict_Phishing then
                  BW := W.Button_Width ("Quarantine");
                  W.Button (C, UI_St, Controls, ID_Btn_Quarant, (Btn_X, Hdr_R.y + 60, BW, 26),
                            Damage, Colors, "Quarantine", Res);
                  if Res.activated then
                     MM.Quarantine_Selected (V.Model);
                     Action := Action_State_Changed;
                  end if;
               end if;

               --  White reading paper area
               UI.Draw_Sunken_Box (C, Paper_R, Paper_White, Colors);

               declare
                  Cur_Y : Natural := Paper_R.y + 14;
                  End_Y : Natural := Cur_Y;
               begin
                  if T.Parsed.Verdict = CM.Verdict_Phishing then
                     declare
                        Warn_R : constant UI.Rect :=
                          (Paper_R.x + 14, Cur_Y, Paper_R.w - 28, 56);
                     begin
                        UI.Fill_Rect (C, Warn_R, Crimson_Bg);
                        UI.Stroke_Rect (C, Warn_R, Crimson_Text, Crimson_Text);
                        UI.Draw_Emphasis_Text_Transparent
                          (C, Warn_R.x + 12, Warn_R.y + 8,
                           "PHISHING WARNING: " &
                           UI.Fit_UI_Text (T.Parsed.Verdict_Reason (1 .. T.Parsed.Verdict_Len), Warn_R.w - 172),
                           Crimson_Text);
                        UI.Draw_UI_Text_Transparent
                          (C, Warn_R.x + 12, Warn_R.y + 30,
                           UI.Fit_UI_Text
                             ("Protected link: cannot launch apps or run scripts automatically.",
                              Warn_R.w - 24),
                           Colors.text);
                        Cur_Y := Cur_Y + 68;
                     end;
                  end if;

                  declare
                     Reserve_Cards : constant Natural :=
                       (if T.Parsed.Invite.Present then 66 else 0) +
                       (if T.Parsed.Attachment_Count > 0 then 38 else 0);
                     Body_Avail : constant Natural :=
                       (if Paper_R.y + Paper_R.h > Cur_Y + Reserve_Cards + 16
                        then Paper_R.y + Paper_R.h - Cur_Y - Reserve_Cards - 16
                        else 80);
                  begin
                     if V.Model.Show_Source then
                        Draw_Wrapped_Text
                          (C, (Paper_R.x + 14, Cur_Y, Paper_R.w - 28, Body_Avail),
                           T.Raw_Source (1 .. T.Raw_Len), Colors.text,
                           Line_H => 18, Mono => True, End_Y => End_Y);
                     else
                        Draw_Wrapped_Text
                          (C, (Paper_R.x + 14, Cur_Y, Paper_R.w - 28, Body_Avail),
                           T.Parsed.Body_Text (1 .. T.Parsed.Body_Len), Colors.text,
                           Line_H => 21, Mono => False, End_Y => End_Y);
                     end if;
                     Cur_Y := End_Y + 14;
                  end;

                  if not V.Model.Show_Source and then T.Parsed.Invite.Present
                    and then Cur_Y + 52 <= Paper_R.y + Paper_R.h - 8
                  then
                     declare
                        Inv  : CM.ICS_Invite renames T.Parsed.Invite;
                        Card : constant UI.Rect := (Paper_R.x + 14, Cur_Y, Paper_R.w - 28, 50);
                        Acc_L : constant String :=
                          (if T.Invite_Added then "Accepted" else "Accept -> Calendar");
                        Acc_W : constant Natural := W.Button_Width (Acc_L);
                     begin
                        UI.Draw_Raised_Box (C, Card, Colors);
                        UI.Fill_Rect (C, (Card.x + 2, Card.y + 2, Card.w - 4, Card.h - 4), Card_Tint);
                        UI.Draw_Emphasis_Text_Transparent
                          (C, Card.x + 12, Card.y + 8,
                           "Calendar Invite: " & Inv.Summary (1 .. Inv.Summary_Len), Colors.text);
                        UI.Draw_UI_Text_Transparent
                          (C, Card.x + 12, Card.y + 28,
                           Inv.When_Text (1 .. Inv.When_Len) & "   |   " &
                           Inv.Location (1 .. Inv.Location_Len),
                           Colors.muted);
                        W.Button
                          (C, UI_St, Controls, ID_Btn_AcceptICS,
                           (Card.x + Card.w - Acc_W - 12, Card.y + 11, Acc_W, 28),
                           Damage, Colors, Acc_L, Res);
                        if Res.activated then
                           MM.Accept_Selected_Invite (V.Model);
                           Action := Action_State_Changed;
                        end if;
                        Cur_Y := Cur_Y + 60;
                     end;
                  end if;

                  if not V.Model.Show_Source and then T.Parsed.Attachment_Count > 0
                    and then Cur_Y + 30 <= Paper_R.y + Paper_R.h - 6
                  then
                     declare
                        AX : Natural := Paper_R.x + 14;
                     begin
                        for K in 1 .. T.Parsed.Attachment_Count loop
                           declare
                              Att   : CM.Attachment_Info renames T.Parsed.Attachments (K);
                              Label : constant String :=
                                Att.Name (1 .. Att.Name_Len) & " (" & Format_Size (Att.Size_Bytes) & ")";
                              AW    : constant Natural := UI.UI_Text_Width (Label) + 22;
                           begin
                              exit when AX + AW > Paper_R.x + Paper_R.w - 14;
                              UI.Draw_Raised_Box (C, (AX, Cur_Y, AW, 26), Colors);
                              UI.Draw_UI_Text_Transparent (C, AX + 11, Cur_Y + 5, Label, Colors.text);
                              AX := AX + AW + 8;
                           end;
                        end loop;
                     end;
                  end if;
               end;

               --  Phishing Link Guard Bar
               if Guard_H > 0 then
                  declare
                     GY    : constant Natural := Paper_R.y + Paper_R.h + 6;
                     GR    : constant UI.Rect := (Pane.x, GY, Pane.w, Guard_H);
                     L_Idx : constant Positive :=
                       (if V.Model.Selected_Link in 1 .. T.Parsed.Link_Count
                        then V.Model.Selected_Link else 1);
                     L      : CM.Inspected_Link renames T.Parsed.Links (L_Idx);
                     Is_Bad : constant Boolean :=
                       L.Risk in CM.Risk_Punycode_Homograph | CM.Risk_Domain_Mismatch
                               | CM.Risk_Lookalike_Spoof | CM.Risk_Dangerous_Scheme;
                     Bg : constant UI.Color := (if Is_Bad then Crimson_Bg else Header_Tint);
                     Fg : constant UI.Color := (if Is_Bad then Crimson_Text else Cobalt_Fill);
                     Btn_Copy_W : constant Natural := W.Button_Width ("Copy URL");
                     Btn_Next_W : constant Natural :=
                       (if T.Parsed.Link_Count > 1 then W.Button_Width ("Next Link") else 0);
                     Text_Max : constant Natural :=
                       (if GR.w > Btn_Copy_W + Btn_Next_W + 34
                        then GR.w - Btn_Copy_W - Btn_Next_W - 34 else 200);
                  begin
                     UI.Draw_Sunken_Box (C, GR, Bg, Colors);
                     UI.Draw_Emphasis_Text_Transparent
                       (C, GR.x + 12, GR.y + 8,
                        "Phishing Link Guard [" & Trim_Img (L_Idx) & "/" & Trim_Img (T.Parsed.Link_Count) &
                        "] — " & CM.Risk_Label (L.Risk),
                        Fg);
                     UI.Draw_UI_Text_Transparent
                       (C, GR.x + 12, GR.y + 32,
                        UI.Fit_UI_Text
                          (L.Target (1 .. L.Target_Len) & " — " & L.Summary (1 .. L.Summary_Len),
                           Text_Max),
                        Colors.text);

                     W.Button
                       (C, UI_St, Controls, ID_Btn_CopyURL,
                        (GR.x + GR.w - Btn_Copy_W - 10, GR.y + 16, Btn_Copy_W, 28),
                        Damage, Colors, "Copy URL", Res);
                     if Res.activated then
                        MM.Copy_Selected_Link (V.Model);
                        Action := Action_State_Changed;
                     end if;

                     if T.Parsed.Link_Count > 1 then
                        W.Button
                          (C, UI_St, Controls, ID_Btn_NextLink,
                           (GR.x + GR.w - Btn_Copy_W - Btn_Next_W - 16, GR.y + 16, Btn_Next_W, 28),
                           Damage, Colors, "Next Link", Res);
                        if Res.activated then
                           V.Model.Selected_Link :=
                             (if L_Idx < T.Parsed.Link_Count then L_Idx + 1 else 1);
                           Action := Action_State_Changed;
                        end if;
                     end if;
                  end;
               end if;

               --  Quick Reply bar
               declare
                  RY      : constant Natural := Pane.y + Pane.h - Reply_H;
                  Send_W  : constant Natural := W.Button_Width ("Send");
                  Field_W : constant Natural :=
                    (if Pane.w > Send_W + 10 then Pane.w - Send_W - 10 else 160);
               begin
                  Draw_Line_Box
                    (C, Controls, ID_Reply_Field, (Pane.x, RY + 7, Field_W, 28), Colors,
                     LE.Content (V.Reply_Edit),
                     "Quick reply to " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & "...",
                     Focused => (V.Focus = Focus_Reply));
                  W.Button
                    (C, UI_St, Controls, ID_Btn_SendReply,
                     (Pane.x + Field_W + 8, RY + 7, Send_W, 28),
                     Damage, Colors, "Send", Res);
                  if Res.activated then
                     declare
                        Sent : Boolean := False;
                        Acc  : Boolean := False;
                     begin
                        MM.Send_Quick_Reply (V.Model, LE.Content (V.Reply_Edit), Sent);
                        if Sent then
                           LE.Initialize (V.Reply_Edit, "", Acc);
                           if Acc then
                              Action := Action_State_Changed;
                           end if;
                        end if;
                     end;
                  end if;
               end;
            end;
         else
            UI.Draw_Sunken_Box (C, Pane, Paper_White, Colors);
            if V.Model.Account_Count = 0 and then V.Model.Thread_Count = 0 then
               declare
                  End_Y : Natural := Pane.y + 56;
               begin
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Pane.x + 28, Pane.y + 30, "Welcome to CuBit Mail", Colors.text);
                  Draw_Wrapped_Text
                    (C, (Pane.x + 28, Pane.y + 56, (if Pane.w > 56 then Pane.w - 56 else 220), 64),
                     "No mail accounts configured yet. Connect an IMAP or JMAP mailbox, or compose a message below. Remote trackers and active scripts are blocked automatically.",
                     Colors.muted, Line_H => 22, End_Y => End_Y);
                  W.Button (C, UI_St, Controls, ID_Btn_WelcomeComp,
                            (Pane.x + 28, End_Y + 14, W.Button_Width ("Compose Message"), 30),
                            Damage, Colors, "Compose Message", Res);
                  if Res.activated then
                     V.Model.Active_Mode := MM.Mode_Compose;
                     V.Focus := Focus_Compose_To;
                     Action := Action_State_Changed;
                  end if;
               end;
            else
               UI.Draw_UI_Text_Transparent (C, Pane.x + 24, Pane.y + 24, "Select a message to read.", Colors.muted);
            end if;
         end if;
      end;

      -----------------------------------------------------------------------
      --  5. Bottom Alloy Status Line
      -----------------------------------------------------------------------
      declare
         SR   : constant UI.Rect := (Bounds.x, Bounds.y + Bounds.h - Status_H, Bounds.w, Status_H);
         Line : SL.Line;
         Right_Text : constant String :=
           (if V.Model.Account_Count = 0 then "No accounts configured"
            else "Synced " & Trim_Img (V.Model.Synced_Secs_Ago) & "s ago | " &
                 Trim_Img (MM.Total_Unread (V.Model)) & " unread");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_J, "next");
         SL.Add_Hint (Line, Chord_K, "prev");
         SL.Add_Hint (Line, Chord_E, "archive");
         SL.Add_Hint (Line, Chord_C, "compose");
         SL.Draw (C, SR, Colors, V.Model.Status_Note (1 .. V.Model.Status_Len), Line, Right_Text);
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
                  when CMD_COMPOSE  => V.Model.Active_Mode := MM.Mode_Compose; V.Focus := Focus_Compose_To; Action := Action_State_Changed;
                  when CMD_REPLY    => V.Focus := Focus_Reply;
                  when CMD_SYNC     => V.Model.Synced_Secs_Ago := 0; Action := Action_State_Changed;
                  when CMD_CLOSE    => Action := Action_Close;
                  when CMD_ARCHIVE  => MM.Archive_Selected (V.Model); Action := Action_State_Changed;
                  when CMD_DELETE   => MM.Delete_Selected (V.Model); Action := Action_State_Changed;
                  when CMD_TODO     => MM.Push_Selected_To_Notes (V.Model); Action := Action_State_Changed;
                  when CMD_CALENDAR => MM.Accept_Selected_Invite (V.Model); Action := Action_State_Changed;
                  when CMD_CONTACTS =>
                     V.Model.Active_Mode :=
                       (if V.Model.Active_Mode = MM.Mode_Contacts then MM.Mode_Mail else MM.Mode_Contacts);
                     Action := Action_State_Changed;
                  when CMD_ALERTS   => MM.Toggle_Alerts (V.Model); Action := Action_State_Changed;
                  when others       => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if K = CuBit.Keys.Escape then
         if V.Focus /= Focus_None then
            V.Focus := Focus_None;
            Handled := True;
            return;
         elsif V.Model.Active_Mode /= MM.Mode_Mail then
            V.Model.Active_Mode := MM.Mode_Mail;
            Handled := True;
            Action := Action_State_Changed;
            return;
         end if;
      end if;

      if (K = CuBit.Keys.Backspace or else K = CuBit.Keys.Delete) and then V.Focus /= Focus_None then
         case V.Focus is
            when Focus_Search =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Search_Edit, Chg);
               else LE.Delete_Forward (V.Search_Edit, Chg); end if;
               if Chg then MM.Set_Search (V.Model, LE.Content (V.Search_Edit)); end if;
            when Focus_Reply =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Reply_Edit, Chg);
               else LE.Delete_Forward (V.Reply_Edit, Chg); end if;
            when Focus_Compose_To =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Comp_To_Edit, Chg);
               else LE.Delete_Forward (V.Comp_To_Edit, Chg); end if;
            when Focus_Compose_Subj =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Comp_Subj, Chg);
               else LE.Delete_Forward (V.Comp_Subj, Chg); end if;
            when Focus_Compose_Body =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Comp_Body, Chg);
               else LE.Delete_Forward (V.Comp_Body, Chg); end if;
            when Focus_None =>
               null;
         end case;
         Handled := True;
         if Chg then Action := Action_State_Changed; end if;
         return;
      end if;

      if K = CuBit.Keys.Tab and then V.Model.Active_Mode = MM.Mode_Compose then
         V.Focus :=
           (case V.Focus is
               when Focus_Compose_To   => Focus_Compose_Subj,
               when Focus_Compose_Subj => Focus_Compose_Body,
               when others             => Focus_Compose_To);
         Handled := True;
         return;
      end if;

      if K = CuBit.Keys.Enter and then V.Focus = Focus_Reply then
         declare
            Sent : Boolean := False;
            Acc  : Boolean := False;
         begin
            MM.Send_Quick_Reply (V.Model, LE.Content (V.Reply_Edit), Sent);
            if Sent then
               LE.Initialize (V.Reply_Edit, "", Acc);
               if Acc then
                  Action := Action_State_Changed;
               end if;
            end if;
            Handled := True;
            return;
         end;
      end if;

      if V.Focus = Focus_None and then not Mods (CuBit.Keys.Ctrl) and then not Mods (CuBit.Keys.Alt) then
         if K = CuBit.Keys.J then
            MM.Step_Thread (V.Model, 1);
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.K then
            MM.Step_Thread (V.Model, -1);
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.E then
            MM.Archive_Selected (V.Model);
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.T then
            MM.Push_Selected_To_Notes (V.Model);
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.A then
            MM.Accept_Selected_Invite (V.Model);
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.C then
            V.Model.Active_Mode := MM.Mode_Compose;
            V.Focus := Focus_Compose_To;
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.Slash then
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
      Handled := False;
      if V.Focus = Focus_None then
         return;
      end if;
      case V.Focus is
         when Focus_Search =>
            LE.Insert (V.Search_Edit, [1 => Ch], Chg);
            if Chg then MM.Set_Search (V.Model, LE.Content (V.Search_Edit)); end if;
         when Focus_Reply =>
            LE.Insert (V.Reply_Edit, [1 => Ch], Chg);
         when Focus_Compose_To =>
            LE.Insert (V.Comp_To_Edit, [1 => Ch], Chg);
         when Focus_Compose_Subj =>
            LE.Insert (V.Comp_Subj, [1 => Ch], Chg);
         when Focus_Compose_Body =>
            LE.Insert (V.Comp_Body, [1 => Ch], Chg);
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
                  when CMD_COMPOSE  => V.Model.Active_Mode := MM.Mode_Compose; V.Focus := Focus_Compose_To; Host_Act := Action_State_Changed;
                  when CMD_REPLY    => V.Focus := Focus_Reply;
                  when CMD_SYNC     => V.Model.Synced_Secs_Ago := 0; Host_Act := Action_State_Changed;
                  when CMD_CLOSE    => Host_Act := Action_Close;
                  when CMD_ARCHIVE  => MM.Archive_Selected (V.Model); Host_Act := Action_State_Changed;
                  when CMD_DELETE   => MM.Delete_Selected (V.Model); Host_Act := Action_State_Changed;
                  when CMD_TODO     => MM.Push_Selected_To_Notes (V.Model); Host_Act := Action_State_Changed;
                  when CMD_CALENDAR => MM.Accept_Selected_Invite (V.Model); Host_Act := Action_State_Changed;
                  when CMD_CONTACTS =>
                     V.Model.Active_Mode :=
                       (if V.Model.Active_Mode = MM.Mode_Contacts then MM.Mode_Mail else MM.Mode_Contacts);
                     Host_Act := Action_State_Changed;
                  when CMD_ALERTS   => MM.Toggle_Alerts (V.Model); Host_Act := Action_State_Changed;
                  when others       => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if Act /= Ctl.Pointer_Press then
         return;
      end if;

      if Hit = ID_Search_Field then
         V.Focus := Focus_Search; Handled := True;
      elsif Hit = ID_Reply_Field then
         V.Focus := Focus_Reply; Handled := True;
      elsif Hit = ID_Comp_To then
         V.Focus := Focus_Compose_To; Handled := True;
      elsif Hit = ID_Comp_Subj then
         V.Focus := Focus_Compose_Subj; Handled := True;
      elsif Hit = ID_Comp_Body then
         V.Focus := Focus_Compose_Body; Handled := True;
      elsif Hit in ID_Box_Base .. ID_Box_Base + 5 then
         V.Focus := Focus_None;
         MM.Select_Mailbox (V.Model, MM.Mailbox_Kind'Val (Natural (Hit - ID_Box_Base)));
         Handled := True;
         Host_Act := Action_State_Changed;
      elsif Hit in ID_Thread_Base .. ID_Thread_Base + Ctl.Control_ID (MM.Max_Messages - 1) then
         declare
            Pos : constant Positive := Positive (Hit - ID_Thread_Base) + 1;
         begin
            if Pos <= V.Model.Visible_Count then
               V.Focus := Focus_None;
               MM.Select_Thread (V.Model, V.Model.Visible_IDs (Pos));
               Handled := True;
               Host_Act := Action_State_Changed;
            end if;
         end;
      elsif Hit in ID_Contact_Base .. ID_Contact_Base + Ctl.Control_ID (MM.Max_Contacts - 1) then
         declare
            Idx : constant Positive := Positive (Hit - ID_Contact_Base) + 1;
         begin
            if Idx <= V.Model.Contact_Count then
               V.Focus := Focus_None;
               V.Model.Selected_Contact := Idx;
               Handled := True;
               Host_Act := Action_State_Changed;
            end if;
         end;
      end if;
   end Handle_Pointer;

end Mail_View;
