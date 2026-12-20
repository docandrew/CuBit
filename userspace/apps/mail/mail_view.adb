------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of the 3-pane theme-aware CuBit.UI view for CuBit Mail &
--  Contacts (mail.app, APP-010.16). Features Account Setup modal (Local Test /
--  Fastmail / Gmail / iCloud / Custom), multi-line scrollable Compose editor,
--  scrollable thread list & message reader, clickable isolated attachment
--  previews, and Contacts CRUD.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF;
with CuBit.CVIF.Codec;
with CuBit.Mail;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Mail_Toolbar_Icons;

package body Mail_View is
   package UI    renames CuBit.UI;
   package W     renames CuBit.UI.Widgets;
   package Ctl   renames CuBit.UI.Controls;
   package Ico   renames CuBit.UI.Icons;
   package Menus renames CuBit.UI.Menus;
   package SL    renames CuBit.UI.Status_Lines;
   package TT    renames CuBit.UI.Tooltips;
   package LE    renames Field_Edits;
   package PE    renames Port_Edits;
   package MM    renames Mail_Model;
   package CM    renames CuBit.Mail;
   package CV    renames CuBit.CVIF;
   package CVC   renames CuBit.CVIF.Codec;
   use type Ctl.Pointer_Action;
   use type CV.Color, CVC.Decode_Status;
   use type MM.Mailbox_Kind, MM.View_Mode, MM.Email_Count, MM.Visible_Count_Type,
            MM.Account_Count_Type, MM.Contact_Count_Type, MM.Link_Count_Type;
   use type CM.Security_Verdict, CM.Link_Risk, CM.Auth_Status;

   --  Control IDs (strictly unique across the entire frame)
   ID_Btn_Compose     : constant Ctl.Control_ID := 101;
   ID_Btn_Reply       : constant Ctl.Control_ID := 102;
   ID_Btn_ReplyAll    : constant Ctl.Control_ID := 114;
   ID_Btn_Forward     : constant Ctl.Control_ID := 109;
   ID_Btn_Archive     : constant Ctl.Control_ID := 103;
   ID_Btn_Delete      : constant Ctl.Control_ID := 104;
   ID_Search_Field    : constant Ctl.Control_ID := 105;
   ID_Btn_Alerts      : constant Ctl.Control_ID := 106;
   ID_Btn_Contacts    : constant Ctl.Control_ID := 107;
   ID_Btn_Sync        : constant Ctl.Control_ID := 108;
   ID_Btn_WelcomeAcc  : constant Ctl.Control_ID := 110;
   ID_Btn_AddAccount  : constant Ctl.Control_ID := 111;
   ID_Btn_NewContact  : constant Ctl.Control_ID := 112;
   ID_Btn_DelContact  : constant Ctl.Control_ID := 113;

   ID_Box_Base        : constant Ctl.Control_ID := 200; -- 200 .. 206
   ID_Acc_Row_Base    : constant Ctl.Control_ID := 220; -- 220 .. 223
   ID_Thread_Base     : constant Ctl.Control_ID := 300; -- 300 .. 347
   ID_List_Scroll     : constant Ctl.Control_ID := 360;
   ID_Reader_Scroll   : constant Ctl.Control_ID := 361;
   ID_Links_Scroll    : constant Ctl.Control_ID := 362;
   ID_Contact_Base    : constant Ctl.Control_ID := 400; -- 400 .. 423

   ID_Btn_MsgReply    : constant Ctl.Control_ID := 498;
   ID_Btn_MsgReplyAll : constant Ctl.Control_ID := 499;
   ID_Btn_MsgForward  : constant Ctl.Control_ID := 500;
   ID_Btn_Todo        : constant Ctl.Control_ID := 501;
   ID_Btn_Calendar    : constant Ctl.Control_ID := 502;
   ID_Btn_AuthDetails : constant Ctl.Control_ID := 503;
   ID_Btn_Quarant     : constant Ctl.Control_ID := 504;
   ID_Btn_AcceptICS   : constant Ctl.Control_ID := 505;
   ID_Btn_CopyURL     : constant Ctl.Control_ID := 506;
   ID_Btn_MsgDelete   : constant Ctl.Control_ID := 507;
   ID_Tab_Base        : constant Ctl.Control_ID := 508; -- 508 .. 509 (Message, Details)
   ID_Btn_Star        : constant Ctl.Control_ID := 510;
   ID_Attach_Base     : constant Ctl.Control_ID := 520; -- 520 .. 527
   ID_Link_Row_Base   : constant Ctl.Control_ID := 540; -- 540 .. 551

   ID_Comp_To         : constant Ctl.Control_ID := 601;
   ID_Comp_Subj       : constant Ctl.Control_ID := 602;
   ID_Comp_Body       : constant Ctl.Control_ID := 603;
   ID_Btn_CompSend    : constant Ctl.Control_ID := 604;
   ID_Btn_CompCanc    : constant Ctl.Control_ID := 605;
   ID_Btn_CompToCtc   : constant Ctl.Control_ID := 606;
   ID_Btn_CompDraft   : constant Ctl.Control_ID := 607;
   ID_Comp_Scroll     : constant Ctl.Control_ID := 608;

   --  Modal control IDs (isolated frame space when modal is active)
   ID_Modal_Backdrop  : constant Ctl.Control_ID := 800;
   ID_Preset_Base     : constant Ctl.Control_ID := 810; -- 810 .. 814
   ID_Acc_Name        : constant Ctl.Control_ID := 820;
   ID_Acc_Addr        : constant Ctl.Control_ID := 821;
   ID_Acc_User        : constant Ctl.Control_ID := 822;
   ID_Acc_IMAP        : constant Ctl.Control_ID := 823;
   ID_Acc_IPort       : constant Ctl.Control_ID := 824;
   ID_Acc_SMTP        : constant Ctl.Control_ID := 825;
   ID_Acc_SPort       : constant Ctl.Control_ID := 826;
   ID_Acc_Pass        : constant Ctl.Control_ID := 827;
   ID_Btn_Acc_Save    : constant Ctl.Control_ID := 828;
   ID_Btn_Acc_Remove  : constant Ctl.Control_ID := 829;
   ID_Btn_Acc_Cancel  : constant Ctl.Control_ID := 830;

   ID_Ctc_Name        : constant Ctl.Control_ID := 840;
   ID_Ctc_Email       : constant Ctl.Control_ID := 841;
   ID_Ctc_Org         : constant Ctl.Control_ID := 842;
   ID_Ctc_Note        : constant Ctl.Control_ID := 843;
   ID_Btn_Ctc_VIP     : constant Ctl.Control_ID := 844;
   ID_Btn_Ctc_Save    : constant Ctl.Control_ID := 845;
   ID_Btn_Ctc_Cancel  : constant Ctl.Control_ID := 846;

   ID_Btn_Prev_Close  : constant Ctl.Control_ID := 860;

   ID_MENU_BASE       : constant Menus.ID_Base  := 700;

   MENU_HEIGHT      : constant Positive := CuBit.UI_Metrics.Menu_Bar_Height;
   CMD_COMPOSE      : constant Natural := 1;
   CMD_REPLY        : constant Natural := 2;
   CMD_REPLY_ALL    : constant Natural := 6;
   CMD_FORWARD      : constant Natural := 7;
   CMD_SYNC         : constant Natural := 3;
   CMD_ACCOUNTS     : constant Natural := 4;
   CMD_CLOSE        : constant Natural := 5;
   CMD_ARCHIVE      : constant Natural := 10;
   CMD_DELETE       : constant Natural := 11;
   CMD_STAR         : constant Natural := 12;
   CMD_TODO         : constant Natural := 13;
   CMD_CALENDAR     : constant Natural := 14;
   CMD_CONTACTS     : constant Natural := 20;
   CMD_ALERTS       : constant Natural := 21;

   M_MAIL_TXT       : aliased constant String := "Mail";
   M_MSG_TXT        : aliased constant String := "Message";
   M_VIEW_TXT       : aliased constant String := "View";
   MI_COMP_TXT      : aliased constant String := "Compose";
   MI_REP_TXT       : aliased constant String := "Reply";
   MI_REPALL_TXT    : aliased constant String := "Reply All";
   MI_FWD_TXT       : aliased constant String := "Forward";
   MI_SYNC_TXT      : aliased constant String := "Sync Mail";
   MI_ACC_TXT       : aliased constant String := "Accounts...";
   MI_CLOSE_TXT     : aliased constant String := "Close";
   MI_ARCH_TXT      : aliased constant String := "Archive";
   MI_DEL_TXT       : aliased constant String := "Delete";
   MI_STAR_TXT      : aliased constant String := "Toggle VIP Star";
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
      Mdl.Item_Count := 14;
      Mdl.Items (1)  := (Parent => 1, Caption => MI_COMP_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.C), Mnemonic => 'C', Command => CMD_COMPOSE, others => <>);
      Mdl.Items (2)  := (Parent => 1, Caption => MI_SYNC_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.F5), Mnemonic => 'S', Command => CMD_SYNC, Separator => True, others => <>);
      Mdl.Items (3)  := (Parent => 1, Caption => MI_ACC_TXT'Access, Mnemonic => 'A', Command => CMD_ACCOUNTS, Separator => True, others => <>);
      Mdl.Items (4)  := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5)  := (Parent => 2, Caption => MI_REP_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.R), Mnemonic => 'R', Command => CMD_REPLY, others => <>);
      Mdl.Items (6)  := (Parent => 2, Caption => MI_REPALL_TXT'Access, Mnemonic => 'l', Command => CMD_REPLY_ALL, others => <>);
      Mdl.Items (7)  := (Parent => 2, Caption => MI_FWD_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.F), Mnemonic => 'F', Command => CMD_FORWARD, Separator => True, others => <>);
      Mdl.Items (8)  := (Parent => 2, Caption => MI_ARCH_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.E), Mnemonic => 'A', Command => CMD_ARCHIVE, others => <>);
      Mdl.Items (9)  := (Parent => 2, Caption => MI_DEL_TXT'Access, Mnemonic => 'D', Command => CMD_DELETE, others => <>);
      Mdl.Items (10) := (Parent => 2, Caption => MI_STAR_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.S), Mnemonic => 'V', Command => CMD_STAR, Separator => True, others => <>);
      Mdl.Items (11) := (Parent => 2, Caption => MI_TODO_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.T), Mnemonic => 'T', Command => CMD_TODO, others => <>);
      Mdl.Items (12) := (Parent => 2, Caption => MI_CAL_TXT'Access, Hint => CuBit.Keys."+" (CuBit.Keys.A), Mnemonic => 'C', Command => CMD_CALENDAR, others => <>);
      Mdl.Items (13) := (Parent => 3, Caption => MI_CTC_TXT'Access, Mnemonic => 'C', Command => CMD_CONTACTS, Checked => V.Model.Active_Mode = MM.Mode_Contacts, others => <>);
      Mdl.Items (14) := (Parent => 3, Caption => MI_ALT_TXT'Access, Mnemonic => 'A', Command => CMD_ALERTS, Checked => V.Model.Alerts_Enabled, others => <>);
      return Mdl;
   end Build_Menu_Model;

   Chord_C        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.C);
   Chord_R        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.R);
   Chord_Shift_R  : constant CuBit.Keys.Chord := CuBit.Keys."+" (CuBit.Keys.Shift, CuBit.Keys.R);
   Chord_F        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.F);
   Chord_E        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.E);
   Chord_S        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.S);
   Chord_T        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.T);
   Chord_A        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.A);
   Chord_F5       : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.F5);
   Chord_J        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.J);
   Chord_K        : constant CuBit.Keys.Chord := (Modifiers => CuBit.Keys.No_Modifiers, Pressed => CuBit.Keys.K);

   Tab_Msg_Lbl    : aliased constant String := "Message";
   Tab_Det_Lbl    : aliased constant String := "Details";
   Reader_Tabs    : constant W.Tab_Title_List := [Tab_Msg_Lbl'Access, Tab_Det_Lbl'Access];

   --  Display Trash right below Archive and keep Quarantine clearly at bottom for threats
   Sidebar_Boxes  : constant array (1 .. 7) of MM.Mailbox_Kind :=
     [MM.Box_Inbox,
      MM.Box_VIP,
      MM.Box_Sent,
      MM.Box_Drafts,
      MM.Box_Archive,
      MM.Box_Trash,
      MM.Box_Quarantine];

   function Auth_Label (A : CM.Auth_Status) return String is
     (case A is
         when CM.Auth_Pass => "PASS",
         when CM.Auth_Fail => "FAIL",
         when CM.Auth_None => "None");

   ---------------------------------------------------------------------------
   --  CVIF v1 full-color vector icons (toolbar pack + matching message actions)
   ---------------------------------------------------------------------------
   Icon_Ink : constant CV.Color := 16#172841#;

   function U (Units : Integer) return CV.Coord is (CV.Coord (Units * CV.Unit_Scale));
   function Pt (X, Y : Integer) return CV.Point is ((X => U (X), Y => U (Y)));

   type Point_List is array (Positive range <>) of CV.Point;

   function Poly_Cmd
     (Pts  : Point_List;
      C0   : CV.Color;
      C1   : CV.Color := 0;
      Axis : CV.Gradient_Axis := CV.Solid;
      Sil  : Natural := 0) return CV.Command
   is
      Cmd : CV.Command :=
        (Kind => CV.Shape_Polygon, Count => Pts'Length,
         C0 => C0, C1 => (if C1 = 0 then C0 else C1), Axis => Axis,
         Silhouette => CV.Stroke_Width (Sil * CV.Unit_Scale), others => <>);
   begin
      for I in Pts'Range loop
         Cmd.Verts (I - Pts'First + 1) := Pts (I);
      end loop;
      return Cmd;
   end Poly_Cmd;

   function Line_Cmd
     (Pts     : Point_List;
      W_Units : Positive := 4;
      C0      : CV.Color := Icon_Ink) return CV.Command
   is
      Cmd : CV.Command :=
        (Kind => CV.Shape_Polyline, Count => Pts'Length,
         Width => CV.Stroke_Width (W_Units * CV.Unit_Scale),
         C0 => C0, C1 => C0, others => <>);
   begin
      for I in Pts'Range loop
         Cmd.Verts (I - Pts'First + 1) := Pts (I);
      end loop;
      return Cmd;
   end Line_Cmd;

   function RRect_Cmd
     (X, Y, W, H : Integer;
      C0   : CV.Color;
      C1   : CV.Color := 0;
      Axis : CV.Gradient_Axis := CV.Solid;
      R    : Natural := 2;
      Sil  : Natural := 0) return CV.Command
   is
     (Kind => CV.Shape_RRect, X => U (X), Y => U (Y), W => U (W), H => U (H),
      Radius => CV.Radius_Value (R * CV.Unit_Scale),
      C0 => C0, C1 => (if C1 = 0 then C0 else C1), Axis => Axis,
      Silhouette => CV.Stroke_Width (Sil * CV.Unit_Scale), others => <>);

   function Circle_Cmd
     (CX, CY : Integer;
      R  : Natural;
      C0 : CV.Color) return CV.Command
   is
     (Kind => CV.Shape_Circle, X => U (CX), Y => U (CY),
      Radius => CV.Radius_Value (R * CV.Unit_Scale), C0 => C0, C1 => C0, others => <>);

   procedure Init_Mail_Icons (V : in out View_State) is
      Pack   : CVC.Pack_View;
      Status : CVC.Decode_Status := CVC.OK;

      procedure Load_Pack_Icon (Obj : out Ico.Icon_Object; Name : String) is
         Found : Boolean := False;
         St    : CVC.Decode_Status := CVC.OK;
      begin
         Ico.Clear (Obj);
         if Status = CVC.OK then
            Ico.Load_From_Pack_Name (Obj, Mail_Toolbar_Icons.Pack, Pack, Name, Found, St);
            if not Found or else St /= CVC.OK then
               Ico.Clear (Obj);
            end if;
         end if;
      end Load_Pack_Icon;

      Star_Pts : constant Point_List :=
        [Pt (24, 5), Pt (29, 17), Pt (42, 18), Pt (32, 27), Pt (35, 41),
         Pt (24, 33), Pt (13, 41), Pt (16, 27), Pt (6, 18), Pt (19, 17)];
      Shield_Pts : constant Point_List :=
        [Pt (24, 5), Pt (40, 11), Pt (38, 28), Pt (24, 43), Pt (10, 28), Pt (8, 11)];
   begin
      CVC.Inspect_Pack (Mail_Toolbar_Icons.Pack, Pack, Status);
      Load_Pack_Icon (V.Ico_Compose,    "compose");
      Load_Pack_Icon (V.Ico_Reply,      "reply");
      Load_Pack_Icon (V.Ico_Reply_All,  "reply-all");
      Load_Pack_Icon (V.Ico_Forward,    "forward");
      Load_Pack_Icon (V.Ico_Archive,    "archive");
      Load_Pack_Icon (V.Ico_Delete,     "delete");
      Load_Pack_Icon (V.Ico_Alerts,     "alerts");
      Load_Pack_Icon (V.Ico_Alerts_Off, "alerts-off");
      Load_Pack_Icon (V.Ico_Contacts,   "contacts");
      Load_Pack_Icon (V.Ico_Sync,       "sync");

      --  Full-color message-only icons styled to match the Mail CVIF pack
      Ico.Load_Commands
        (V.Ico_Star_Off,
         [Poly_Cmd (Star_Pts, C0 => 16#E9EEF4#, C1 => 16#B8C4D4#, Axis => CV.Vertical, Sil => 4)],
         Ink => Icon_Ink, Tintable => False);

      Ico.Load_Commands
        (V.Ico_Star_On,
         [Poly_Cmd (Star_Pts, C0 => 16#FFE95C#, C1 => 16#F59E0B#, Axis => CV.Vertical, Sil => 4),
          Line_Cmd ([Pt (24, 11), Pt (27, 18)], 2, 16#FFFBE0#)],
         Ink => Icon_Ink, Tintable => False);

      Ico.Load_Commands
        (V.Ico_Todo,
         [RRect_Cmd (7, 7, 34, 34, C0 => 16#4ADE80#, C1 => 16#15803D#, Axis => CV.Vertical, R => 6, Sil => 4),
          Line_Cmd ([Pt (14, 24), Pt (21, 32), Pt (34, 16)], 5, 16#FFFFFF#)],
         Ink => Icon_Ink, Tintable => False);

      Ico.Load_Commands
        (V.Ico_Calendar,
         [RRect_Cmd (7, 10, 34, 32, C0 => 16#FFFFFF#, C1 => 16#E2ECF5#, Axis => CV.Vertical, R => 4, Sil => 4),
          RRect_Cmd (7, 10, 34, 10, C0 => 16#FF6B6B#, C1 => 16#DC2626#, Axis => CV.Vertical, R => 3),
          RRect_Cmd (14, 5, 4, 8, C0 => 16#64748B#, R => 2, Sil => 2),
          RRect_Cmd (30, 5, 4, 8, C0 => 16#64748B#, R => 2, Sil => 2),
          RRect_Cmd (13, 25, 7, 6, C0 => 16#3B82F6#, R => 1),
          RRect_Cmd (26, 25, 7, 6, C0 => 16#94A3B8#, R => 1),
          RRect_Cmd (13, 33, 7, 5, C0 => 16#94A3B8#, R => 1),
          RRect_Cmd (26, 33, 7, 5, C0 => 16#94A3B8#, R => 1)],
         Ink => Icon_Ink, Tintable => False);

      Ico.Load_Commands
        (V.Ico_Quarantine,
         [Poly_Cmd (Shield_Pts, C0 => 16#FF6B5A#, C1 => 16#C81E1E#, Axis => CV.Vertical, Sil => 4),
          Line_Cmd ([Pt (24, 14), Pt (24, 26)], 5, 16#FFFFFF#),
          Circle_Cmd (24, 33, 3, 16#FFFFFF#)],
         Ink => Icon_Ink, Tintable => False);
   end Init_Mail_Icons;

   function Control_Offset (Hit, Base : Ctl.Control_ID) return Natural is
     (Natural (Hit - Base));

   function Short_Risk_Label (Risk : CM.Link_Risk) return String is
     (case Risk is
         when CM.Risk_Safe_Match        => "Matches",
         when CM.Risk_External          => "External",
         when CM.Risk_Insecure_HTTP     => "HTTP",
         when CM.Risk_Punycode_Homograph => "Punycode!",
         when CM.Risk_Domain_Mismatch   => "Mismatch!",
         when CM.Risk_Lookalike_Spoof   => "Spoof!",
         when CM.Risk_Dangerous_Scheme  => "Blocked!");

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   function Format_Size (Bytes : Natural) return String is
   begin
      if Bytes >= 1024 then
         return Trim_Img (Bytes / 1024) & " KB";
      else
         return Trim_Img (Bytes) & " B";
      end if;
   end Format_Size;

   function Parse_Port (S : String; Fallback : MM.Port_Number) return MM.Port_Number is
      Acc : Natural := 0;
   begin
      if S'Length = 0 then
         return Fallback;
      end if;
      for C of S loop
         if C in '0' .. '9' and then Acc < 10_000 then
            Acc := Acc * 10 + (Character'Pos (C) - Character'Pos ('0'));
         end if;
      end loop;
      return (if Acc in 1 .. 65535 then MM.Port_Number (Acc) else Fallback);
   end Parse_Port;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   function Mask_Password (S : String) return String is
      Out_S : constant String (1 .. S'Length) := [others => '*'];
   begin
      return Out_S;
   end Mask_Password;

   procedure Draw_Line_Box
     (C           : UI.Canvas;
      Map         : in out Ctl.Control_Map;
      ID          : Ctl.Control_ID;
      R           : UI.Rect;
      Colors      : UI.Theme;
      Text        : String;
      Placeholder : String;
      Focused     : Boolean;
      Masked      : Boolean := False)
   is
      Max_W  : constant Natural := (if R.w > 16 then R.w - 16 else 40);
      Shown  : constant String :=
        (if Text'Length = 0 then Placeholder
         elsif Masked then Mask_Password (Text)
         else Text);
      Col    : constant UI.Color := (if Text'Length > 0 then Colors.text else Colors.muted);
      Text_Y : constant Natural :=
        (if R.h > UI.UI_Text_Height then R.y + (R.h - UI.UI_Text_Height) / 2 else R.y + 4);
   begin
      UI.Draw_Sunken_Box (C, R, Colors.field, Colors);
      if Focused then
         UI.Stroke_Rect (C, R, Colors.accent, Colors.accent);
      end if;
      Ctl.Add_Surface (Map, ID, R);
      UI.Draw_UI_Text_Transparent (C, R.x + 8, Text_Y, UI.Fit_UI_Text (Shown, Max_W), Col);
      if Focused then
         declare
            Vis : constant String :=
              (if Text'Length = 0 then ""
               elsif Masked then UI.Fit_UI_Text (Mask_Password (Text), Max_W)
               else UI.Fit_UI_Text (Text, Max_W));
            CX  : constant Natural :=
              (if Text'Length = 0 then R.x + 6
               else R.x + 8 + UI.UI_Text_Width (Vis));
         begin
            if CX + 2 < R.x + R.w then
               UI.Fill_Rect (C, (CX, R.y + 5, 2, (if R.h > 10 then R.h - 10 else 14)), Colors.accent);
            end if;
         end;
      end if;
   end Draw_Line_Box;

   --  Measure and/or draw word-wrapped text with vertical scroll offset (px).
   procedure Draw_Wrapped_Scrolled
     (C        : UI.Canvas;
      Area     : UI.Rect;
      Text     : String;
      Fg       : UI.Color;
      Scroll_Y : Natural := 0;
      Line_H   : Positive := 20;
      Mono     : Boolean := False;
      Total_H  : out Natural;
      End_Y    : out Natural;
      Draw     : Boolean := True;
      Caret_At : Integer := -1;
      Caret_Col : UI.Color := 0)
   is
      Virt_Y : Natural := 0;
      Pos    : Natural := Text'First;
      Max_Y  : constant Natural := Area.y + Area.h;
      Drew_Caret : Boolean := False;

      procedure Maybe_Draw_Caret (Screen_Y : Natural; Prefix : String) is
         CX : constant Natural :=
           Area.x + (if Prefix'Length = 0 then 0
                     elsif Mono then UI.Code_Text_Width (Prefix)
                     else UI.UI_Text_Width (Prefix));
      begin
         if Draw and then not Drew_Caret
           and then Screen_Y >= Area.y and then Screen_Y + Line_H <= Max_Y
           and then CX + 2 <= Area.x + Area.w
         then
            UI.Fill_Rect (C, (CX, Screen_Y + 2, 2, (if Line_H > 4 then Line_H - 4 else Line_H)), Caret_Col);
            Drew_Caret := True;
         end if;
      end Maybe_Draw_Caret;
   begin
      Total_H := 0;
      End_Y := Area.y;

      if Text'Length = 0 then
         if Caret_At = 0 then
            Maybe_Draw_Caret (Area.y, "");
         end if;
         Total_H := Line_H;
         End_Y := Area.y + Line_H;
         return;
      end if;

      while Pos <= Text'Last loop
         if Text (Pos) = ASCII.LF then
            if Caret_At >= 0 and then Pos - Text'First = Caret_At and then Virt_Y >= Scroll_Y then
               Maybe_Draw_Caret (Area.y + Virt_Y - Scroll_Y, "");
            end if;
            Virt_Y := Virt_Y + Line_H;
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
                  while Seg_Start <= Seg_End loop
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

                        if Virt_Y >= Scroll_Y then
                           declare
                              SY : constant Natural := Area.y + Virt_Y - Scroll_Y;
                           begin
                              if SY + Line_H <= Max_Y then
                                 if Draw then
                                    if Mono then
                                       UI.Draw_Code_Text_Transparent
                                         (C, Area.x, SY, Text (Seg_Start .. Best_End), Fg);
                                    else
                                       UI.Draw_UI_Text_Transparent
                                         (C, Area.x, SY, Text (Seg_Start .. Best_End), Fg);
                                    end if;
                                 end if;
                                 if Caret_At >= 0 then
                                    declare
                                       C_Idx : constant Natural := Text'First + Caret_At;
                                    begin
                                       if C_Idx >= Seg_Start and then C_Idx <= Best_End + 1 then
                                          Maybe_Draw_Caret
                                            (SY,
                                             (if C_Idx > Seg_Start then Text (Seg_Start .. C_Idx - 1) else ""));
                                       end if;
                                    end;
                                 end if;
                                 End_Y := SY + Line_H;
                              end if;
                           end;
                        end if;

                        Virt_Y := Virt_Y + Line_H;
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

      if Caret_At = Text'Length and then not Drew_Caret then
         declare
            Tail_Y : constant Natural :=
              (if Text (Text'Last) = ASCII.LF then Virt_Y else (if Virt_Y >= Line_H then Virt_Y - Line_H else 0));
         begin
            if Tail_Y >= Scroll_Y then
               Maybe_Draw_Caret (Area.y + Tail_Y - Scroll_Y, "");
            end if;
         end;
      end if;

      Total_H := Natural'Max (Line_H, Virt_Y);
   end Draw_Wrapped_Scrolled;

   procedure Clear_Compose_Body (V : in out View_State) is
   begin
      V.Comp_Body_Buf := [others => ' '];
      V.Comp_Body_Len := 0;
      V.Comp_Body_Cursor := 0;
      V.Comp_Body_Scroll := 0;
   end Clear_Compose_Body;

   procedure Set_Compose_Body (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Comp_Body_Buf'Length);
   begin
      V.Comp_Body_Buf := [others => ' '];
      if N > 0 then
         V.Comp_Body_Buf (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
      V.Comp_Body_Len := N;
      V.Comp_Body_Cursor := 0;
      V.Comp_Body_Scroll := 0;
   end Set_Compose_Body;

   procedure Insert_Compose_Char (V : in out View_State; Ch : Character; Changed : out Boolean) is
   begin
      Changed := False;
      if V.Comp_Body_Len = V.Comp_Body_Buf'Length then
         return;
      end if;
      declare
         Pos : constant Natural := Natural'Min (V.Comp_Body_Cursor, V.Comp_Body_Len);
      begin
         if Pos < V.Comp_Body_Len then
            for I in reverse Pos + 1 .. V.Comp_Body_Len loop
               V.Comp_Body_Buf (I + 1) := V.Comp_Body_Buf (I);
            end loop;
         end if;
         V.Comp_Body_Buf (Pos + 1) := Ch;
         V.Comp_Body_Len := V.Comp_Body_Len + 1;
         V.Comp_Body_Cursor := Pos + 1;
         Changed := True;
      end;
   end Insert_Compose_Char;

   procedure Backspace_Compose_Body (V : in out View_State; Changed : out Boolean) is
   begin
      Changed := False;
      if V.Comp_Body_Cursor = 0 or else V.Comp_Body_Len = 0 then
         return;
      end if;
      declare
         Del : constant Positive := Natural'Min (V.Comp_Body_Cursor, V.Comp_Body_Len);
      begin
         for I in Del .. V.Comp_Body_Len - 1 loop
            V.Comp_Body_Buf (I) := V.Comp_Body_Buf (I + 1);
         end loop;
         V.Comp_Body_Buf (V.Comp_Body_Len) := ' ';
         V.Comp_Body_Len := V.Comp_Body_Len - 1;
         V.Comp_Body_Cursor := Del - 1;
         Changed := True;
      end;
   end Backspace_Compose_Body;

   procedure Delete_Compose_Body (V : in out View_State; Changed : out Boolean) is
   begin
      Changed := False;
      if V.Comp_Body_Cursor >= V.Comp_Body_Len then
         return;
      end if;
      declare
         Del : constant Positive := V.Comp_Body_Cursor + 1;
      begin
         for I in Del .. V.Comp_Body_Len - 1 loop
            V.Comp_Body_Buf (I) := V.Comp_Body_Buf (I + 1);
         end loop;
         V.Comp_Body_Buf (V.Comp_Body_Len) := ' ';
         V.Comp_Body_Len := V.Comp_Body_Len - 1;
         Changed := True;
      end;
   end Delete_Compose_Body;

   procedure Apply_Account_Preset (V : in out View_State; Preset : MM.Provider_Preset) is
      IH, SH, DU, DP : String (1 .. 64);
      IL, SL_N, UL, PL : Natural := 0;
      IP, SP : MM.Port_Number := 993;
      Acc : Boolean := False;
   begin
      MM.Preset_Defaults (Preset, IH, IL, IP, SH, SL_N, SP, DU, UL, DP, PL);
      LE.Initialize (V.Acc_IMAP_Edit, IH (1 .. IL), Acc);
      PE.Initialize (V.Acc_IPort_Edit, Trim_Img (Natural (IP)), Acc);
      LE.Initialize (V.Acc_SMTP_Edit, SH (1 .. SL_N), Acc);
      PE.Initialize (V.Acc_SPort_Edit, Trim_Img (Natural (SP)), Acc);
      if UL > 0 then
         LE.Initialize (V.Acc_Addr_Edit, DU (1 .. UL), Acc);
         LE.Initialize (V.Acc_User_Edit, DU (1 .. UL), Acc);
         if LE.Content (V.Acc_Name_Edit)'Length = 0 then
            LE.Initialize (V.Acc_Name_Edit, "Doc", Acc);
         end if;
      end if;
      if PL > 0 then
         LE.Initialize (V.Acc_Pass_Edit, DP (1 .. PL), Acc);
      end if;
      pragma Unreferenced (Acc);
   end Apply_Account_Preset;

   procedure Open_Account_Modal
     (V        : in out View_State;
      Edit_Idx : MM.Account_Count_Type := MM.No_Account)
   is
      Acc : Boolean := False;
   begin
      V.Active_Modal := Modal_Account;
      V.Edit_Account_Idx :=
        (if Edit_Idx in 1 .. V.Model.Account_Count then Edit_Idx else MM.No_Account);
      if V.Edit_Account_Idx > MM.No_Account then
         declare
            A : MM.Account_Info renames V.Model.Accounts (V.Edit_Account_Idx);
         begin
            LE.Initialize (V.Acc_Name_Edit, A.Display_Name (1 .. A.Name_Len), Acc);
            LE.Initialize (V.Acc_Addr_Edit, A.Address (1 .. A.Addr_Len), Acc);
            LE.Initialize (V.Acc_User_Edit, A.Username (1 .. A.User_Len), Acc);
            LE.Initialize (V.Acc_IMAP_Edit, A.IMAP_Host (1 .. A.IMAP_Len), Acc);
            PE.Initialize (V.Acc_IPort_Edit, Trim_Img (Natural (A.IMAP_Port)), Acc);
            LE.Initialize (V.Acc_SMTP_Edit, A.SMTP_Host (1 .. A.SMTP_Len), Acc);
            PE.Initialize (V.Acc_SPort_Edit, Trim_Img (Natural (A.SMTP_Port)), Acc);
            LE.Initialize (V.Acc_Pass_Edit, A.Password (1 .. A.Pass_Len), Acc);
         end;
         V.Focus := Focus_Acc_Pass;
      else
         LE.Initialize (V.Acc_Name_Edit, "", Acc);
         LE.Initialize (V.Acc_Addr_Edit, "", Acc);
         LE.Initialize (V.Acc_User_Edit, "", Acc);
         LE.Initialize (V.Acc_Pass_Edit, "", Acc);
         Apply_Account_Preset (V, MM.Preset_Fastmail);
         V.Focus := Focus_Acc_Addr;
      end if;
      pragma Unreferenced (Acc);
   end Open_Account_Modal;

   procedure Open_Contact_Modal (V : in out View_State) is
      Acc : Boolean := False;
   begin
      V.Active_Modal := Modal_Contact;
      LE.Initialize (V.Ctc_Name_Edit, "", Acc);
      LE.Initialize (V.Ctc_Email_Edit, "", Acc);
      LE.Initialize (V.Ctc_Org_Edit, "", Acc);
      LE.Initialize (V.Ctc_Note_Edit, "", Acc);
      V.Ctc_VIP := False;
      V.Focus := Focus_Ctc_Name;
      pragma Unreferenced (Acc);
   end Open_Contact_Modal;

   procedure Open_Reply_Compose (V : in out View_State; Reply_All : Boolean := False) is
      Acc : Boolean := False;
   begin
      V.Model.Active_Mode := MM.Mode_Compose;
      if V.Model.Selected_Thread in 1 .. V.Model.Thread_Count then
         declare
            T    : MM.Thread_Item renames V.Model.Threads (V.Model.Selected_Thread);
            Subj : constant String := T.Parsed.Subject (1 .. T.Parsed.Subject_Len);
            Re_S : constant String :=
              (if Subj'Length >= 3 and then (Subj (1 .. 3) = "Re:" or else Subj (1 .. 3) = "RE:")
               then Subj else "Re: " & Subj);
            Quote_Len : constant Natural := Natural'Min (T.Parsed.Body_Len, 400);
         begin
            LE.Initialize (V.Comp_To_Edit, MM.Reply_Recipient (V.Model, Reply_All), Acc);
            LE.Initialize (V.Comp_Subj, Re_S, Acc);
            Set_Compose_Body
              (V,
               ASCII.LF & ASCII.LF & "--- On " & T.Parsed.Date_Text (1 .. T.Parsed.Date_Len) &
               ", " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & " wrote ---" & ASCII.LF &
               "> " & T.Parsed.Body_Text (1 .. Quote_Len));
         end;
         V.Focus := Focus_Compose_Body;
      else
         V.Focus := Focus_Compose_To;
      end if;
      pragma Unreferenced (Acc);
   end Open_Reply_Compose;

   procedure Open_Forward_Compose (V : in out View_State) is
      Acc : Boolean := False;
   begin
      V.Model.Active_Mode := MM.Mode_Compose;
      if V.Model.Selected_Thread in 1 .. V.Model.Thread_Count then
         declare
            T     : MM.Thread_Item renames V.Model.Threads (V.Model.Selected_Thread);
            Subj  : constant String := T.Parsed.Subject (1 .. T.Parsed.Subject_Len);
            Fwd_S : constant String :=
              (if Subj'Length >= 4 and then (Subj (1 .. 4) = "Fwd:" or else Subj (1 .. 4) = "FWD:")
               then Subj else "Fwd: " & Subj);
            Body_N : constant Natural := Natural'Min (T.Parsed.Body_Len, 1200);
         begin
            LE.Initialize (V.Comp_To_Edit, "", Acc);
            LE.Initialize (V.Comp_Subj, Fwd_S, Acc);
            Set_Compose_Body
              (V,
               ASCII.LF & ASCII.LF &
               "---------- Forwarded message ----------" & ASCII.LF &
               "From: " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) &
               " <" & T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len) & ">" & ASCII.LF &
               "Date: " & T.Parsed.Date_Text (1 .. T.Parsed.Date_Len) & ASCII.LF &
               "Subject: " & Subj & ASCII.LF & ASCII.LF &
               T.Parsed.Body_Text (1 .. Body_N));
         end;
      end if;
      V.Focus := Focus_Compose_To;
      pragma Unreferenced (Acc);
   end Open_Forward_Compose;

   procedure Commit_Account_Modal (V : in out View_State; Action : out Host_Action) is
      Slot : MM.Account_Count_Type := MM.No_Account;
      OK   : Boolean := False;
   begin
      Action := Action_None;
      MM.Add_Or_Update_Account
        (M            => V.Model,
         Edit_Idx     => V.Edit_Account_Idx,
         Display_Name => LE.Content (V.Acc_Name_Edit),
         Address      => LE.Content (V.Acc_Addr_Edit),
         Username     => LE.Content (V.Acc_User_Edit),
         IMAP_Host    => LE.Content (V.Acc_IMAP_Edit),
         IMAP_Port    => Parse_Port (PE.Content (V.Acc_IPort_Edit), 993),
         SMTP_Host    => LE.Content (V.Acc_SMTP_Edit),
         SMTP_Port    => Parse_Port (PE.Content (V.Acc_SPort_Edit), 465),
         Password     => LE.Content (V.Acc_Pass_Edit),
         Slot_Out     => Slot,
         OK           => OK);
      if OK then
         declare
            Acc : Boolean := False;
         begin
            LE.Initialize (V.Acc_Pass_Edit, "", Acc);
            pragma Unreferenced (Acc);
         end;
         V.Last_Saved_Slot := Slot;
         V.Active_Modal := Modal_None;
         V.Focus := Focus_None;
         Action := Action_Save_Account;
      end if;
   end Commit_Account_Modal;

   procedure Commit_Contact_Modal (V : in out View_State; Action : out Host_Action) is
      Added : Boolean := False;
   begin
      Action := Action_None;
      MM.Add_Contact
        (M      => V.Model,
         Name   => LE.Content (V.Ctc_Name_Edit),
         Email  => LE.Content (V.Ctc_Email_Edit),
         Org    => LE.Content (V.Ctc_Org_Edit),
         Note   => LE.Content (V.Ctc_Note_Edit),
         Is_VIP => V.Ctc_VIP,
         Added  => Added);
      if Added then
         V.Active_Modal := Modal_None;
         V.Focus := Focus_None;
         Action := Action_Save_State;
      end if;
   end Commit_Contact_Modal;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False) is
      Acc : Boolean := False;
   begin
      MM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      Init_Mail_Icons (V);
      TT.Clear (V.Tips);
      LE.Initialize (V.Search_Edit, "", Acc);
      LE.Initialize (V.Comp_To_Edit, "", Acc);
      LE.Initialize (V.Comp_Subj, "", Acc);
      Clear_Compose_Body (V);
      LE.Initialize (V.Acc_Name_Edit, "", Acc);
      LE.Initialize (V.Acc_Addr_Edit, "", Acc);
      LE.Initialize (V.Acc_User_Edit, "", Acc);
      LE.Initialize (V.Acc_IMAP_Edit, "", Acc);
      PE.Initialize (V.Acc_IPort_Edit, "993", Acc);
      LE.Initialize (V.Acc_SMTP_Edit, "", Acc);
      PE.Initialize (V.Acc_SPort_Edit, "465", Acc);
      LE.Initialize (V.Acc_Pass_Edit, "", Acc);
      LE.Initialize (V.Ctc_Name_Edit, "", Acc);
      LE.Initialize (V.Ctc_Email_Edit, "", Acc);
      LE.Initialize (V.Ctc_Org_Edit, "", Acc);
      LE.Initialize (V.Ctc_Note_Edit, "", Acc);
      pragma Unreferenced (Acc);
      V.Active_Modal := Modal_None;
      V.List_Scroll := 0;
      V.Reader_Scroll := 0;
      V.Links_Scroll := 0;
      V.Last_Thread_ID := MM.No_Email;
      V.Focus := Focus_None;
   end Initialize;

   ---------------------------------------------------------------------------
   --  Modal Rendering (dynamically sized, centered, keyboard navigable)
   ---------------------------------------------------------------------------
   procedure Render_Account_Modal
     (V        : in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      Bounds   : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Action   : out Host_Action)
   is
      MW : constant Natural := Natural'Min (580, UI.Sub_Clamp (Bounds.w, 40));
      MH : constant Natural := Natural'Min (452, UI.Sub_Clamp (Bounds.h, 40));
      MX : constant Natural := Bounds.x + (Bounds.w - MW) / 2;
      MY : constant Natural := Bounds.y + (Bounds.h - MH) / 2;
      MR : constant UI.Rect := (MX, MY, MW, MH);
      Y  : Natural := MY + 14;
      Res : UI.Widget_Result;
      Label_W : constant Natural := 118;
      Field_X : constant Natural := MX + 16 + Label_W;
      Field_W : constant Natural := UI.Sub_Clamp (MW, Label_W + 32);
      Port_W  : constant Natural := 68;
      Host_W  : constant Natural := UI.Sub_Clamp (Field_W, Port_W + 10);
   begin
      Action := Action_None;
      Ctl.Clear (Controls);
      Ctl.Add_Surface (Controls, ID_Modal_Backdrop, Bounds);

      UI.Draw_Raised_Box (C, MR, Colors);
      UI.Fill_Rect (C, (MR.x + 2, MR.y + 2, UI.Sub_Clamp (MR.w, 4), 34), Colors.face);
      UI.Draw_Emphasis_Text_Transparent
        (C, MR.x + 16, MR.y + 10,
         (if V.Edit_Account_Idx > 0 then "Edit Mail Account (IMAPS / SMTPS)"
          else "Add Mail Account (IMAPS / SMTPS)"),
         Colors.text);
      UI.Fill_Rect (C, (MR.x + 2, MR.y + 36, UI.Sub_Clamp (MR.w, 4), 1), Colors.edge);
      Y := MR.y + 46;

      --  Quick Provider Presets row
      declare
         PX : Natural := MR.x + 16;
      begin
         UI.Draw_UI_Text_Transparent (C, PX, Y + 6, "Preset:", Colors.muted);
         PX := PX + 56;
         for P in MM.Provider_Preset loop
            declare
               Lbl : constant String := MM.Provider_Label (P);
               PW  : constant Natural := W.Button_Width (Lbl);
               PID : constant Ctl.Control_ID := ID_Preset_Base + Ctl.Control_ID (MM.Provider_Preset'Pos (P));
            begin
               exit when PX + PW > MR.x + MR.w - 14;
               W.Button (C, UI_St, Controls, PID, (PX, Y, PW, 26), Damage, Colors, Lbl, Res);
               if Res.activated then
                  Apply_Account_Preset (V, P);
               end if;
               PX := PX + PW + 6;
            end;
         end loop;
      end;
      Y := Y + 36;

      --  Form fields
      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Display Name:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Acc_Name, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Acc_Name_Edit), "Your Name", V.Focus = Focus_Acc_Name);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Email Address:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Acc_Addr, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Acc_Addr_Edit), "you@fastmail.com", V.Focus = Focus_Acc_Addr);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Username:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Acc_User, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Acc_User_Edit), "(defaults to email address)", V.Focus = Focus_Acc_User);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "IMAP Server:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Acc_IMAP, (Field_X, Y, Host_W, 28), Colors,
                     LE.Content (V.Acc_IMAP_Edit), "imap.fastmail.com", V.Focus = Focus_Acc_IMAP_Host);
      Draw_Line_Box (C, Controls, ID_Acc_IPort, (Field_X + Host_W + 10, Y, Port_W, 28), Colors,
                     PE.Content (V.Acc_IPort_Edit), "993", V.Focus = Focus_Acc_IMAP_Port);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "SMTP Server:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Acc_SMTP, (Field_X, Y, Host_W, 28), Colors,
                     LE.Content (V.Acc_SMTP_Edit), "smtp.fastmail.com", V.Focus = Focus_Acc_SMTP_Host);
      Draw_Line_Box (C, Controls, ID_Acc_SPort, (Field_X + Host_W + 10, Y, Port_W, 28), Colors,
                     PE.Content (V.Acc_SPort_Edit), "465", V.Focus = Focus_Acc_SMTP_Port);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "App Password:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Acc_Pass, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Acc_Pass_Edit), "App password (stored in secrets.svc)",
                     V.Focus = Focus_Acc_Pass, Masked => True);
      Y := Y + 36;

      --  Helpful TLS + App Password guidance
      declare
         Dummy_H, Dummy_E : Natural := 0;
      begin
         Draw_Wrapped_Scrolled
           (C, (MR.x + 16, Y, UI.Sub_Clamp (MR.w, 32), 56),
            "All connections use implicit TLS (SPARKTLS via tls.svc). Fastmail, Gmail, and iCloud require an App Password. Use Local Test with tools/mail-test-server.py to test locally first.",
            Colors.muted, Line_H => 18, Total_H => Dummy_H, End_Y => Dummy_E);
         pragma Unreferenced (Dummy_H, Dummy_E);
      end;

      --  Bottom buttons
      declare
         BY      : constant Natural := MR.y + UI.Sub_Clamp (MR.h, 42);
         Save_W  : constant Natural := W.Button_Width ("Save & Sync");
         Canc_W  : constant Natural := W.Button_Width ("Cancel");
         Rem_W   : constant Natural := W.Button_Width ("Remove");
      begin
         UI.Fill_Rect (C, (MR.x + 2, BY - 10, UI.Sub_Clamp (MR.w, 4), 1), Colors.edge);

         if V.Edit_Account_Idx > 0 then
            W.Button (C, UI_St, Controls, ID_Btn_Acc_Remove, (MR.x + 16, BY, Rem_W, 28),
                      Damage, Colors, "Remove", Res);
            if Res.activated then
               MM.Remove_Account (V.Model, V.Edit_Account_Idx);
               V.Active_Modal := Modal_None;
               V.Focus := Focus_None;
               Action := Action_Save_State;
            end if;
         end if;

         W.Button (C, UI_St, Controls, ID_Btn_Acc_Cancel,
                   (MR.x + MR.w - Canc_W - Save_W - 24, BY, Canc_W, 28),
                   Damage, Colors, "Cancel", Res);
         if Res.activated then
            V.Active_Modal := Modal_None;
            V.Focus := Focus_None;
         end if;

         W.Button (C, UI_St, Controls, ID_Btn_Acc_Save,
                   (MR.x + MR.w - Save_W - 16, BY, Save_W, 28),
                   Damage, Colors, "Save & Sync", Res);
         if Res.activated then
            Commit_Account_Modal (V, Action);
         end if;
      end;
   end Render_Account_Modal;

   procedure Render_Contact_Modal
     (V        : in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      Bounds   : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Action   : out Host_Action)
   is
      MW : constant Natural := Natural'Min (460, UI.Sub_Clamp (Bounds.w, 40));
      MH : constant Natural := Natural'Min (296, UI.Sub_Clamp (Bounds.h, 40));
      MX : constant Natural := Bounds.x + (Bounds.w - MW) / 2;
      MY : constant Natural := Bounds.y + (Bounds.h - MH) / 2;
      MR : constant UI.Rect := (MX, MY, MW, MH);
      Y  : Natural := MY + 48;
      Label_W : constant Natural := 84;
      Field_X : constant Natural := MX + 16 + Label_W;
      Field_W : constant Natural := UI.Sub_Clamp (MW, Label_W + 32);
      Res : UI.Widget_Result;
   begin
      Action := Action_None;
      Ctl.Clear (Controls);
      Ctl.Add_Surface (Controls, ID_Modal_Backdrop, Bounds);

      UI.Draw_Raised_Box (C, MR, Colors);
      UI.Fill_Rect (C, (MR.x + 2, MR.y + 2, UI.Sub_Clamp (MR.w, 4), 34), Colors.face);
      UI.Draw_Emphasis_Text_Transparent (C, MR.x + 16, MR.y + 10, "New vCard 4.0 Contact", Colors.text);
      UI.Fill_Rect (C, (MR.x + 2, MR.y + 36, UI.Sub_Clamp (MR.w, 4), 1), Colors.edge);

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Full Name:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Ctc_Name, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Ctc_Name_Edit), "Ada Lovelace", V.Focus = Focus_Ctc_Name);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Email:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Ctc_Email, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Ctc_Email_Edit), "ada@cubit-os.com", V.Focus = Focus_Ctc_Email);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Org:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Ctc_Org, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Ctc_Org_Edit), "Organization (optional)", V.Focus = Focus_Ctc_Org);
      Y := Y + 34;

      UI.Draw_UI_Text_Transparent (C, MR.x + 16, Y + 6, "Note:", Colors.muted);
      Draw_Line_Box (C, Controls, ID_Ctc_Note, (Field_X, Y, Field_W, 28), Colors,
                     LE.Content (V.Ctc_Note_Edit), "Notes (optional)", V.Focus = Focus_Ctc_Note);
      Y := Y + 38;

      declare
         VIP_L : constant String := (if V.Ctc_VIP then "VIP: Yes" else "VIP: No");
         VIP_W : constant Natural := W.Button_Width (VIP_L);
      begin
         W.Toggle_Button (C, UI_St, Controls, ID_Btn_Ctc_VIP, (Field_X, Y, VIP_W, 26),
                          Damage, Colors, VIP_L, V.Ctc_VIP, Res);
         if Res.activated then
            V.Ctc_VIP := not V.Ctc_VIP;
         end if;
      end;

      declare
         BY     : constant Natural := MR.y + UI.Sub_Clamp (MR.h, 42);
         Save_W : constant Natural := W.Button_Width ("Add Contact");
         Canc_W : constant Natural := W.Button_Width ("Cancel");
      begin
         UI.Fill_Rect (C, (MR.x + 2, BY - 10, UI.Sub_Clamp (MR.w, 4), 1), Colors.edge);
         W.Button (C, UI_St, Controls, ID_Btn_Ctc_Cancel,
                   (MR.x + MR.w - Canc_W - Save_W - 24, BY, Canc_W, 28),
                   Damage, Colors, "Cancel", Res);
         if Res.activated then
            V.Active_Modal := Modal_None;
            V.Focus := Focus_None;
         end if;
         W.Button (C, UI_St, Controls, ID_Btn_Ctc_Save,
                   (MR.x + MR.w - Save_W - 16, BY, Save_W, 28),
                   Damage, Colors, "Add Contact", Res);
         if Res.activated then
            Commit_Contact_Modal (V, Action);
         end if;
      end;
   end Render_Contact_Modal;

   procedure Render_Preview_Modal
     (V        : in out View_State;
      C        : UI.Canvas;
      UI_St    : in out UI.State.UI_State;
      Controls : in out Ctl.Control_Map;
      Bounds   : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme)
   is
      MW : constant Natural := Natural'Min (560, UI.Sub_Clamp (Bounds.w, 48));
      MH : constant Natural := Natural'Min (360, UI.Sub_Clamp (Bounds.h, 48));
      MX : constant Natural := Bounds.x + (Bounds.w - MW) / 2;
      MY : constant Natural := Bounds.y + (Bounds.h - MH) / 2;
      MR : constant UI.Rect := (MX, MY, MW, MH);
      Body_R : constant UI.Rect := (MX + 14, MY + 46, UI.Sub_Clamp (MW, 28), UI.Sub_Clamp (MH, 102));
      Close_W : constant Natural := W.Button_Width ("Close");
      Res : UI.Widget_Result;
      Dummy_H, Dummy_E : Natural := 0;
   begin
      Ctl.Clear (Controls);
      Ctl.Add_Surface (Controls, ID_Modal_Backdrop, Bounds);

      UI.Draw_Raised_Box (C, MR, Colors);
      UI.Fill_Rect (C, (MR.x + 2, MR.y + 2, UI.Sub_Clamp (MR.w, 4), 34), Colors.face);
      UI.Draw_Emphasis_Text_Transparent
        (C, MR.x + 16, MR.y + 10,
         "Isolated Preview: " & V.Model.Preview_Title (1 .. V.Model.Preview_T_Len), Colors.text);
      UI.Fill_Rect (C, (MR.x + 2, MR.y + 36, UI.Sub_Clamp (MR.w, 4), 1), Colors.edge);

      UI.Draw_Sunken_Box (C, Body_R, Colors.field, Colors);
      Draw_Wrapped_Scrolled
        (C, (Body_R.x + 10, Body_R.y + 10, UI.Sub_Clamp (Body_R.w, 20), UI.Sub_Clamp (Body_R.h, 20)),
         V.Model.Preview_Text (1 .. V.Model.Preview_Len), Colors.text,
         Line_H => 18, Mono => True, Total_H => Dummy_H, End_Y => Dummy_E);
      pragma Unreferenced (Dummy_H, Dummy_E);

      W.Metadata_Item
        (C, (MR.x + 14, MR.y + MH - 40, UI.Sub_Clamp (MR.w, Close_W + 40), 26),
         Colors, "Rendered in zero-cap Per_Caller docs.app worker over revoked RAM loan",
         dot_color => Colors.good, with_dot => True, muted => True);

      W.Button (C, UI_St, Controls, ID_Btn_Prev_Close,
                (MR.x + MR.w - Close_W - 14, MR.y + MH - 40, Close_W, 28),
                Damage, Colors, "Close", Res);
      if Res.activated then
         MM.Close_Attachment_Preview (V.Model);
         V.Active_Modal := Modal_None;
      end if;
   end Render_Preview_Modal;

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

      Left_W    : constant Natural := 188;
      Mid_W     : constant Natural := 290;
      Right_X   : constant Natural := Bounds.x + Left_W + Mid_W + 12;
      Right_W   : constant Natural :=
        (if Bounds.w > Left_W + Mid_W + 18
         then Bounds.w - Left_W - Mid_W - 18 else 320);

      Res       : UI.Widget_Result;
      Menu_Def  : constant Menus.Model := Build_Menu_Model (V);
   begin
      Action := Action_None;

      if V.Model.Preview_Open and then V.Active_Modal = Modal_None then
         V.Active_Modal := Modal_Preview;
      end if;
      if V.Model.Selected_Thread /= V.Last_Thread_ID then
         V.Last_Thread_ID := V.Model.Selected_Thread;
         V.Reader_Scroll := 0;
         V.Links_Scroll := 0;
      end if;

      UI.Fill_Rect (C, Bounds, Colors.panel);
      TT.Clear (V.Tips);
      if Bounds.w < 240 or else Bounds.h < 180 then
         return;
      end if;

      -----------------------------------------------------------------------
      --  1. Top 3D Beveled Toolbar (CVIF icon buttons + native tooltips)
      -----------------------------------------------------------------------
      declare
         TB         : constant UI.Rect := (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w, Toolbar_H);
         X          : Natural := Bounds.x + 8;
         Y          : constant Natural := Bounds.y + Menu_Rect.h + 8;
         BH         : constant Natural := 28;
         Icon_BW    : constant Natural := 32;
         Right_Edge : constant Natural := Bounds.x + Bounds.w - 8;
         Sync_Lbl   : constant String :=
           (if V.Model.Sync_In_Flight then "Syncing..." else "Sync");
         Sync_W     : constant Natural := Ico.Icon_Button_Width (Sync_Lbl, 22, Chord_F5);
         Comp_W     : constant Natural := Ico.Icon_Button_Width ("Compose", 22, Chord_C);
      begin
         UI.Draw_Raised_Box (C, TB, Colors);

         Ico.Icon_Button
           (C, UI_St, Controls, ID_Btn_Compose, (X, Y, Comp_W, BH), Damage, Colors,
            V.Ico_Compose, Res, Label => "Compose", Icon_Size => 22, Use_Tint => False, Hint => Chord_C);
         TT.Set (V.Tips, ID_Btn_Compose, "Compose new message", Chord_C);
         if Res.activated then
            V.Model.Active_Mode := MM.Mode_Compose;
            V.Focus := Focus_Compose_To;
            Action := Action_State_Changed;
         end if;
         X := X + Comp_W + 6;

         Ico.Icon_Button
           (C, UI_St, Controls, ID_Btn_Reply, (X, Y, Icon_BW, BH), Damage, Colors,
            V.Ico_Reply, Res, Icon_Size => 22, Use_Tint => False);
         TT.Set (V.Tips, ID_Btn_Reply, "Reply", Chord_R);
         if Res.activated then
            Open_Reply_Compose (V, Reply_All => False);
            Action := Action_State_Changed;
         end if;
         X := X + Icon_BW + 4;

         Ico.Icon_Button
           (C, UI_St, Controls, ID_Btn_ReplyAll, (X, Y, Icon_BW, BH), Damage, Colors,
            V.Ico_Reply_All, Res, Icon_Size => 22, Use_Tint => False);
         TT.Set (V.Tips, ID_Btn_ReplyAll, "Reply All", Chord_Shift_R);
         if Res.activated then
            Open_Reply_Compose (V, Reply_All => True);
            Action := Action_State_Changed;
         end if;
         X := X + Icon_BW + 4;

         Ico.Icon_Button
           (C, UI_St, Controls, ID_Btn_Forward, (X, Y, Icon_BW, BH), Damage, Colors,
            V.Ico_Forward, Res, Icon_Size => 22, Use_Tint => False);
         TT.Set (V.Tips, ID_Btn_Forward, "Forward", Chord_F);
         if Res.activated then
            Open_Forward_Compose (V);
            Action := Action_State_Changed;
         end if;
         X := X + Icon_BW + 8;

         Ico.Icon_Button
           (C, UI_St, Controls, ID_Btn_Archive, (X, Y, Icon_BW, BH), Damage, Colors,
            V.Ico_Archive, Res, Icon_Size => 22, Use_Tint => False);
         TT.Set (V.Tips, ID_Btn_Archive, "Archive", Chord_E);
         if Res.activated then
            MM.Archive_Selected (V.Model);
            Action := Action_Save_State;
         end if;
         X := X + Icon_BW + 4;

         Ico.Icon_Button
           (C, UI_St, Controls, ID_Btn_Delete, (X, Y, Icon_BW, BH), Damage, Colors,
            V.Ico_Delete, Res, Icon_Size => 22, Use_Tint => False);
         TT.Set (V.Tips, ID_Btn_Delete, "Delete");
         if Res.activated then
            MM.Delete_Selected (V.Model);
            Action := Action_Save_State;
         end if;
         X := X + Icon_BW + 10;

         declare
            Sync_X     : constant Natural := Right_Edge - Sync_W;
            Contacts_X : constant Natural := Sync_X - Icon_BW - 6;
            Alerts_X   : constant Natural := Contacts_X - Icon_BW - 4;
            Search_W   : constant Natural :=
              (if Alerts_X > X + 18 then Alerts_X - X - 10 else 0);
         begin
            if Search_W >= 60 then
               Draw_Line_Box
                 (C, Controls, ID_Search_Field, (X, Y, Search_W, BH), Colors,
                  LE.Content (V.Search_Edit), "Search mail...",
                  Focused => (V.Focus = Focus_Search));
            end if;

            if V.Model.Alerts_Enabled then
               Ico.Icon_Button
                 (C, UI_St, Controls, ID_Btn_Alerts, (Alerts_X, Y, Icon_BW, BH), Damage, Colors,
                  V.Ico_Alerts, Res, Icon_Size => 22, Use_Tint => False, Active => True);
            else
               Ico.Icon_Button
                 (C, UI_St, Controls, ID_Btn_Alerts, (Alerts_X, Y, Icon_BW, BH), Damage, Colors,
                  V.Ico_Alerts_Off, Res, Icon_Size => 22, Use_Tint => False, Active => False);
            end if;
            TT.Set (V.Tips, ID_Btn_Alerts,
                    (if V.Model.Alerts_Enabled then "Desktop Alerts: On" else "Desktop Alerts: Off"));
            if Res.activated then
               MM.Toggle_Alerts (V.Model);
               Action := Action_State_Changed;
            end if;

            Ico.Icon_Button
              (C, UI_St, Controls, ID_Btn_Contacts, (Contacts_X, Y, Icon_BW, BH), Damage, Colors,
               V.Ico_Contacts, Res, Icon_Size => 22, Use_Tint => False,
               Active => (V.Model.Active_Mode = MM.Mode_Contacts));
            TT.Set (V.Tips, ID_Btn_Contacts,
                    (if V.Model.Active_Mode = MM.Mode_Contacts then "Back to Mail" else "Contacts"));
            if Res.activated then
               V.Model.Active_Mode :=
                 (if V.Model.Active_Mode = MM.Mode_Contacts then MM.Mode_Mail else MM.Mode_Contacts);
               Action := Action_State_Changed;
            end if;

            Ico.Icon_Button
              (C, UI_St, Controls, ID_Btn_Sync, (Sync_X, Y, Sync_W, BH), Damage, Colors,
               V.Ico_Sync, Res, Label => Sync_Lbl, Icon_Size => 22, Use_Tint => False, Hint => Chord_F5);
            TT.Set (V.Tips, ID_Btn_Sync, "Sync Mail", Chord_F5);
            if Res.activated then
               if V.Model.Account_Count = 0 then
                  Open_Account_Modal (V, MM.No_Account);
               else
                  Action := Action_Sync;
               end if;
            end if;
         end;
      end;

      -----------------------------------------------------------------------
      --  2. Left Slim Mailboxes & Accounts Rail
      -----------------------------------------------------------------------
      declare
         Rail  : constant UI.Rect := (Bounds.x + 6, Body_Y + 6, UI.Sub_Clamp (Left_W, 6), UI.Sub_Clamp (Body_H, 12));
         RY    : Natural := Rail.y + 6;
         Row_H : constant Natural := 30;
      begin
         UI.Draw_Sunken_Box (C, Rail, Colors.panel, Colors);

         for Box of Sidebar_Boxes loop
            declare
               R      : constant UI.Rect := (Rail.x + 4, RY, UI.Sub_Clamp (Rail.w, 8), Row_H);
               Is_Sel : constant Boolean :=
                 V.Model.Active_Mode = MM.Mode_Mail and then V.Model.Active_Mailbox = Box;
               Cnt    : constant MM.Email_Count :=
                 (if Box in MM.Box_Inbox | MM.Box_VIP then MM.Unread_Count (V.Model, Box)
                  else MM.Mailbox_Count (V.Model, Box));
               CID    : constant Ctl.Control_ID := ID_Box_Base + Ctl.Control_ID (MM.Mailbox_Kind'Pos (Box));
               TY     : constant Natural := R.y + (Row_H - UI.UI_Text_Height) / 2;
            begin
               Ctl.Add_Surface (Controls, CID, R);
               if Is_Sel then
                  UI.Fill_Rect (C, R, Colors.selection);
                  UI.Draw_Emphasis_Text_Transparent (C, R.x + 12, TY, MM.Mailbox_Label (Box), Colors.selectionText);
               else
                  UI.Draw_UI_Text_Transparent (C, R.x + 12, TY, MM.Mailbox_Label (Box), Colors.text);
               end if;
               if Cnt > 0 then
                  declare
                     Img : constant String := Trim_Img (Natural (Cnt));
                     TW  : constant Natural := UI.UI_Text_Width (Img);
                     TX  : constant Natural := R.x + UI.Sub_Clamp (R.w, TW + 12);
                     Col : constant UI.Color :=
                       (if Is_Sel then Colors.selectionText
                        elsif Box = MM.Box_Quarantine then Colors.danger
                        else Colors.muted);
                  begin
                     UI.Draw_Emphasis_Text_Transparent (C, TX, TY, Img, Col);
                  end;
               end if;
               RY := RY + Row_H + 2;
            end;
         end loop;

         --  Accounts section with "+ Add" button
         RY := RY + 8;
         UI.Fill_Rect (C, (Rail.x + 10, RY, UI.Sub_Clamp (Rail.w, 20), 1), Colors.edge);
         RY := RY + 10;
         UI.Draw_Emphasis_Text_Transparent (C, Rail.x + 12, RY + 4, "ACCOUNTS", Colors.muted);
         declare
            Add_W : constant Natural := W.Button_Width ("+ Add");
         begin
            W.Button (C, UI_St, Controls, ID_Btn_AddAccount,
                      (Rail.x + UI.Sub_Clamp (Rail.w, Add_W + 8), RY, Add_W, 24),
                      Damage, Colors, "+ Add", Res);
            if Res.activated then
               Open_Account_Modal (V, 0);
            end if;
         end;
         RY := RY + 32;

         if V.Model.Account_Count = 0 then
            UI.Draw_UI_Text_Transparent (C, Rail.x + 12, RY, "None configured", Colors.muted);
         else
            for I in 1 .. V.Model.Account_Count loop
               exit when RY + 28 > Rail.y + UI.Sub_Clamp (Rail.h, 8);
               declare
                  Acc   : MM.Account_Info renames V.Model.Accounts (I);
                  AR    : constant UI.Rect := (Rail.x + 4, RY, UI.Sub_Clamp (Rail.w, 8), 26);
                  Addr  : constant String := Acc.Address (1 .. Acc.Addr_Len);
                  Dot_C : constant UI.Color :=
                    (if Acc.Err_Len > 0 then Colors.danger
                     elsif Acc.Connected then Colors.good
                     else Colors.muted);
               begin
                  Ctl.Add_Surface (Controls, ID_Acc_Row_Base + Ctl.Control_ID (Natural (I) - 1), AR);
                  if I = V.Model.Active_Account then
                     UI.Fill_Rect (C, AR, Colors.face);
                  end if;
                  W.Metadata_Item
                    (C, (AR.x + 4, AR.y, UI.Sub_Clamp (AR.w, 8), AR.h),
                     Colors, UI.Fit_UI_Text (Addr, UI.Sub_Clamp (AR.w, 24)),
                     dot_color => Dot_C, with_dot => True, muted => False);
                  RY := RY + 28;
               end;
            end loop;
         end if;
      end;

      -----------------------------------------------------------------------
      --  3. Middle Scrollable Thread List (or Contacts List)
      -----------------------------------------------------------------------
      declare
         Mid : constant UI.Rect := (Bounds.x + Left_W + 6, Body_Y + 6, Mid_W, UI.Sub_Clamp (Body_H, 12));
         Y   : Natural := Mid.y + 4;
      begin
         V.List_Rect := Mid;
         UI.Draw_Sunken_Box (C, Mid, Colors.field, Colors);

         if V.Model.Active_Mode = MM.Mode_Contacts then
            declare
               Hdr   : constant UI.Rect := (Mid.x + 2, Mid.y + 2, UI.Sub_Clamp (Mid.w, 4), 34);
               New_W : constant Natural := W.Button_Width ("+ New");
            begin
               UI.Fill_Rect (C, Hdr, Colors.face);
               UI.Draw_Emphasis_Text_Transparent
                 (C, Hdr.x + 10, Hdr.y + 9, "Contacts (" & Trim_Img (Natural (V.Model.Contact_Count)) & ")",
                  Colors.text);
               W.Button (C, UI_St, Controls, ID_Btn_NewContact,
                         (Hdr.x + UI.Sub_Clamp (Hdr.w, New_W + 6), Hdr.y + 4, New_W, 26),
                         Damage, Colors, "+ New", Res);
               if Res.activated then
                  Open_Contact_Modal (V);
               end if;
               UI.Fill_Rect (C, (Hdr.x, Hdr.y + Hdr.h, Hdr.w, 1), Colors.edge);
               Y := Hdr.y + Hdr.h + 4;
            end;
            for I in 1 .. V.Model.Contact_Count loop
               exit when Y + 54 > Mid.y + UI.Sub_Clamp (Mid.h, 4);
               declare
                  Ctc : CM.Contact_Record renames V.Model.Contacts (I);
                  R   : constant UI.Rect := (Mid.x + 4, Y, UI.Sub_Clamp (Mid.w, 8), 52);
                  Sel : constant Boolean := V.Model.Selected_Contact = I;
                  Fg1 : constant UI.Color := (if Sel then Colors.selectionText else Colors.text);
                  Fg2 : constant UI.Color := (if Sel then Colors.selectionText else Colors.muted);
               begin
                  Ctl.Add_Surface (Controls, ID_Contact_Base + Ctl.Control_ID (Natural (I) - 1), R);
                  if Sel then
                     UI.Fill_Rect (C, R, Colors.selection);
                  end if;
                  UI.Draw_Emphasis_Text_Transparent
                    (C, R.x + 12, R.y + 8,
                     UI.Fit_UI_Text (Ctc.Name (1 .. Ctc.Name_Len), UI.Sub_Clamp (R.w, 60)), Fg1);
                  UI.Draw_UI_Text_Transparent
                    (C, R.x + 12, R.y + 28,
                     UI.Fit_UI_Text (Ctc.Email (1 .. Ctc.Email_Len), UI.Sub_Clamp (R.w, 24)), Fg2);
                  if Ctc.Is_VIP then
                     UI.Draw_Emphasis_Text_Transparent
                       (C, R.x + UI.Sub_Clamp (R.w, 36), R.y + 8, "VIP",
                        (if Sel then Colors.selectionText else Colors.accent));
                  end if;
                  UI.Fill_Rect (C, (Mid.x + 8, R.y + R.h, UI.Sub_Clamp (Mid.w, 16), 1), Colors.edge);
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
                   then "Add an account to sync mail."
                   else "This mailbox is empty."),
                  Colors.muted);
            else
               declare
                  Row_Step : constant Positive := 70;
                  View_H   : constant Natural := UI.Sub_Clamp (Mid.h, 8);
                  Total_H  : constant Natural := Natural (V.Model.Visible_Count) * Row_Step;
                  Need_SB  : constant Boolean := Total_H > View_H;
                  SB_W     : constant Natural := (if Need_SB then 16 else 0);
                  Max_Scr  : constant Natural := (if Total_H > View_H then Total_H - View_H else 0);
                  List_W   : constant Natural := UI.Sub_Clamp (Mid.w, 8 + SB_W);
                  First_Idx : MM.Visible_Index := 1;
               begin
                  V.List_Total_H := Total_H;
                  V.List_View_H := View_H;
                  if V.List_Scroll > Max_Scr then
                     V.List_Scroll := Max_Scr;
                  end if;
                  First_Idx := MM.Visible_Index
                    (Positive'Min (Positive (V.Model.Visible_Count), V.List_Scroll / Row_Step + 1));

                  for Pos in First_Idx .. V.Model.Visible_Count loop
                     exit when Y + Row_Step > Mid.y + UI.Sub_Clamp (Mid.h, 2);
                     if V.Model.Visible_IDs (Pos) in 1 .. V.Model.Thread_Count then
                        declare
                           Idx    : constant MM.Email_Index := V.Model.Visible_IDs (Pos);
                           T      : MM.Thread_Item renames V.Model.Threads (Idx);
                           R      : constant UI.Rect := (Mid.x + 4, Y, List_W, Row_Step - 2);
                           Sel    : constant Boolean := V.Model.Selected_Thread = Idx;
                           Date_S : constant String :=
                             UI.Fit_UI_Text
                               (MM.Short_Date (T.Parsed.Date_Text (1 .. T.Parsed.Date_Len)), 74);
                           Date_W : constant Natural := UI.UI_Text_Width (Date_S);
                           Sender_Max : constant Natural :=
                             (if R.w > Date_W + 40 then R.w - Date_W - 40 else 80);
                           Fg_Main : constant UI.Color := (if Sel then Colors.selectionText else Colors.text);
                           Fg_Sub  : constant UI.Color := (if Sel then Colors.selectionText else Colors.muted);
                           Right_X_Tag : Natural := R.x + R.w - 8;
                        begin
                           Ctl.Add_Surface (Controls, ID_Thread_Base + Ctl.Control_ID (Natural (Pos) - 1), R);
                           if Sel then
                              UI.Fill_Rect (C, R, Colors.selection);
                           end if;

                           if T.Unread then
                              UI.Fill_Rect (C, (R.x + 8, R.y + 13, 7, 7),
                                            (if Sel then Colors.selectionText else Colors.accent));
                           end if;

                           declare
                              Star_Prefix : constant String := (if T.Starred_VIP then "* " else "");
                              Sender_Label : constant String :=
                                (if T.Parsed.Verdict = CM.Verdict_Phishing
                                 then T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & " <" &
                                      CM.Domain_Of_Address (T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len)) & ">"
                                 else Star_Prefix & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len));
                           begin
                              if T.Unread or else Sel then
                                 UI.Draw_Emphasis_Text_Transparent
                                   (C, R.x + 20, R.y + 9, UI.Fit_UI_Text (Sender_Label, Sender_Max), Fg_Main);
                              else
                                 UI.Draw_UI_Text_Transparent
                                   (C, R.x + 20, R.y + 9, UI.Fit_UI_Text (Sender_Label, Sender_Max), Fg_Main);
                              end if;
                           end;

                           UI.Draw_UI_Text_Transparent
                             (C, R.x + UI.Sub_Clamp (R.w, Date_W + 10), R.y + 10, Date_S, Fg_Sub);

                           --  Reserve Badge strictly for Phishing warnings; calm text tag for .ics
                           if T.Parsed.Verdict = CM.Verdict_Phishing then
                              declare
                                 BW : constant Natural := UI.UI_Text_Width ("Phish") + 14;
                              begin
                                 Right_X_Tag := UI.Sub_Clamp (Right_X_Tag, BW);
                                 W.Badge (C, (Right_X_Tag, R.y + 36, BW, 20), Colors, "Phish", W.Badge_Danger);
                                 Right_X_Tag := UI.Sub_Clamp (Right_X_Tag, 6);
                              end;
                           elsif T.Parsed.Invite.Present then
                              declare
                                 IW : constant Natural := UI.UI_Text_Width (".ics") + 6;
                              begin
                                 Right_X_Tag := UI.Sub_Clamp (Right_X_Tag, IW);
                                 UI.Draw_UI_Text_Transparent (C, Right_X_Tag, R.y + 38, ".ics", Fg_Sub);
                                 Right_X_Tag := UI.Sub_Clamp (Right_X_Tag, 6);
                              end;
                           end if;

                           declare
                              Subj_Max : constant Natural :=
                                (if Right_X_Tag > R.x + 24 then Right_X_Tag - (R.x + 24) else 90);
                           begin
                              UI.Draw_UI_Text_Transparent
                                (C, R.x + 20, R.y + 38,
                                 UI.Fit_UI_Text (T.Parsed.Subject (1 .. T.Parsed.Subject_Len), Subj_Max),
                                 Fg_Main);
                           end;

                           UI.Fill_Rect (C, (Mid.x + 8, R.y + R.h + 1, UI.Sub_Clamp (List_W, 8), 1), Colors.edge);
                           Y := Y + Row_Step;
                        end;
                     end if;
                  end loop;

                  if Need_SB then
                     W.Vertical_Scrollbar
                       (C, UI_St, Controls, ID_List_Scroll,
                        (Mid.x + Mid.w - SB_W - 2, Mid.y + 2, SB_W, UI.Sub_Clamp (Mid.h, 4)),
                        Damage, Colors, 0, Max_Scr, V.List_Scroll, Res,
                        pageSize => Positive'Max (1, View_H),
                        wheelArea => Mid, wheelStep => Row_Step);
                  end if;
               end;
            end if;
         end if;
      end;

      -----------------------------------------------------------------------
      --  4. Right Pane: Reader / Contacts Detail / Multi-Line Compose
      -----------------------------------------------------------------------
      declare
         Pane : constant UI.Rect := (Right_X, Body_Y + 6, Right_W, UI.Sub_Clamp (Body_H, 12));
      begin
         if V.Model.Active_Mode = MM.Mode_Contacts then
            UI.Draw_Sunken_Box (C, Pane, Colors.field, Colors);
            if V.Model.Selected_Contact in 1 .. V.Model.Contact_Count then
               declare
                  Ctc   : CM.Contact_Record renames V.Model.Contacts (V.Model.Selected_Contact);
                  Hdr   : constant UI.Rect := (Pane.x + 2, Pane.y + 2, UI.Sub_Clamp (Pane.w, 4), 72);
                  CY    : Natural := Hdr.y + Hdr.h + 16;
                  VCard : constant String := CM.Format_VCard (Ctc);
                  BW    : constant Natural := W.Button_Width ("Compose");
                  DW    : constant Natural := W.Button_Width ("Delete");
               begin
                  UI.Fill_Rect (C, Hdr, Colors.face);
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Hdr.x + 16, Hdr.y + 14, Ctc.Name (1 .. Ctc.Name_Len), Colors.text);
                  UI.Draw_UI_Text_Transparent
                    (C, Hdr.x + 16, Hdr.y + 40,
                     Ctc.Email (1 .. Ctc.Email_Len) &
                     (if Ctc.Org_Len > 0 then "  |  " & Ctc.Org (1 .. Ctc.Org_Len) else ""),
                     Colors.muted);
                  W.Button (C, UI_St, Controls, ID_Btn_DelContact,
                            (Hdr.x + UI.Sub_Clamp (Hdr.w, DW + 14), Hdr.y + 22, DW, 28),
                            Damage, Colors, "Delete", Res);
                  if Res.activated then
                     MM.Delete_Selected_Contact (V.Model);
                     Action := Action_Save_State;
                  end if;
                  W.Button (C, UI_St, Controls, ID_Btn_CompToCtc,
                            (Hdr.x + UI.Sub_Clamp (Hdr.w, DW + BW + 20), Hdr.y + 22, BW, 28),
                            Damage, Colors, "Compose", Res);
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
                     Box   : constant UI.Rect := (Pane.x + 16, CY, UI.Sub_Clamp (Pane.w, 32), 188);
                     DH, DE : Natural := 0;
                  begin
                     UI.Draw_Sunken_Box (C, Box, Colors.panel, Colors);
                     Draw_Wrapped_Scrolled
                       (C, (Box.x + 12, Box.y + 10, UI.Sub_Clamp (Box.w, 24), UI.Sub_Clamp (Box.h, 20)),
                        VCard, Colors.text, Line_H => 20, Mono => True, Total_H => DH, End_Y => DE);
                     pragma Unreferenced (DH, DE);
                  end;
               end;
            else
               declare
                  DH, DE : Natural := 0;
               begin
                  UI.Draw_Emphasis_Text_Transparent (C, Pane.x + 28, Pane.y + 30, "Contacts", Colors.text);
                  Draw_Wrapped_Scrolled
                    (C, (Pane.x + 28, Pane.y + 56, UI.Sub_Clamp (Pane.w, 56), 60),
                     "No contacts saved yet. Click + New to add a vCard 4.0 contact.",
                     Colors.muted, Line_H => 22, Total_H => DH, End_Y => DE);
                  pragma Unreferenced (DH, DE);
               end;
            end if;

         elsif V.Model.Active_Mode = MM.Mode_Compose then
            UI.Draw_Sunken_Box (C, Pane, Colors.panel, Colors);
            declare
               Y       : Natural := Pane.y + 14;
               FW      : constant Natural := UI.Sub_Clamp (Pane.w, 108);
               Btn_Row : constant Natural := Pane.y + UI.Sub_Clamp (Pane.h, 42);
               Body_Top : constant Natural := Pane.y + 124;
               Body_H_A : constant Natural :=
                 (if Btn_Row > Body_Top + 14 then Btn_Row - Body_Top - 12 else 100);
               Body_R  : constant UI.Rect := (Pane.x + 92, Body_Top, FW, Body_H_A);
               Body_Text : constant String := V.Comp_Body_Buf (1 .. V.Comp_Body_Len);
               Total_H, End_Y : Natural := 0;
               Send_W  : constant Natural := W.Button_Width ("Send Message");
               Draft_W : constant Natural := W.Button_Width ("Save Draft");
               Canc_W  : constant Natural := W.Button_Width ("Cancel");
            begin
               UI.Draw_Emphasis_Text_Transparent (C, Pane.x + 16, Y, "New Message", Colors.text);
               if V.Model.Active_Account in 1 .. V.Model.Account_Count then
                  declare
                     A : MM.Account_Info renames V.Model.Accounts (V.Model.Active_Account);
                     From_S : constant String := "From: " & A.Address (1 .. A.Addr_Len);
                  begin
                     UI.Draw_UI_Text_Transparent
                       (C, Pane.x + UI.Sub_Clamp (Pane.w, UI.UI_Text_Width (From_S) + 18), Y,
                        From_S, Colors.muted);
                  end;
               end if;
               Y := Y + 30;

               UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "To:", Colors.muted);
               Draw_Line_Box (C, Controls, ID_Comp_To, (Pane.x + 92, Y, FW, 28), Colors,
                              LE.Content (V.Comp_To_Edit), "recipient@example.com",
                              Focused => (V.Focus = Focus_Compose_To));
               Y := Y + 36;

               UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Y + 6, "Subject:", Colors.muted);
               Draw_Line_Box (C, Controls, ID_Comp_Subj, (Pane.x + 92, Y, FW, 28), Colors,
                              LE.Content (V.Comp_Subj), "Subject line...",
                              Focused => (V.Focus = Focus_Compose_Subj));

               UI.Draw_UI_Text_Transparent (C, Pane.x + 16, Body_Top + 6, "Message:", Colors.muted);
               UI.Draw_Sunken_Box (C, Body_R, Colors.field, Colors);
               if V.Focus = Focus_Compose_Body then
                  UI.Stroke_Rect (C, Body_R, Colors.accent, Colors.accent);
               end if;
               Ctl.Add_Surface (Controls, ID_Comp_Body, Body_R);

               if V.Comp_Body_Len = 0 and then V.Focus /= Focus_Compose_Body then
                  UI.Draw_UI_Text_Transparent
                    (C, Body_R.x + 10, Body_R.y + 8,
                     "Write your message (Enter for new line)...", Colors.muted);
               else
                  Draw_Wrapped_Scrolled
                    (C, (Body_R.x + 10, Body_R.y + 8, UI.Sub_Clamp (Body_R.w, 30), UI.Sub_Clamp (Body_R.h, 16)),
                     Body_Text, Colors.text,
                     Scroll_Y => V.Comp_Body_Scroll, Line_H => 20,
                     Total_H => Total_H, End_Y => End_Y,
                     Caret_At => (if V.Focus = Focus_Compose_Body then Integer (V.Comp_Body_Cursor) else -1),
                     Caret_Col => Colors.accent);
                  pragma Unreferenced (End_Y);
                  if Total_H > UI.Sub_Clamp (Body_R.h, 16) then
                     declare
                        Max_S : constant Natural := Total_H - UI.Sub_Clamp (Body_R.h, 16);
                     begin
                        if V.Comp_Body_Scroll > Max_S then V.Comp_Body_Scroll := Max_S; end if;
                        W.Vertical_Scrollbar
                          (C, UI_St, Controls, ID_Comp_Scroll,
                           (Body_R.x + Body_R.w - 18, Body_R.y + 2, 16, UI.Sub_Clamp (Body_R.h, 4)),
                           Damage, Colors, 0, Max_S, V.Comp_Body_Scroll, Res,
                           pageSize => Positive'Max (1, UI.Sub_Clamp (Body_R.h, 16)),
                           wheelArea => Body_R, wheelStep => 20);
                     end;
                  end if;
               end if;

               W.Button (C, UI_St, Controls, ID_Btn_CompSend, (Pane.x + 92, Btn_Row, Send_W, 30),
                         Damage, Colors, "Send Message", Res);
               if Res.activated then
                  declare
                     Sent : Boolean := False;
                     Acc  : Boolean := False;
                  begin
                     MM.Send_Composed
                       (V.Model, LE.Content (V.Comp_To_Edit), LE.Content (V.Comp_Subj),
                        Body_Text, Sent);
                     if Sent then
                        LE.Initialize (V.Comp_To_Edit, "", Acc);
                        LE.Initialize (V.Comp_Subj, "", Acc);
                        Clear_Compose_Body (V);
                        pragma Unreferenced (Acc);
                        V.Model.Active_Mode := MM.Mode_Mail;
                        V.Focus := Focus_None;
                        Action := Action_Send_Pending;
                     end if;
                  end;
               end if;

               W.Button (C, UI_St, Controls, ID_Btn_CompDraft,
                         (Pane.x + 92 + Send_W + 8, Btn_Row, Draft_W, 30),
                         Damage, Colors, "Save Draft", Res);
               if Res.activated then
                  declare
                     Saved : Boolean := False;
                  begin
                     MM.Save_Draft
                       (V.Model, LE.Content (V.Comp_To_Edit), LE.Content (V.Comp_Subj),
                        Body_Text, Saved);
                     if Saved then
                        V.Model.Active_Mode := MM.Mode_Mail;
                        V.Focus := Focus_None;
                        Action := Action_Save_State;
                     end if;
                  end;
               end if;

               W.Button (C, UI_St, Controls, ID_Btn_CompCanc,
                         (Pane.x + 92 + Send_W + Draft_W + 16, Btn_Row, Canc_W, 30),
                         Damage, Colors, "Cancel", Res);
               if Res.activated then
                  V.Model.Active_Mode := MM.Mode_Mail;
                  V.Focus := Focus_None;
                  Action := Action_State_Changed;
               end if;
            end;

         elsif V.Model.Selected_Thread in 1 .. V.Model.Thread_Count then
            declare
               T             : MM.Thread_Item renames V.Model.Threads (V.Model.Selected_Thread);
               Hdr_H         : constant Natural := 96;
               Hdr_R         : constant UI.Rect := (Pane.x, Pane.y, Pane.w, Hdr_H);
               Tabs_R        : constant UI.Rect :=
                 (Pane.x, Pane.y + Hdr_H + 6, Pane.w, UI.Sub_Clamp (Pane.h, Hdr_H + 6));
               Tab_Sel       : Natural := (if V.Model.Show_Source then 2 else 1);
               Tab_Changed   : Boolean := False;
               Page_R        : UI.Rect;
               Right_Meta_X  : Natural := Hdr_R.x + Hdr_R.w - 12;
               Btn_X         : Natural := Hdr_R.x + 12;
               Btn_Y         : constant Natural := Hdr_R.y + 60;
               Icon_BW       : constant Natural := 30;
               Icon_BH       : constant Natural := 28;
               Btn_Max_X     : constant Natural := Hdr_R.x + UI.Sub_Clamp (Hdr_R.w, 10);
            begin
               V.Links_Rect := (others => 0);
               UI.Draw_Raised_Box (C, Hdr_R, Colors);
               UI.Fill_Rect (C, (Hdr_R.x + 2, Hdr_R.y + 2, UI.Sub_Clamp (Hdr_R.w, 4), UI.Sub_Clamp (Hdr_R.h, 4)), Colors.face);

               --  Calm metadata readouts on header right; clicking auth readout jumps to Details tab
               if T.Parsed.Blocked_Trackers > 0 then
                  declare
                     TL : constant String :=
                       Trim_Img (T.Parsed.Blocked_Trackers) &
                       (if T.Parsed.Blocked_Trackers = 1 then " tracker blocked" else " trackers blocked");
                     MW : constant Natural := W.Metadata_Width (TL, with_dot => False);
                  begin
                     Right_Meta_X := UI.Sub_Clamp (Right_Meta_X, MW);
                     W.Metadata_Item (C, (Right_Meta_X, Hdr_R.y + 32, MW, 22), Colors, TL, muted => True);
                     Right_Meta_X := UI.Sub_Clamp (Right_Meta_X, 10);
                  end;
               end if;

               declare
                  VL : constant String := CM.Verdict_Label (T.Parsed.Verdict);
               begin
                  if T.Parsed.Verdict = CM.Verdict_Phishing then
                     declare
                        VW : constant Natural := UI.UI_Text_Width (VL) + 16;
                        VR : UI.Rect;
                     begin
                        Right_Meta_X := UI.Sub_Clamp (Right_Meta_X, VW);
                        VR := (Right_Meta_X, Hdr_R.y + 32, VW, 22);
                        W.Badge (C, VR, Colors, VL, W.Badge_Danger);
                        Ctl.Add_Surface (Controls, ID_Btn_AuthDetails, VR);
                        TT.Set (V.Tips, ID_Btn_AuthDetails, "View authentication & header details");
                     end;
                  else
                     declare
                        Dot_C : constant UI.Color :=
                          (if T.Parsed.Verdict = CM.Verdict_Verified then Colors.good
                           elsif T.Parsed.Verdict = CM.Verdict_Caution then Colors.accent
                           else Colors.muted);
                        MW : constant Natural := W.Metadata_Width (VL, with_dot => True);
                        VR : UI.Rect;
                     begin
                        Right_Meta_X := UI.Sub_Clamp (Right_Meta_X, MW);
                        VR := (Right_Meta_X, Hdr_R.y + 32, MW, 22);
                        W.Metadata_Item (C, VR, Colors, VL,
                                         dot_color => Dot_C, with_dot => True, muted => False);
                        Ctl.Add_Surface (Controls, ID_Btn_AuthDetails, VR);
                        TT.Set (V.Tips, ID_Btn_AuthDetails, "View authentication & header details");
                     end;
                  end if;
               end;

               UI.Draw_Emphasis_Text_Transparent
                 (C, Hdr_R.x + 12, Hdr_R.y + 10,
                  UI.Fit_UI_Text (T.Parsed.Subject (1 .. T.Parsed.Subject_Len), UI.Sub_Clamp (Hdr_R.w, 28)),
                  Colors.text);
               declare
                  Meta : constant String :=
                    "From: " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) &
                    " <" & T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len) & ">" &
                    "  |  " & T.Parsed.Date_Text (1 .. T.Parsed.Date_Len);
                  Meta_Max : constant Natural :=
                    (if Right_Meta_X > Hdr_R.x + 22 then Right_Meta_X - (Hdr_R.x + 22) else 180);
               begin
                  UI.Draw_UI_Text_Transparent
                    (C, Hdr_R.x + 12, Hdr_R.y + 34, UI.Fit_UI_Text (Meta, Meta_Max), Colors.muted);
               end;

               --  Per-message full-color 22px CVIF icon buttons (28 px high, matching toolbar cache)
               if Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_MsgReply, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Reply, Res, Icon_Size => 22, Use_Tint => False);
                  TT.Set (V.Tips, ID_Btn_MsgReply, "Reply", Chord_R);
                  if Res.activated then
                     Open_Reply_Compose (V, Reply_All => False);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 4;
               end if;

               if Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_MsgReplyAll, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Reply_All, Res, Icon_Size => 22, Use_Tint => False);
                  TT.Set (V.Tips, ID_Btn_MsgReplyAll, "Reply All", Chord_Shift_R);
                  if Res.activated then
                     Open_Reply_Compose (V, Reply_All => True);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 4;
               end if;

               if Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_MsgForward, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Forward, Res, Icon_Size => 22, Use_Tint => False);
                  TT.Set (V.Tips, ID_Btn_MsgForward, "Forward", Chord_F);
                  if Res.activated then
                     Open_Forward_Compose (V);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 8;
               end if;

               if Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_MsgDelete, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Delete, Res, Icon_Size => 22, Use_Tint => False);
                  TT.Set (V.Tips, ID_Btn_MsgDelete, "Move to Trash");
                  if Res.activated then
                     MM.Delete_Selected (V.Model);
                     Action := Action_Save_State;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 4;
               end if;

               if Btn_X + Icon_BW <= Btn_Max_X then
                  if T.Starred_VIP then
                     Ico.Icon_Button (C, UI_St, Controls, ID_Btn_Star, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                      Damage, Colors, V.Ico_Star_On, Res, Icon_Size => 22,
                                      Use_Tint => False, Active => True);
                  else
                     Ico.Icon_Button (C, UI_St, Controls, ID_Btn_Star, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                      Damage, Colors, V.Ico_Star_Off, Res, Icon_Size => 22, Use_Tint => False);
                  end if;
                  TT.Set (V.Tips, ID_Btn_Star,
                          (if T.Starred_VIP then "Remove VIP Star" else "Star as VIP"), Chord_S);
                  if Res.activated then
                     MM.Toggle_Star_Selected (V.Model);
                     Action := Action_Save_State;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 4;
               end if;

               if Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_Todo, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Todo, Res, Icon_Size => 22,
                                   Use_Tint => False, Active => T.Todo_Pushed);
                  TT.Set (V.Tips, ID_Btn_Todo,
                          (if T.Todo_Pushed then "Added to Notes To-Dos" else "Add to Notes To-Dos"),
                          Chord_T);
                  if Res.activated then
                     MM.Push_Selected_To_Notes (V.Model);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 4;
               end if;

               if T.Parsed.Invite.Present and then Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_Calendar, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Calendar, Res, Icon_Size => 22,
                                   Use_Tint => False, Active => T.Invite_Added);
                  TT.Set (V.Tips, ID_Btn_Calendar,
                          (if T.Invite_Added then "Invite Added to Calendar" else "Accept Invite to Calendar"),
                          Chord_A);
                  if Res.activated then
                     MM.Accept_Selected_Invite (V.Model);
                     Action := Action_State_Changed;
                  end if;
                  Btn_X := Btn_X + Icon_BW + 4;
               end if;

               if T.Parsed.Verdict = CM.Verdict_Phishing and then Btn_X + Icon_BW <= Btn_Max_X then
                  Ico.Icon_Button (C, UI_St, Controls, ID_Btn_Quarant, (Btn_X, Btn_Y, Icon_BW, Icon_BH),
                                   Damage, Colors, V.Ico_Quarantine, Res, Icon_Size => 22,
                                   Use_Tint => False);
                  TT.Set (V.Tips, ID_Btn_Quarant, "Quarantine suspected phishing");
                  if Res.activated then
                     MM.Quarantine_Selected (V.Model);
                     Action := Action_Save_State;
                  end if;
               end if;

               --  Native Tab_Panel: "Message" | "Details" (Authentication + Raw Headers)
               W.Tab_Panel
                 (C, UI_St, Controls, ID_Tab_Base, Tabs_R, Damage, Colors,
                  Reader_Tabs, Tab_Sel, Page_R, Tab_Changed);
               if Tab_Changed then
                  V.Model.Show_Source := (Tab_Sel = 2);
                  V.Reader_Scroll := 0;
                  Action := Action_State_Changed;
               end if;

               if Tab_Sel = 2 then
                  ---------------------------------------------------------------
                  --  Details Tab: Structured Auth Summary + Raw Headers/Source
                  ---------------------------------------------------------------
                  declare
                     Inner  : constant UI.Rect :=
                       (Page_R.x + 8, Page_R.y + 8,
                        UI.Sub_Clamp (Page_R.w, 16), UI.Sub_Clamp (Page_R.h, 16));
                     Card_H : constant Natural := 124;
                     Card_R : constant UI.Rect := (Inner.x, Inner.y, Inner.w, Card_H);
                     Raw_Y  : constant Natural := Inner.y + Card_H + 26;
                     Raw_R  : constant UI.Rect :=
                       (Inner.x, Raw_Y, Inner.w, UI.Sub_Clamp (Inner.h, Card_H + 26));
                     KY     : Natural := Card_R.y + 10;
                     Val_X  : constant Natural := Card_R.x + 92;
                     Val_W  : constant Natural := UI.Sub_Clamp (Card_R.w, 104);
                     Auth_S : constant String :=
                       "SPF: " & Auth_Label (T.Parsed.SPF) &
                       "   |   DKIM: " & Auth_Label (T.Parsed.DKIM) &
                       "   |   DMARC: " & Auth_Label (T.Parsed.DMARC);
                     Priv_S : constant String :=
                       Trim_Img (T.Parsed.Blocked_Trackers) & " trackers blocked, " &
                       Trim_Img (T.Parsed.Stripped_Scripts) & " scripts stripped, " &
                       Trim_Img (T.Parsed.Link_Count) & " links inspected";
                     Tot_H, End_Y : Natural := 0;
                  begin
                     V.Reader_Rect := Raw_R;
                     UI.Draw_Sunken_Box (C, Card_R, Colors.field, Colors);

                     UI.Draw_Emphasis_Text_Transparent (C, Card_R.x + 12, KY, "From:", Colors.muted);
                     UI.Draw_UI_Text_Transparent
                       (C, Val_X, KY,
                        UI.Fit_UI_Text
                          (T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & " <" &
                           T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len) & ">", Val_W),
                        Colors.text);
                     KY := KY + 20;

                     UI.Draw_Emphasis_Text_Transparent (C, Card_R.x + 12, KY, "To:", Colors.muted);
                     UI.Draw_UI_Text_Transparent
                       (C, Val_X, KY, UI.Fit_UI_Text (T.Parsed.To_Addr (1 .. T.Parsed.To_Addr_Len), Val_W),
                        Colors.text);
                     KY := KY + 20;

                     UI.Draw_Emphasis_Text_Transparent (C, Card_R.x + 12, KY, "Date:", Colors.muted);
                     UI.Draw_UI_Text_Transparent
                       (C, Val_X, KY, UI.Fit_UI_Text (T.Parsed.Date_Text (1 .. T.Parsed.Date_Len), Val_W),
                        Colors.text);
                     KY := KY + 20;

                     UI.Draw_Emphasis_Text_Transparent (C, Card_R.x + 12, KY, "Auth:", Colors.muted);
                     UI.Draw_Emphasis_Text_Transparent
                       (C, Val_X, KY, UI.Fit_UI_Text (Auth_S, Val_W),
                        (if T.Parsed.Verdict = CM.Verdict_Phishing then Colors.danger
                         elsif T.Parsed.Verdict = CM.Verdict_Verified then Colors.good
                         else Colors.text));
                     KY := KY + 20;

                     UI.Draw_Emphasis_Text_Transparent (C, Card_R.x + 12, KY, "Privacy:", Colors.muted);
                     UI.Draw_UI_Text_Transparent
                       (C, Val_X, KY, UI.Fit_UI_Text (Priv_S, Val_W), Colors.muted);

                     UI.Draw_Emphasis_Text_Transparent
                       (C, Inner.x + 2, Inner.y + Card_H + 6, "Raw Headers & Message Source", Colors.muted);
                     UI.Draw_Sunken_Box (C, Raw_R, Colors.field, Colors);

                     declare
                        Raw_T  : constant String := T.Raw_Source (1 .. T.Raw_Len);
                        Text_W : constant Natural := UI.Sub_Clamp (Raw_R.w, 36);
                        View_H : constant Natural := UI.Sub_Clamp (Raw_R.h, 16);
                     begin
                        Draw_Wrapped_Scrolled
                          (C, (Raw_R.x + 10, Raw_R.y + 8, Text_W, View_H),
                           Raw_T, Colors.text, Scroll_Y => 0, Line_H => 18,
                           Mono => True, Total_H => Tot_H, End_Y => End_Y, Draw => False);
                        V.Reader_Total_H := Tot_H;
                        V.Reader_View_H := View_H;
                        declare
                           Max_Scr : constant Natural := (if Tot_H > View_H then Tot_H - View_H else 0);
                        begin
                           if V.Reader_Scroll > Max_Scr then
                              V.Reader_Scroll := Max_Scr;
                           end if;
                           Draw_Wrapped_Scrolled
                             (C, (Raw_R.x + 10, Raw_R.y + 8, Text_W, View_H),
                              Raw_T, Colors.text, Scroll_Y => V.Reader_Scroll, Line_H => 18,
                              Mono => True, Total_H => Tot_H, End_Y => End_Y, Draw => True);
                           if Max_Scr > 0 then
                              W.Vertical_Scrollbar
                                (C, UI_St, Controls, ID_Reader_Scroll,
                                 (Raw_R.x + Raw_R.w - 18, Raw_R.y + 2, 16, UI.Sub_Clamp (Raw_R.h, 4)),
                                 Damage, Colors, 0, Max_Scr, V.Reader_Scroll, Res,
                                 pageSize => Positive'Max (1, View_H),
                                 wheelArea => Raw_R, wheelStep => 54);
                           end if;
                        end;
                     end;
                  end;
               else
                  ---------------------------------------------------------------
                  --  Message Tab: Clean Rendered Body + Attachments + Links Table
                  ---------------------------------------------------------------
                  declare
                     Inner         : constant UI.Rect :=
                       (Page_R.x + 6, Page_R.y + 6,
                        UI.Sub_Clamp (Page_R.w, 12), UI.Sub_Clamp (Page_R.h, 12));
                     Vis_Link_Rows : constant Natural := Natural'Min (T.Parsed.Link_Count, 4);
                     Links_H       : constant Natural :=
                       (if T.Parsed.Link_Count > 0 then 58 + Vis_Link_Rows * 24 else 0);
                     Bottom_Res    : constant Natural := (if Links_H > 0 then Links_H + 6 else 0);
                     Paper_H       : constant Natural :=
                       (if Inner.h > Bottom_Res + 60 then Inner.h - Bottom_Res else 80);
                     Paper_R       : constant UI.Rect := (Inner.x, Inner.y, Inner.w, Paper_H);
                  begin
                     V.Reader_Rect := Paper_R;
                     UI.Draw_Sunken_Box (C, Paper_R, Colors.field, Colors);

                     declare
                        Cur_Y : Natural := Paper_R.y + 12;
                        End_Y : Natural := Cur_Y;
                        Tot_H : Natural := 0;
                     begin
                        if T.Parsed.Verdict = CM.Verdict_Phishing then
                           declare
                              Warn_R : constant UI.Rect :=
                                (Paper_R.x + 14, Cur_Y, UI.Sub_Clamp (Paper_R.w, 28), 52);
                           begin
                              UI.Fill_Rect (C, Warn_R, Colors.panel);
                              UI.Stroke_Rect (C, Warn_R, Colors.danger, Colors.danger);
                              UI.Draw_Emphasis_Text_Transparent
                                (C, Warn_R.x + 12, Warn_R.y + 8,
                                 "PHISHING WARNING: " &
                                 UI.Fit_UI_Text (T.Parsed.Verdict_Reason (1 .. T.Parsed.Verdict_Len),
                                                 UI.Sub_Clamp (Warn_R.w, 168)),
                                 Colors.danger);
                              UI.Draw_UI_Text_Transparent
                                (C, Warn_R.x + 12, Warn_R.y + 28,
                                 UI.Fit_UI_Text
                                   ("Protected: links cannot launch apps or run scripts automatically.",
                                    UI.Sub_Clamp (Warn_R.w, 24)),
                                 Colors.text);
                              Cur_Y := Cur_Y + 62;
                           end;
                        end if;

                        declare
                           Reserve_Cards : constant Natural :=
                             (if T.Parsed.Invite.Present then 64 else 0) +
                             (if T.Parsed.Attachment_Count > 0 then 38 else 0);
                           Body_Avail : constant Natural :=
                             (if Paper_R.y + Paper_R.h > Cur_Y + Reserve_Cards + 16
                              then Paper_R.y + Paper_R.h - Cur_Y - Reserve_Cards - 16
                              else 60);
                           Body_Text : constant String := T.Parsed.Body_Text (1 .. T.Parsed.Body_Len);
                           Body_LH   : constant Positive := 21;
                           Text_W    : constant Natural := UI.Sub_Clamp (Paper_R.w, 44);
                        begin
                           Draw_Wrapped_Scrolled
                             (C, (Paper_R.x + 14, Cur_Y, Text_W, Body_Avail),
                              Body_Text, Colors.text, Scroll_Y => 0, Line_H => Body_LH,
                              Mono => False, Total_H => Tot_H, End_Y => End_Y, Draw => False);
                           V.Reader_Total_H := Tot_H;
                           V.Reader_View_H := Body_Avail;
                           declare
                              Max_Scr : constant Natural := (if Tot_H > Body_Avail then Tot_H - Body_Avail else 0);
                           begin
                              if V.Reader_Scroll > Max_Scr then
                                 V.Reader_Scroll := Max_Scr;
                              end if;
                              Draw_Wrapped_Scrolled
                                (C, (Paper_R.x + 14, Cur_Y, Text_W, Body_Avail),
                                 Body_Text, Colors.text, Scroll_Y => V.Reader_Scroll, Line_H => Body_LH,
                                 Mono => False, Total_H => Tot_H, End_Y => End_Y, Draw => True);
                              if Max_Scr > 0 then
                                 W.Vertical_Scrollbar
                                   (C, UI_St, Controls, ID_Reader_Scroll,
                                    (Paper_R.x + Paper_R.w - 20, Cur_Y, 16, Body_Avail),
                                    Damage, Colors, 0, Max_Scr, V.Reader_Scroll, Res,
                                    pageSize => Positive'Max (1, Body_Avail),
                                    wheelArea => Paper_R, wheelStep => Body_LH * 3);
                              end if;
                           end;
                           Cur_Y := Natural'Min (Paper_R.y + Paper_R.h - Reserve_Cards - 6, End_Y + 12);
                        end;

                        --  .ics Calendar Invite Card
                        if T.Parsed.Invite.Present and then Cur_Y + 52 <= Paper_R.y + Paper_R.h - 6 then
                           declare
                              Inv  : CM.ICS_Invite renames T.Parsed.Invite;
                              Card : constant UI.Rect := (Paper_R.x + 14, Cur_Y, UI.Sub_Clamp (Paper_R.w, 28), 50);
                              Acc_L : constant String := (if T.Invite_Added then "Accepted" else "Accept -> Calendar");
                              Acc_W : constant Natural := W.Button_Width (Acc_L);
                           begin
                              UI.Draw_Raised_Box (C, Card, Colors);
                              UI.Fill_Rect (C, (Card.x + 2, Card.y + 2, UI.Sub_Clamp (Card.w, 4), UI.Sub_Clamp (Card.h, 4)), Colors.face);
                              UI.Draw_Emphasis_Text_Transparent
                                (C, Card.x + 12, Card.y + 8,
                                 "Calendar Invite: " & Inv.Summary (1 .. Inv.Summary_Len), Colors.text);
                              UI.Draw_UI_Text_Transparent
                                (C, Card.x + 12, Card.y + 28,
                                 Inv.When_Text (1 .. Inv.When_Len) & "   |   " &
                                 Inv.Location (1 .. Inv.Location_Len), Colors.muted);
                              W.Button
                                (C, UI_St, Controls, ID_Btn_AcceptICS,
                                 (Card.x + UI.Sub_Clamp (Card.w, Acc_W + 12), Card.y + 11, Acc_W, 28),
                                 Damage, Colors, Acc_L, Res);
                              if Res.activated then
                                 MM.Accept_Selected_Invite (V.Model);
                                 Action := Action_State_Changed;
                              end if;
                              Cur_Y := Cur_Y + 58;
                           end;
                        end if;

                        --  Clickable Attachment Buttons -> isolated Per_Caller docs.app preview!
                        if T.Parsed.Attachment_Count > 0 and then Cur_Y + 28 <= Paper_R.y + Paper_R.h - 4 then
                           declare
                              AX : Natural := Paper_R.x + 14;
                           begin
                              for K in 1 .. T.Parsed.Attachment_Count loop
                                 declare
                                    Att   : CM.Attachment_Info renames T.Parsed.Attachments (K);
                                    Label : constant String :=
                                      "Preview: " & Att.Name (1 .. Att.Name_Len) & " (" & Format_Size (Att.Size_Bytes) & ")";
                                    AW    : constant Natural := W.Button_Width (Label);
                                    AID   : constant Ctl.Control_ID := ID_Attach_Base + Ctl.Control_ID (K - 1);
                                 begin
                                    exit when AX + AW > Paper_R.x + Paper_R.w - 14;
                                    W.Button (C, UI_St, Controls, AID, (AX, Cur_Y, AW, 26), Damage, Colors, Label, Res);
                                    if Res.activated then
                                       V.Preview_Attach_Idx := K;
                                       Action := Action_Preview_Attachment;
                                    end if;
                                    AX := AX + AW + 8;
                                 end;
                              end loop;
                           end;
                        end if;
                     end;

                     --  Spreadsheet-style Embedded Links Inspector Table
                     if Links_H > 0 then
                        declare
                           LY         : constant Natural := Paper_R.y + Paper_R.h + 6;
                           LR         : constant UI.Rect := (Inner.x, LY, Inner.w, Links_H);
                           Row_H      : constant Natural := 24;
                           Hdr_Bar_H  : constant Natural := 30;
                           Col_Hdr_H  : constant Natural := 24;
                           Need_LSB   : constant Boolean := T.Parsed.Link_Count > Vis_Link_Rows;
                           SB_W       : constant Natural := (if Need_LSB then 16 else 0);
                           Inner_W    : constant Natural := UI.Sub_Clamp (LR.w, 4 + SB_W);
                           Col_Risk_W : constant Natural := 92;
                           Col_Lbl_W  : constant Natural := Natural'Min (136, UI.Sub_Clamp (Inner_W, Col_Risk_W + 110));
                           Col_URL_W  : constant Natural := UI.Sub_Clamp (Inner_W, Col_Risk_W + Col_Lbl_W);
                           Col1_X     : constant Natural := LR.x + 2;
                           Col2_X     : constant Natural := Col1_X + Col_Risk_W;
                           Col3_X     : constant Natural := Col2_X + Col_Lbl_W;
                           Btn_Copy_W : constant Natural := W.Button_Width ("Copy URL");
                           Risky_Cnt  : Natural := 0;
                           Max_L_Scr  : constant Natural :=
                             (if T.Parsed.Link_Count > Vis_Link_Rows
                              then T.Parsed.Link_Count - Vis_Link_Rows else 0);
                           Sel_Link   : constant MM.Link_Index :=
                             (if V.Model.Selected_Link in 1 .. MM.Link_Count_Type (T.Parsed.Link_Count)
                              then V.Model.Selected_Link else 1);
                        begin
                           V.Links_Rect := LR;
                           if V.Links_Scroll > Max_L_Scr then
                              V.Links_Scroll := Max_L_Scr;
                           end if;
                           for K in 1 .. T.Parsed.Link_Count loop
                              if T.Parsed.Links (K).Risk in CM.Risk_Punycode_Homograph
                                                          | CM.Risk_Domain_Mismatch
                                                          | CM.Risk_Lookalike_Spoof
                                                          | CM.Risk_Dangerous_Scheme
                              then
                                 Risky_Cnt := Risky_Cnt + 1;
                              end if;
                           end loop;

                           UI.Draw_Sunken_Box (C, LR, Colors.field, Colors);
                           if Risky_Cnt > 0 then
                              UI.Stroke_Rect (C, LR, Colors.danger, Colors.danger);
                           end if;

                           --  Top strip: Title on left (strictly clamped), Copy URL button on right
                           UI.Fill_Rect (C, (LR.x + 2, LR.y + 2, UI.Sub_Clamp (LR.w, 4), Hdr_Bar_H), Colors.panel);
                           declare
                              Title_S : constant String :=
                                "Embedded Links (" & Trim_Img (T.Parsed.Link_Count) & ")" &
                                (if Risky_Cnt > 0 then " -- " & Trim_Img (Risky_Cnt) & " suspicious" else "");
                              Title_Max : constant Natural := UI.Sub_Clamp (LR.w, Btn_Copy_W + 26);
                              Title_Col : constant UI.Color :=
                                (if Risky_Cnt > 0 then Colors.danger else Colors.text);
                           begin
                              UI.Draw_Emphasis_Text_Transparent
                                (C, LR.x + 10, LR.y + 8, UI.Fit_UI_Text (Title_S, Title_Max), Title_Col);
                           end;

                           W.Button
                             (C, UI_St, Controls, ID_Btn_CopyURL,
                              (LR.x + UI.Sub_Clamp (LR.w, Btn_Copy_W + 6), LR.y + 4, Btn_Copy_W, 24),
                              Damage, Colors, "Copy URL", Res);
                           if Res.activated then
                              MM.Copy_Selected_Link (V.Model);
                              Action := Action_Copy_URL;
                           end if;

                           --  Column headers row
                           declare
                              CH_Y : constant Natural := LR.y + 2 + Hdr_Bar_H;
                              TY   : constant Natural := CH_Y + (Col_Hdr_H - UI.UI_Text_Height) / 2;
                           begin
                              UI.Fill_Rect (C, (LR.x + 2, CH_Y - 1, UI.Sub_Clamp (LR.w, 4), 1), Colors.edge);
                              UI.Fill_Rect (C, (LR.x + 2, CH_Y, UI.Sub_Clamp (LR.w, 4), Col_Hdr_H), Colors.face);
                              UI.Draw_Emphasis_Text_Transparent (C, Col1_X + 8, TY, "Risk", Colors.muted);
                              UI.Fill_Rect (C, (Col2_X, CH_Y, 1, Col_Hdr_H), Colors.edge);
                              UI.Draw_Emphasis_Text_Transparent (C, Col2_X + 8, TY, "Label", Colors.muted);
                              UI.Fill_Rect (C, (Col3_X, CH_Y, 1, Col_Hdr_H), Colors.edge);
                              UI.Draw_Emphasis_Text_Transparent (C, Col3_X + 8, TY, "Destination URL", Colors.muted);
                              UI.Fill_Rect (C, (LR.x + 2, CH_Y + Col_Hdr_H - 1, UI.Sub_Clamp (LR.w, 4), 1), Colors.edge);
                           end;

                           --  Spreadsheet rows (clickable)
                           declare
                              Rows_Y : constant Natural := LR.y + 2 + Hdr_Bar_H + Col_Hdr_H;
                           begin
                              for R_Off in 0 .. Vis_Link_Rows - 1 loop
                                 declare
                                    L_Idx : constant Positive := V.Links_Scroll + R_Off + 1;
                                 begin
                                    exit when L_Idx > T.Parsed.Link_Count;
                                    declare
                                       L      : CM.Inspected_Link renames T.Parsed.Links (L_Idx);
                                       RY     : constant Natural := Rows_Y + R_Off * Row_H;
                                       Row_R  : constant UI.Rect := (Col1_X, RY, Inner_W, Row_H);
                                       Is_Sel : constant Boolean := MM.Link_Index (L_Idx) = Sel_Link;
                                       Is_Bad : constant Boolean :=
                                         L.Risk in CM.Risk_Punycode_Homograph
                                                 | CM.Risk_Domain_Mismatch
                                                 | CM.Risk_Lookalike_Spoof
                                                 | CM.Risk_Dangerous_Scheme;
                                       Bg_C   : constant UI.Color :=
                                         (if Is_Sel then Colors.selection
                                          elsif R_Off mod 2 = 1 then Colors.panel
                                          else Colors.field);
                                       Risk_C : constant UI.Color :=
                                         (if Is_Sel then Colors.selectionText
                                          elsif Is_Bad then Colors.danger
                                          elsif L.Risk = CM.Risk_Safe_Match then Colors.good
                                          else Colors.muted);
                                       Text_C : constant UI.Color :=
                                         (if Is_Sel then Colors.selectionText else Colors.text);
                                       Lbl_S  : constant String :=
                                         (if L.Display_Len > 0 then L.Display (1 .. L.Display_Len) else "(link)");
                                       TY     : constant Natural := RY + (Row_H - UI.UI_Text_Height) / 2;
                                    begin
                                       Ctl.Add_Surface
                                         (Controls, ID_Link_Row_Base + Ctl.Control_ID (L_Idx - 1), Row_R);
                                       UI.Fill_Rect (C, Row_R, Bg_C);

                                       if Is_Bad then
                                          UI.Draw_Emphasis_Text_Transparent
                                            (C, Col1_X + 8, TY,
                                             UI.Fit_UI_Text (Short_Risk_Label (L.Risk), UI.Sub_Clamp (Col_Risk_W, 12)),
                                             Risk_C);
                                       else
                                          UI.Draw_UI_Text_Transparent
                                            (C, Col1_X + 8, TY,
                                             UI.Fit_UI_Text (Short_Risk_Label (L.Risk), UI.Sub_Clamp (Col_Risk_W, 12)),
                                             Risk_C);
                                       end if;

                                       UI.Fill_Rect (C, (Col2_X, RY, 1, Row_H), Colors.edge);
                                       UI.Draw_UI_Text_Transparent
                                         (C, Col2_X + 8, TY,
                                          UI.Fit_UI_Text (Lbl_S, UI.Sub_Clamp (Col_Lbl_W, 12)), Text_C);

                                       UI.Fill_Rect (C, (Col3_X, RY, 1, Row_H), Colors.edge);
                                       UI.Draw_UI_Text_Transparent
                                         (C, Col3_X + 8, TY,
                                          UI.Fit_UI_Text (L.Target (1 .. L.Target_Len), UI.Sub_Clamp (Col_URL_W, 14)),
                                          Text_C);

                                       UI.Fill_Rect (C, (Col1_X, RY + Row_H - 1, Inner_W, 1), Colors.edge);
                                    end;
                                 end;
                              end loop;

                              if Need_LSB then
                                 W.Vertical_Scrollbar
                                   (C, UI_St, Controls, ID_Links_Scroll,
                                    (LR.x + LR.w - SB_W - 2, Rows_Y, SB_W, Vis_Link_Rows * Row_H),
                                    Damage, Colors, 0, Max_L_Scr, V.Links_Scroll, Res,
                                    pageSize => Vis_Link_Rows,
                                    wheelArea => LR, wheelStep => 1);
                              end if;
                           end;
                        end;
                     end if;
                  end;
               end if;
            end;
         else
            --  Empty / Welcome screen with concise prompt & Add Account button
            UI.Draw_Sunken_Box (C, Pane, Colors.field, Colors);
            if V.Model.Account_Count = 0 and then V.Model.Thread_Count = 0 then
               declare
                  Add_W : constant Natural := W.Button_Width ("Add Account...");
               begin
                  UI.Draw_Emphasis_Text_Transparent
                    (C, Pane.x + 28, Pane.y + 30, "Welcome to CuBit Mail", Colors.text);
                  UI.Draw_UI_Text_Transparent
                    (C, Pane.x + 28, Pane.y + 56, "No email accounts configured yet.", Colors.muted);

                  W.Button (C, UI_St, Controls, ID_Btn_WelcomeAcc,
                            (Pane.x + 28, Pane.y + 88, Add_W, 30),
                            Damage, Colors, "Add Account...", Res);
                  if Res.activated then
                     Open_Account_Modal (V, 0);
                  end if;
               end;
            else
               UI.Draw_UI_Text_Transparent (C, Pane.x + 24, Pane.y + 24, "Select a message to read.", Colors.muted);
            end if;
         end if;
      end;

      -----------------------------------------------------------------------
      --  5. Bottom Status Line
      -----------------------------------------------------------------------
      declare
         SR   : constant UI.Rect := (Bounds.x, Bounds.y + UI.Sub_Clamp (Bounds.h, Status_H), Bounds.w, Status_H);
         Line : SL.Line;
         Right_Text : constant String :=
           (if V.Model.Account_Count = 0 then "No accounts configured"
            elsif V.Model.Sync_In_Flight then "Syncing..."
            else "Synced " & Trim_Img (V.Model.Synced_Secs_Ago) & "s ago | " &
                 Trim_Img (Natural (MM.Total_Unread (V.Model))) & " unread");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_J, "next");
         SL.Add_Hint (Line, Chord_K, "prev");
         SL.Add_Hint (Line, Chord_E, "archive");
         SL.Add_Hint (Line, Chord_C, "compose");
         SL.Draw (C, SR, Colors, V.Model.Status_Note (1 .. V.Model.Status_Len), Line, Right_Text);
      end;

      if not UI_St.pointer.enabled
        and then not Menus.Is_Open (V.Menu_State)
        and then Menus.Hot_Title (V.Menu_State) /= 0
      then
         Menus.Dismiss (V.Menu_State);
      end if;

      Menus.Draw
        (C, Controls, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Render active modal overlay last so it captures all pointer controls
      case V.Active_Modal is
         when Modal_None =>
            TT.Draw (C, V.Tip, V.Tips, Bounds, Colors);
         when Modal_Account =>
            declare
               Mod_Act : Host_Action := Action_None;
            begin
               Render_Account_Modal (V, C, UI_St, Controls, Bounds, Damage, Colors, Mod_Act);
               if Mod_Act /= Action_None then
                  Action := Mod_Act;
               end if;
            end;
         when Modal_Contact =>
            declare
               Mod_Act : Host_Action := Action_None;
            begin
               Render_Contact_Modal (V, C, UI_St, Controls, Bounds, Damage, Colors, Mod_Act);
               if Mod_Act /= Action_None then
                  Action := Mod_Act;
               end if;
            end;
         when Modal_Preview =>
            Render_Preview_Modal (V, C, UI_St, Controls, Bounds, Damage, Colors);
      end case;
   end Render;

   ---------------------------------------------------------------------------
   --  Keyboard, Text, Wheel & Pointer Handling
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

      --  Modal keyboard handling (Escape, Tab/Shift+Tab, Enter, Backspace/Delete)
      if V.Active_Modal /= Modal_None then
         if K = CuBit.Keys.Escape then
            if V.Active_Modal = Modal_Preview then
               MM.Close_Attachment_Preview (V.Model);
            end if;
            V.Active_Modal := Modal_None;
            V.Focus := Focus_None;
            Handled := True;
            return;
         end if;

         if V.Active_Modal = Modal_Account then
            if K = CuBit.Keys.Tab then
               if Mods (CuBit.Keys.Shift) then
                  V.Focus :=
                    (case V.Focus is
                        when Focus_Acc_Name      => Focus_Acc_Pass,
                        when Focus_Acc_Addr      => Focus_Acc_Name,
                        when Focus_Acc_User      => Focus_Acc_Addr,
                        when Focus_Acc_IMAP_Host => Focus_Acc_User,
                        when Focus_Acc_IMAP_Port => Focus_Acc_IMAP_Host,
                        when Focus_Acc_SMTP_Host => Focus_Acc_IMAP_Port,
                        when Focus_Acc_SMTP_Port => Focus_Acc_SMTP_Host,
                        when others              => Focus_Acc_SMTP_Port);
               else
                  V.Focus :=
                    (case V.Focus is
                        when Focus_Acc_Name      => Focus_Acc_Addr,
                        when Focus_Acc_Addr      => Focus_Acc_User,
                        when Focus_Acc_User      => Focus_Acc_IMAP_Host,
                        when Focus_Acc_IMAP_Host => Focus_Acc_IMAP_Port,
                        when Focus_Acc_IMAP_Port => Focus_Acc_SMTP_Host,
                        when Focus_Acc_SMTP_Host => Focus_Acc_SMTP_Port,
                        when Focus_Acc_SMTP_Port => Focus_Acc_Pass,
                        when others              => Focus_Acc_Name);
               end if;
               Handled := True;
               return;
            elsif K = CuBit.Keys.Enter then
               Commit_Account_Modal (V, Action);
               Handled := True;
               return;
            elsif K in CuBit.Keys.Backspace | CuBit.Keys.Delete then
               case V.Focus is
                  when Focus_Acc_Name =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Acc_Name_Edit, Chg);
                     else LE.Delete_Forward (V.Acc_Name_Edit, Chg); end if;
                  when Focus_Acc_Addr =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Acc_Addr_Edit, Chg);
                     else LE.Delete_Forward (V.Acc_Addr_Edit, Chg); end if;
                  when Focus_Acc_User =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Acc_User_Edit, Chg);
                     else LE.Delete_Forward (V.Acc_User_Edit, Chg); end if;
                  when Focus_Acc_IMAP_Host =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Acc_IMAP_Edit, Chg);
                     else LE.Delete_Forward (V.Acc_IMAP_Edit, Chg); end if;
                  when Focus_Acc_IMAP_Port =>
                     if K = CuBit.Keys.Backspace then PE.Backspace (V.Acc_IPort_Edit, Chg);
                     else PE.Delete_Forward (V.Acc_IPort_Edit, Chg); end if;
                  when Focus_Acc_SMTP_Host =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Acc_SMTP_Edit, Chg);
                     else LE.Delete_Forward (V.Acc_SMTP_Edit, Chg); end if;
                  when Focus_Acc_SMTP_Port =>
                     if K = CuBit.Keys.Backspace then PE.Backspace (V.Acc_SPort_Edit, Chg);
                     else PE.Delete_Forward (V.Acc_SPort_Edit, Chg); end if;
                  when Focus_Acc_Pass =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Acc_Pass_Edit, Chg);
                     else LE.Delete_Forward (V.Acc_Pass_Edit, Chg); end if;
                  when others => null;
               end case;
               Handled := True;
               return;
            end if;
            Handled := True;
            return;

         elsif V.Active_Modal = Modal_Contact then
            if K = CuBit.Keys.Tab then
               V.Focus :=
                 (case V.Focus is
                     when Focus_Ctc_Name  => Focus_Ctc_Email,
                     when Focus_Ctc_Email => Focus_Ctc_Org,
                     when Focus_Ctc_Org   => Focus_Ctc_Note,
                     when others          => Focus_Ctc_Name);
               Handled := True;
               return;
            elsif K = CuBit.Keys.Enter then
               Commit_Contact_Modal (V, Action);
               Handled := True;
               return;
            elsif K in CuBit.Keys.Backspace | CuBit.Keys.Delete then
               case V.Focus is
                  when Focus_Ctc_Name =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Ctc_Name_Edit, Chg);
                     else LE.Delete_Forward (V.Ctc_Name_Edit, Chg); end if;
                  when Focus_Ctc_Email =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Ctc_Email_Edit, Chg);
                     else LE.Delete_Forward (V.Ctc_Email_Edit, Chg); end if;
                  when Focus_Ctc_Org =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Ctc_Org_Edit, Chg);
                     else LE.Delete_Forward (V.Ctc_Org_Edit, Chg); end if;
                  when Focus_Ctc_Note =>
                     if K = CuBit.Keys.Backspace then LE.Backspace (V.Ctc_Note_Edit, Chg);
                     else LE.Delete_Forward (V.Ctc_Note_Edit, Chg); end if;
                  when others => null;
               end case;
               Handled := True;
               return;
            end if;
            Handled := True;
            return;
         else
            --  Modal_Preview
            if K = CuBit.Keys.Enter then
               MM.Close_Attachment_Preview (V.Model);
               V.Active_Modal := Modal_None;
            end if;
            Handled := True;
            return;
         end if;
      end if;

      --  Menu chord dispatch when no text box is focused
      if V.Focus = Focus_None then
         declare
            M_Def  : constant Menus.Model := Build_Menu_Model (V);
            Cmd    : Natural := 0;
            M_Hand : Boolean := False;
         begin
            Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
            if M_Hand then
               case Cmd is
                  when CMD_COMPOSE   => V.Model.Active_Mode := MM.Mode_Compose; V.Focus := Focus_Compose_To; Action := Action_State_Changed;
                  when CMD_REPLY     => Open_Reply_Compose (V, Reply_All => False); Action := Action_State_Changed;
                  when CMD_REPLY_ALL => Open_Reply_Compose (V, Reply_All => True); Action := Action_State_Changed;
                  when CMD_FORWARD   => Open_Forward_Compose (V); Action := Action_State_Changed;
                  when CMD_SYNC      =>
                     if V.Model.Account_Count = 0 then Open_Account_Modal (V, MM.No_Account);
                     else Action := Action_Sync; end if;
                  when CMD_ACCOUNTS  => Open_Account_Modal (V, MM.No_Account);
                  when CMD_CLOSE     => Action := Action_Close;
                  when CMD_ARCHIVE   => MM.Archive_Selected (V.Model); Action := Action_Save_State;
                  when CMD_DELETE    => MM.Delete_Selected (V.Model); Action := Action_Save_State;
                  when CMD_STAR      => MM.Toggle_Star_Selected (V.Model); Action := Action_Save_State;
                  when CMD_TODO      => MM.Push_Selected_To_Notes (V.Model); Action := Action_State_Changed;
                  when CMD_CALENDAR  => MM.Accept_Selected_Invite (V.Model); Action := Action_State_Changed;
                  when CMD_CONTACTS  =>
                     V.Model.Active_Mode :=
                       (if V.Model.Active_Mode = MM.Mode_Contacts then MM.Mode_Mail else MM.Mode_Contacts);
                     Action := Action_State_Changed;
                  when CMD_ALERTS    => MM.Toggle_Alerts (V.Model); Action := Action_State_Changed;
                  when others        => null;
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

      --  Multi-line Compose Body navigation & Enter
      if V.Focus = Focus_Compose_Body then
         if K = CuBit.Keys.Enter then
            Insert_Compose_Char (V, ASCII.LF, Chg);
            Handled := True;
            if Chg then Action := Action_State_Changed; end if;
            return;
         elsif K = CuBit.Keys.Left then
            if V.Comp_Body_Cursor > 0 then V.Comp_Body_Cursor := V.Comp_Body_Cursor - 1; end if;
            Handled := True;
            return;
         elsif K = CuBit.Keys.Right then
            if V.Comp_Body_Cursor < V.Comp_Body_Len then V.Comp_Body_Cursor := V.Comp_Body_Cursor + 1; end if;
            Handled := True;
            return;
         elsif K = CuBit.Keys.Home then
            V.Comp_Body_Cursor := 0;
            Handled := True;
            return;
         elsif K = CuBit.Keys.End_Key then
            V.Comp_Body_Cursor := V.Comp_Body_Len;
            Handled := True;
            return;
         end if;
      end if;

      if (K = CuBit.Keys.Backspace or else K = CuBit.Keys.Delete) and then V.Focus /= Focus_None then
         case V.Focus is
            when Focus_Search =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Search_Edit, Chg);
               else LE.Delete_Forward (V.Search_Edit, Chg); end if;
               if Chg then MM.Set_Search (V.Model, LE.Content (V.Search_Edit)); end if;
            when Focus_Compose_To =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Comp_To_Edit, Chg);
               else LE.Delete_Forward (V.Comp_To_Edit, Chg); end if;
            when Focus_Compose_Subj =>
               if K = CuBit.Keys.Backspace then LE.Backspace (V.Comp_Subj, Chg);
               else LE.Delete_Forward (V.Comp_Subj, Chg); end if;
            when Focus_Compose_Body =>
               if K = CuBit.Keys.Backspace then Backspace_Compose_Body (V, Chg);
               else Delete_Compose_Body (V, Chg); end if;
            when others =>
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

      --  Reader scrolling with PageUp/PageDown/Up/Down when unfocused in Mail mode
      if V.Focus = Focus_None and then V.Model.Active_Mode = MM.Mode_Mail then
         declare
            Max_Scr : constant Natural :=
              (if V.Reader_Total_H > V.Reader_View_H then V.Reader_Total_H - V.Reader_View_H else 0);
            Step    : constant Natural := Natural'Max (42, (if V.Reader_View_H > 40 then V.Reader_View_H - 40 else 80));
         begin
            if K = CuBit.Keys.Page_Down then
               V.Reader_Scroll := Natural'Min (Max_Scr, V.Reader_Scroll + Step);
               Handled := True;
               return;
            elsif K = CuBit.Keys.Page_Up then
               V.Reader_Scroll := (if V.Reader_Scroll > Step then V.Reader_Scroll - Step else 0);
               Handled := True;
               return;
            elsif K = CuBit.Keys.Down then
               MM.Step_Thread (V.Model, 1);
               Handled := True;
               Action := Action_State_Changed;
               return;
            elsif K = CuBit.Keys.Up then
               MM.Step_Thread (V.Model, -1);
               Handled := True;
               Action := Action_State_Changed;
               return;
            end if;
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
            Action := Action_Save_State;
         elsif K = CuBit.Keys.S then
            MM.Toggle_Star_Selected (V.Model);
            Handled := True;
            Action := Action_Save_State;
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
         elsif K = CuBit.Keys.R then
            Open_Reply_Compose (V, Reply_All => Mods (CuBit.Keys.Shift));
            Handled := True;
            Action := Action_State_Changed;
         elsif K = CuBit.Keys.F then
            Open_Forward_Compose (V);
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
         when Focus_Compose_To =>
            LE.Insert (V.Comp_To_Edit, [1 => Ch], Chg);
         when Focus_Compose_Subj =>
            LE.Insert (V.Comp_Subj, [1 => Ch], Chg);
         when Focus_Compose_Body =>
            Insert_Compose_Char (V, Ch, Chg);
         when Focus_Acc_Name =>
            LE.Insert (V.Acc_Name_Edit, [1 => Ch], Chg);
         when Focus_Acc_Addr =>
            LE.Insert (V.Acc_Addr_Edit, [1 => Ch], Chg);
         when Focus_Acc_User =>
            LE.Insert (V.Acc_User_Edit, [1 => Ch], Chg);
         when Focus_Acc_IMAP_Host =>
            LE.Insert (V.Acc_IMAP_Edit, [1 => Ch], Chg);
         when Focus_Acc_IMAP_Port =>
            if Ch in '0' .. '9' then PE.Insert (V.Acc_IPort_Edit, [1 => Ch], Chg); end if;
         when Focus_Acc_SMTP_Host =>
            LE.Insert (V.Acc_SMTP_Edit, [1 => Ch], Chg);
         when Focus_Acc_SMTP_Port =>
            if Ch in '0' .. '9' then PE.Insert (V.Acc_SPort_Edit, [1 => Ch], Chg); end if;
         when Focus_Acc_Pass =>
            LE.Insert (V.Acc_Pass_Edit, [1 => Ch], Chg);
         when Focus_Ctc_Name =>
            LE.Insert (V.Ctc_Name_Edit, [1 => Ch], Chg);
         when Focus_Ctc_Email =>
            LE.Insert (V.Ctc_Email_Edit, [1 => Ch], Chg);
         when Focus_Ctc_Org =>
            LE.Insert (V.Ctc_Org_Edit, [1 => Ch], Chg);
         when Focus_Ctc_Note =>
            LE.Insert (V.Ctc_Note_Edit, [1 => Ch], Chg);
         when Focus_None =>
            null;
      end case;
      Handled := Chg;
   end Handle_Text;

   procedure Paste_Text
     (V       : in out View_State;
      Text    : String;
      Handled : out Boolean)
   is
      Any_Chg : Boolean := False;
      One     : Boolean := False;
   begin
      Handled := False;
      if V.Focus = Focus_None or else Text'Length = 0 then
         return;
      end if;
      for Ch of Text loop
         if Ch in ' ' .. '~' then
            Handle_Text (V, Ch, One);
            if One then Any_Chg := True; end if;
         elsif Ch = ASCII.LF and then V.Focus = Focus_Compose_Body then
            Insert_Compose_Char (V, ASCII.LF, One);
            if One then Any_Chg := True; end if;
         end if;
      end loop;
      Handled := Any_Chg;
   end Paste_Text;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Handled : out Boolean)
   is
   begin
      Handled := False;
      if V.Active_Modal /= Modal_None or else Delta_Y = 0 then
         return;
      end if;
      if Point_In (V.Links_Rect, X, Y)
        and then V.Model.Selected_Thread in 1 .. V.Model.Thread_Count
        and then V.Model.Threads (V.Model.Selected_Thread).Parsed.Link_Count > 4
      then
         declare
            Max_L : constant Natural :=
              V.Model.Threads (V.Model.Selected_Thread).Parsed.Link_Count - 4;
            Next  : constant Integer := Integer (V.Links_Scroll) - Delta_Y;
         begin
            V.Links_Scroll := Natural (Integer'Max (0, Integer'Min (Integer (Max_L), Next)));
            Handled := True;
         end;
      elsif Point_In (V.Reader_Rect, X, Y) and then V.Reader_Total_H > V.Reader_View_H then
         declare
            Max_S : constant Natural := V.Reader_Total_H - V.Reader_View_H;
            Next  : constant Integer := Integer (V.Reader_Scroll) - Delta_Y * 42;
         begin
            V.Reader_Scroll := Natural (Integer'Max (0, Integer'Min (Integer (Max_S), Next)));
            Handled := True;
         end;
      elsif Point_In (V.List_Rect, X, Y) and then V.List_Total_H > V.List_View_H then
         declare
            Max_S : constant Natural := V.List_Total_H - V.List_View_H;
            Next  : constant Integer := Integer (V.List_Scroll) - Delta_Y * 70;
         begin
            V.List_Scroll := Natural (Integer'Max (0, Integer'Min (Integer (Max_S), Next)));
            Handled := True;
         end;
      end if;
   end Handle_Wheel;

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

      --  Modal focus switching
      if V.Active_Modal /= Modal_None then
         if Act /= Ctl.Pointer_Press then
            return;
         end if;
         case Hit is
            when ID_Acc_Name  => V.Focus := Focus_Acc_Name;      Handled := True;
            when ID_Acc_Addr  => V.Focus := Focus_Acc_Addr;      Handled := True;
            when ID_Acc_User  => V.Focus := Focus_Acc_User;      Handled := True;
            when ID_Acc_IMAP  => V.Focus := Focus_Acc_IMAP_Host; Handled := True;
            when ID_Acc_IPort => V.Focus := Focus_Acc_IMAP_Port; Handled := True;
            when ID_Acc_SMTP  => V.Focus := Focus_Acc_SMTP_Host; Handled := True;
            when ID_Acc_SPort => V.Focus := Focus_Acc_SMTP_Port; Handled := True;
            when ID_Acc_Pass  => V.Focus := Focus_Acc_Pass;      Handled := True;
            when ID_Ctc_Name  => V.Focus := Focus_Ctc_Name;      Handled := True;
            when ID_Ctc_Email => V.Focus := Focus_Ctc_Email;     Handled := True;
            when ID_Ctc_Org   => V.Focus := Focus_Ctc_Org;       Handled := True;
            when ID_Ctc_Note  => V.Focus := Focus_Ctc_Note;      Handled := True;
            when others       => null;
         end case;
         return;
      end if;

      if Menus.Is_Open (V.Menu_State)
        or else Menus.Is_Menu_Control (ID_MENU_BASE, Hit)
        or else Menus.Hot_Title (V.Menu_State) /= 0
      then
         declare
            M_Def   : constant Menus.Model := Build_Menu_Model (V);
            Old_Hot : constant Natural := Menus.Hot_Title (V.Menu_State);
            Cmd     : Natural := 0;
            M_Hand  : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, M_Def, Controls, ID_MENU_BASE, Hit, Act, Cmd, M_Hand);
            if Old_Hot /= Menus.Hot_Title (V.Menu_State) then
               Handled := True;
            end if;
            if M_Hand then
               case Cmd is
                  when CMD_COMPOSE   => V.Model.Active_Mode := MM.Mode_Compose; V.Focus := Focus_Compose_To; Host_Act := Action_State_Changed;
                  when CMD_REPLY     => Open_Reply_Compose (V, Reply_All => False); Host_Act := Action_State_Changed;
                  when CMD_REPLY_ALL => Open_Reply_Compose (V, Reply_All => True); Host_Act := Action_State_Changed;
                  when CMD_FORWARD   => Open_Forward_Compose (V); Host_Act := Action_State_Changed;
                  when CMD_SYNC      =>
                     if V.Model.Account_Count = 0 then Open_Account_Modal (V, MM.No_Account);
                     else Host_Act := Action_Sync; end if;
                  when CMD_ACCOUNTS  => Open_Account_Modal (V, MM.No_Account);
                  when CMD_CLOSE     => Host_Act := Action_Close;
                  when CMD_ARCHIVE   => MM.Archive_Selected (V.Model); Host_Act := Action_Save_State;
                  when CMD_DELETE    => MM.Delete_Selected (V.Model); Host_Act := Action_Save_State;
                  when CMD_STAR      => MM.Toggle_Star_Selected (V.Model); Host_Act := Action_Save_State;
                  when CMD_TODO      => MM.Push_Selected_To_Notes (V.Model); Host_Act := Action_State_Changed;
                  when CMD_CALENDAR  => MM.Accept_Selected_Invite (V.Model); Host_Act := Action_State_Changed;
                  when CMD_CONTACTS  =>
                     V.Model.Active_Mode :=
                       (if V.Model.Active_Mode = MM.Mode_Contacts then MM.Mode_Mail else MM.Mode_Contacts);
                     Host_Act := Action_State_Changed;
                  when CMD_ALERTS    => MM.Toggle_Alerts (V.Model); Host_Act := Action_State_Changed;
                  when others        => null;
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
      elsif Hit = ID_Btn_AuthDetails then
         V.Model.Show_Source := not V.Model.Show_Source;
         V.Reader_Scroll := 0;
         Handled := True;
         Host_Act := Action_State_Changed;
      elsif Hit = ID_Comp_To then
         V.Focus := Focus_Compose_To; Handled := True;
      elsif Hit = ID_Comp_Subj then
         V.Focus := Focus_Compose_Subj; Handled := True;
      elsif Hit = ID_Comp_Body then
         V.Focus := Focus_Compose_Body; Handled := True;
      elsif Hit in ID_Box_Base .. ID_Box_Base + Ctl.Control_ID (MM.Mailbox_Kind'Pos (MM.Mailbox_Kind'Last)) then
         V.Focus := Focus_None;
         V.List_Scroll := 0;
         MM.Select_Mailbox (V.Model, MM.Mailbox_Kind'Val (Control_Offset (Hit, ID_Box_Base)));
         Handled := True;
         Host_Act := Action_State_Changed;
      elsif Hit in ID_Acc_Row_Base .. ID_Acc_Row_Base + Ctl.Control_ID (MM.Max_Accounts - 1) then
         declare
            Idx : constant MM.Account_Index :=
              MM.Account_Index (Control_Offset (Hit, ID_Acc_Row_Base) + 1);
         begin
            if Idx <= V.Model.Account_Count then
               V.Model.Active_Account := Idx;
               Open_Account_Modal (V, Idx);
               Handled := True;
            end if;
         end;
      elsif Hit in ID_Thread_Base .. ID_Thread_Base + Ctl.Control_ID (MM.Max_Messages - 1) then
         declare
            Pos : constant MM.Visible_Index :=
              MM.Visible_Index (Control_Offset (Hit, ID_Thread_Base) + 1);
         begin
            if Pos <= V.Model.Visible_Count
              and then V.Model.Visible_IDs (Pos) in 1 .. V.Model.Thread_Count
            then
               V.Focus := Focus_None;
               MM.Select_Thread (V.Model, V.Model.Visible_IDs (Pos));
               Handled := True;
               Host_Act := Action_State_Changed;
            end if;
         end;
      elsif Hit in ID_Contact_Base .. ID_Contact_Base + Ctl.Control_ID (MM.Max_Contacts - 1) then
         declare
            Idx : constant MM.Contact_Index :=
              MM.Contact_Index (Control_Offset (Hit, ID_Contact_Base) + 1);
         begin
            if Idx <= V.Model.Contact_Count then
               V.Focus := Focus_None;
               V.Model.Selected_Contact := Idx;
               Handled := True;
               Host_Act := Action_State_Changed;
            end if;
         end;
      elsif Hit in ID_Link_Row_Base .. ID_Link_Row_Base + Ctl.Control_ID (CM.Max_Links - 1) then
         declare
            Idx : constant MM.Link_Index :=
              MM.Link_Index (Control_Offset (Hit, ID_Link_Row_Base) + 1);
         begin
            if V.Model.Selected_Thread in 1 .. V.Model.Thread_Count
              and then Idx <= MM.Link_Count_Type (V.Model.Threads (V.Model.Selected_Thread).Parsed.Link_Count)
            then
               V.Model.Selected_Link := Idx;
               Handled := True;
               Host_Act := Action_State_Changed;
            end if;
         end;
      end if;
   end Handle_Pointer;

end Mail_View;
