------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Alloy 3D-beveled 2-pane UI implementation for CuBit Signal (signal.app):
--    - Focused 2-pane default (Conversations + Active Chat Thread)
--    - Toggleable Desktop Notifications (`Alerts: On` / `Alerts: Off`)
--    - Collapsible `About` drawer (Security 60-digit Safety Number / Link QR / Credits)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Signal;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;

package body Signal_View is
   package UI      renames CuBit.UI;
   package Ctrls   renames CuBit.UI.Controls;
   package Menus   renames CuBit.UI.Menus;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Keys    renames CuBit.Keys;
   package SM      renames Signal_Model;
   package CS      renames CuBit.Signal;
   use type Ctrls.Pointer_Action, Keys.Key;
   use type SM.Drawer_Tab;

   --  Stable control IDs
   ID_BTN_NEW      : constant Ctrls.Control_ID := 101;
   ID_BTN_ALERTS   : constant Ctrls.Control_ID := 102;
   ID_BTN_MUTE     : constant Ctrls.Control_ID := 103;
   ID_BTN_ABOUT    : constant Ctrls.Control_ID := 104;
   ID_SEARCH_EDIT  : constant Ctrls.Control_ID := 105;
   ID_FILTER_SEG   : constant Ctrls.Control_ID := 110;
   ID_LIST_SURF    : constant Ctrls.Control_ID := 115;
   ID_BTN_ATTACH   : constant Ctrls.Control_ID := 120;
   ID_COMPOSE_EDIT : constant Ctrls.Control_ID := 121;
   ID_BTN_TIMER    : constant Ctrls.Control_ID := 122;
   ID_BTN_SEND     : constant Ctrls.Control_ID := 123;
   ID_DRAWER_SEG   : constant Ctrls.Control_ID := 130;
   ID_BTN_VERIFY   : constant Ctrls.Control_ID := 135;
   ID_BTN_RESET    : constant Ctrls.Control_ID := 136;
   ID_BTN_CLOSE_DR : constant Ctrls.Control_ID := 137;
   ID_BTN_LINK     : constant Ctrls.Control_ID := 138;
   ID_MENU_BASE    : constant Menus.ID_Base    := 500;

   MENU_HEIGHT     : constant Positive := 24;
   CMD_NEW_CHAT    : constant Natural := 1;
   CMD_SEARCH      : constant Natural := 2;
   CMD_CLOSE       : constant Natural := 3;
   CMD_ALERTS      : constant Natural := 10;
   CMD_MUTE        : constant Natural := 11;
   CMD_SECURITY    : constant Natural := 20;
   CMD_LINK_QR     : constant Natural := 21;
   CMD_ABOUT       : constant Natural := 22;

   M_SIGNAL_TXT    : aliased constant String := "Signal";
   M_VIEW_TXT      : aliased constant String := "View";
   M_HELP_TXT      : aliased constant String := "Security";
   MI_NEW_TXT      : aliased constant String := "New Message";
   MI_SEARCH_TXT   : aliased constant String := "Search Chats";
   MI_CLOSE_TXT    : aliased constant String := "Close";
   MI_ALERTS_TXT   : aliased constant String := "Desktop Notifications";
   MI_MUTE_TXT     : aliased constant String := "Mute Conversation";
   MI_SEC_TXT      : aliased constant String := "Safety Number & Crypto";
   MI_QR_TXT       : aliased constant String := "Link Device QR...";
   MI_ABOUT_TXT    : aliased constant String := "About Signal";
   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_SIGNAL_TXT'Access, Mnemonic => 'S');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Menus (3) := (Caption => M_HELP_TXT'Access, Mnemonic => 'e');
      Mdl.Item_Count := 8;
      Mdl.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.N), Mnemonic => 'N', Command => CMD_NEW_CHAT, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_SEARCH_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.F), Mnemonic => 'S', Command => CMD_SEARCH, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_ALERTS_TXT'Access, Mnemonic => 'N', Command => CMD_ALERTS, Checked => V.Model.Desktop_Alerts, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_MUTE_TXT'Access, Mnemonic => 'M', Command => CMD_MUTE, others => <>);
      Mdl.Items (6) := (Parent => 3, Caption => MI_SEC_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.I), Mnemonic => 'S', Command => CMD_SECURITY, others => <>);
      Mdl.Items (7) := (Parent => 3, Caption => MI_QR_TXT'Access, Mnemonic => 'L', Command => CMD_LINK_QR, Separator => True, others => <>);
      Mdl.Items (8) := (Parent => 3, Caption => MI_ABOUT_TXT'Access, Mnemonic => 'A', Command => CMD_ABOUT, others => <>);
      return Mdl;
   end Build_Menu_Model;

   Chord_N     : constant Keys.Chord := (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.N);
   Chord_F     : constant Keys.Chord := (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.F);
   Chord_I     : constant Keys.Chord := (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.I);
   Chord_Enter : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Enter);
   Chord_Up    : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Up);
   Chord_Down  : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Down);

   F_0 : aliased constant String := "All";
   F_1 : aliased constant String := "Groups";
   F_2 : aliased constant String := "Unread";
   Filter_Labels : constant Widgets.Tab_Title_List := [F_0'Access, F_1'Access, F_2'Access];

   D_0 : aliased constant String := "Security";
   D_1 : aliased constant String := "Link QR";
   D_2 : aliased constant String := "About";
   Drawer_Labels : constant Widgets.Tab_Title_List := [D_0'Access, D_1'Access, D_2'Access];

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Sync_Search (V : in out View_State) is
      S : constant String := Search_Edits.Content (V.Search);
      L : constant Natural := Natural'Min (S'Length, V.Model.Search_Query'Length);
   begin
      V.Model.Search_Query := [others => ' '];
      if L > 0 then
         V.Model.Search_Query (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      V.Model.Search_Len := L;
   end Sync_Search;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
      Acc : Boolean := False;
   begin
      SM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      Search_Edits.Initialize (V.Search, "", Acc);
      Compose_Edits.Initialize (V.Composer, "", Acc);
      pragma Unreferenced (Acc);
      V.Focus := Focus_Composer;
   end Initialize;

   procedure Draw_Line_Box
     (C           : UI.Canvas;
      Map         : in out Ctrls.Control_Map;
      ID          : Ctrls.Control_ID;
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
         UI.Stroke_Rect (C, R, Colors.accent, Colors.accent);
      end if;
      Ctrls.Add_Surface (Map, ID, R);
      UI.Draw_UI_Text_Transparent (C, R.x + 8, R.y + 6, UI.Fit_UI_Text (Show, Max_W), Col);
      if Focused then
         declare
            CX : constant Natural := R.x + 8 + (if Text'Length > 0 then UI.UI_Text_Width (UI.Fit_UI_Text (Text, Max_W)) else 0);
         begin
            if CX + 2 < R.x + R.w then
               UI.Fill_Rect (C, (CX + 1, R.y + 5, 2, (if R.h > 10 then R.h - 10 else 14)), Colors.accent);
            end if;
         end;
      end if;
   end Draw_Line_Box;

   procedure Shutdown (V : in out View_State) is
   begin
      SM.Shutdown (V.Model);
   end Shutdown;

   --  Word-wrap a message body into up to 4 lines that fit Max_W pixels cleanly.
   type Wrapped_Lines is array (1 .. 4) of String (1 .. 96);
   type Wrapped_Lens  is array (1 .. 4) of Natural;

   procedure Wrap_Text
     (Text  : String;
      Max_W : Natural;
      Lines : out Wrapped_Lines;
      Lens  : out Wrapped_Lens;
      Count : out Natural)
   is
      Pos : Positive := Text'First;
   begin
      Lines := [others => [others => ' ']];
      Lens  := [others => 0];
      Count := 0;
      if Text'Length = 0 or else Max_W < 40 then return; end if;

      while Pos <= Text'Last and then Count < 4 loop
         while Pos <= Text'Last and then Text (Pos) = ' ' loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Text'Last;

         declare
            Last_Fit   : Natural := Pos;
            Last_Space : Natural := 0;
            Scan       : Natural := Pos;
         begin
            while Scan <= Text'Last and then Scan - Pos + 1 <= 92 loop
               if Text (Scan) = ' ' then
                  Last_Space := Scan;
               end if;
               if UI.UI_Text_Width (Text (Pos .. Scan)) <= Max_W then
                  Last_Fit := Scan;
                  Scan := Scan + 1;
               else
                  exit;
               end if;
            end loop;

            declare
               End_P : Natural := Last_Fit;
            begin
               if Scan <= Text'Last and then Last_Space > Pos then
                  End_P := Last_Space - 1;
               end if;
               Count := Count + 1;
               declare
                  L : constant Natural := Natural'Min (End_P - Pos + 1, 96);
               begin
                  Lines (Count) (1 .. L) := Text (Pos .. Pos + L - 1);
                  Lens (Count) := L;
               end;
               Pos := End_P + 1;
            end;
         end;
      end loop;
   end Wrap_Text;

   procedure Draw_Avatar_Badge
     (C      : UI.Canvas;
      X, Y   : Natural;
      Size   : Natural;
      Bg     : Interfaces.Unsigned_32;
      Init_S : String;
      Colors : UI.Theme)
   is
      IW : constant Natural := UI.Emphasis_Text_Width (Init_S);
      TX : constant Natural := X + (if Size > IW then (Size - IW) / 2 else 4);
      TY : constant Natural := Y + (if Size > 16 then (Size - 16) / 2 else 4);
   begin
      UI.Fill_Rect (C, (X, Y, Size, Size), UI.Color (Bg));
      UI.Stroke_Rect (C, (X, Y, Size, Size), Colors.highlight, Colors.edge);
      UI.Draw_Emphasis_Text_Transparent (C, TX, TY, Init_S, UI.Color (16#FFFF_FFFF#));
   end Draw_Avatar_Badge;

   procedure Draw_About_Drawer
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Area   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      RV      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Area), Gap => 8);
      Seg_B   : Stacks.Box;
      Body_B  : Stacks.Box;
      Tab_Idx : Natural := SM.Drawer_Tab'Pos (V.Model.Drawer_Active);
      Tab_Chg : Boolean := False;
      Btn_R   : UI.Widget_Result;
      Has_Chat : constant Boolean :=
        V.Model.Chat_Count > 0 and then V.Model.Selected_Chat in 1 .. V.Model.Chat_Count;
   begin
      Action := Action_None;
      Stacks.Take_Top (RV, 28, Seg_B);
      Widgets.Segmented_Control
        (C, UI_St, Map, ID_DRAWER_SEG, Stacks.To_Rect (Seg_B), Damage, Colors,
         Drawer_Labels, Tab_Idx, Tab_Chg);
      if Tab_Chg or else Tab_Idx /= SM.Drawer_Tab'Pos (V.Model.Drawer_Active) then
         V.Model.Drawer_Active := SM.Drawer_Tab'Val (Tab_Idx);
      end if;

      Body_B := Stacks.Remaining_V (RV);
      declare
         BV : Stacks.VStack := Stacks.Make_VStack (Body_B, Gap => 10);
         Box1, Box2 : Stacks.Box;
         In1, In2 : UI.Rect;
      begin
         if V.Model.Drawer_Active = SM.Tab_Security then
            Stacks.Take_Top (BV, 212, Box1);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Box1), Colors, "Safety Number (60-Digit)", In1, padding => 8);
            if not Has_Chat then
               UI.Draw_UI_Text_Transparent
                 (C, In1.x + 4, In1.y + 8,
                  UI.Fit_UI_Text ("No active conversation selected.", UI.Sub_Clamp (In1.w, 8)),
                  Colors.muted);
               UI.Draw_UI_Text_Transparent
                 (C, In1.x + 4, In1.y + 30,
                  UI.Fit_UI_Text ("Link a Signal device to verify keys.", UI.Sub_Clamp (In1.w, 8)),
                  Colors.muted);
            else
            declare
               Chat : SM.Chat_Thread renames V.Model.Chats (V.Model.Selected_Chat);
            begin
            --  3 crisp rows of 4 x 5-digit monospace blocks from official libsignal!
            declare
               Grid_R : constant UI.Rect := (In1.x, In1.y, In1.w, 76);
            begin
               UI.Draw_Sunken_Box (C, Grid_R, Colors.field, Colors);
               for Row in 1 .. 3 loop
                  declare
                     S  : constant String := CS.Safety_Number_Row (Chat.Safety_Digits, Row);
                     TW : constant Natural := UI.Code_Text_Width (S);
                     TX : constant Natural := Grid_R.x + (if Grid_R.w > TW then (Grid_R.w - TW) / 2 else 6);
                  begin
                     UI.Draw_Code_Text_Transparent (C, TX, Grid_R.y + 8 + (Row - 1) * 21, S, Colors.text);
                  end;
               end loop;
            end;
            --  Verified status pill
            declare
               Pill_R : constant UI.Rect := (In1.x, In1.y + 86, In1.w, 26);
               Pill_Bg : constant UI.Color :=
                 (if Chat.Verified then UI.Color (16#FFD8_F0E0#) else UI.Color (16#FFFA_EDCD#));
               Pill_Fg : constant UI.Color :=
                 (if Chat.Verified then UI.Color (16#FF16_6534#) else UI.Color (16#FF92_400E#));
               Pill_Tx : constant String :=
                 (if Chat.Verified then "Verified Safety Number" else "Unverified Contact");
               TW : constant Natural := UI.UI_Text_Width (Pill_Tx);
            begin
               UI.Fill_Rect (C, Pill_R, Pill_Bg);
               UI.Stroke_Rect (C, Pill_R, Colors.edge, Colors.highlight);
               UI.Draw_UI_Text_Transparent
                 (C, Pill_R.x + (if Pill_R.w > TW then (Pill_R.w - TW) / 2 else 6),
                  Pill_R.y + 5, Pill_Tx, Pill_Fg);
            end;
            --  Mark Verified + Reset PQXDH buttons
            declare
               BH : Stacks.HStack := Stacks.Make_HStack ((In1.x, In1.y + 118, In1.w, 28), Gap => 6);
               Half : constant Stacks.Layout_Coord := Stacks.Layout_Coord ((In1.w - 6) / 2);
               B1, B2 : Stacks.Box;
               V_Lbl : constant String := (if Chat.Verified then "Unverify" else "Verify");
            begin
               Stacks.Take_Left (BH, Half, B1);
               Widgets.Button (C, UI_St, Map, ID_BTN_VERIFY, Stacks.To_Rect (B1), Damage, Colors, V_Lbl, Btn_R);
               if Btn_R.activated then
                  SM.Mark_Active_Verified (V.Model);
                  Action := Action_State_Changed;
               end if;
               B2 := Stacks.Remaining_H (BH);
               Widgets.Button (C, UI_St, Map, ID_BTN_RESET, Stacks.To_Rect (B2), Damage, Colors, "Re-Key", Btn_R);
               if Btn_R.activated then
                  SM.Reset_Active_Session (V.Model);
                  Action := Action_State_Changed;
               end if;
            end;
            end;
            end if;

            Stacks.Take_Top (BV, 162, Box2);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Box2), Colors, "Crypto & Local Vault", In2, padding => 8);
            Widgets.Key_Value (C, (In2.x, In2.y, In2.w, 22), Colors, "Protocol:", CS.Protocol_Version_String);
            Widgets.Key_Value (C, (In2.x, In2.y + 22, In2.w, 22), Colors, "PQ KEM:", "ML-KEM-1024");
            Widgets.Key_Value (C, (In2.x, In2.y + 44, In2.w, 22), Colors, "Ratchet:", "Double + SPQR");
            Widgets.Key_Value (C, (In2.x, In2.y + 66, In2.w, 22), Colors, "Vault:", "AES-256-GCM");
            Widgets.Key_Value (C, (In2.x, In2.y + 88, In2.w, 22), Colors, "Alerts:",
                               (if V.Model.Desktop_Alerts then "Desktop On" else "Desktop Off"));

         elsif V.Model.Drawer_Active = SM.Tab_Link_QR then
            Stacks.Take_Top (BV, 340, Box1);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Box1), Colors, "Link Secondary Device", In1, padding => 10);
            declare
               Cell : constant Natural := Natural'Max (4, Natural'Min (7, (In1.w - 28) / CS.QR_SIZE));
               QR_W : constant Natural := Cell * CS.QR_SIZE;
               Pad  : constant Natural := 10;
               BX   : constant Natural := In1.x + (if In1.w > QR_W + 2 * Pad then (In1.w - QR_W - 2 * Pad) / 2 else 0);
               BY   : constant Natural := In1.y + 4;
            begin
               UI.Fill_Rect (C, (BX, BY, QR_W + 2 * Pad, QR_W + 2 * Pad), UI.Color (16#FFFF_FFFF#));
               UI.Stroke_Rect (C, (BX, BY, QR_W + 2 * Pad, QR_W + 2 * Pad), Colors.edge, Colors.highlight);
               for R in 0 .. CS.QR_SIZE - 1 loop
                  for Col in 0 .. CS.QR_SIZE - 1 loop
                     if V.Model.Link_QR (R, Col) then
                        UI.Fill_Rect (C, (BX + Pad + Col * Cell, BY + Pad + R * Cell, Cell, Cell),
                                      UI.Color (16#FF11_1827#));
                     end if;
                  end loop;
               end loop;
               UI.Draw_UI_Text_Transparent
                 (C, In1.x, BY + QR_W + 2 * Pad + 10, "Scan with Signal on your phone", Colors.text);
               UI.Draw_UI_Text_Transparent
                 (C, In1.x, BY + QR_W + 2 * Pad + 30,
                  UI.Fit_UI_Text (SM.Link_URI_Str (V.Model), In1.w - 4), Colors.muted);
               UI.Draw_UI_Text_Transparent
                 (C, In1.x, BY + QR_W + 2 * Pad + 50, "Stage 2: SPARKTLS chat.signal.org", Colors.muted);
            end;

         else
            Stacks.Take_Top (BV, 260, Box1);
            Widgets.Group_Box
              (C, Stacks.To_Rect (Box1), Colors, "About CuBit Signal", In1, padding => 8);
            Widgets.Key_Value (C, (In1.x, In1.y, In1.w, 22), Colors, "App:", "signal.app (Native)");
            Widgets.Key_Value (C, (In1.x, In1.y + 22, In1.w, 22), Colors, "Engine:", CS.Protocol_Version_String);
            Widgets.Key_Value (C, (In1.x, In1.y + 44, In1.w, 22), Colors, "License:", "AGPL-3.0-only");
            Widgets.Key_Value (C, (In1.x, In1.y + 66, In1.w, 22), Colors, "PQ KEM:", "libcrux ML-KEM-1024");
            Widgets.Key_Value (C, (In1.x, In1.y + 88, In1.w, 22), Colors, "Ratchet:", "Signal SPQR v1.5.3");
            Widgets.Key_Value (C, (In1.x, In1.y + 114, In1.w, 22), Colors, "Encrypted:",
                               Trim_Nat (V.Model.Total_Encrypted) & " frames");
            Widgets.Key_Value (C, (In1.x, In1.y + 136, In1.w, 22), Colors, "Toasts:",
                               Trim_Nat (V.Model.Alerts_Posted) & " posted");
            UI.Draw_UI_Text_Transparent
              (C, In1.x, In1.y + 170, "Credits: Signal Messenger, LLC", Colors.muted);
         end if;

         --  Bottom Close Drawer button
         declare
            Rem_R : constant UI.Rect := Stacks.To_Rect (Stacks.Remaining_V (BV));
            Foot_R : constant UI.Rect :=
              (Rem_R.x, (if Rem_R.h > 28 then Rem_R.y + Rem_R.h - 28 else Rem_R.y), Rem_R.w, 28);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_CLOSE_DR, Foot_R, Damage, Colors, "Hide Panel", Btn_R);
            if Btn_R.activated then
               V.Model.Drawer_Open := False;
            end if;
         end;
      end;
   end Draw_About_Drawer;

   procedure Render
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Area   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Menu_Rect : constant UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (MENU_HEIGHT, Area.h));
      Status_H  : constant Natural := 28;
      Main_Area : constant UI.Rect :=
        (Area.x, Area.y + Menu_Rect.h, Area.w,
         (if Area.h > Status_H + Menu_Rect.h + 4 then Area.h - Status_H - Menu_Rect.h - 4 else Area.h));
      Status_R  : constant UI.Rect := (Area.x, Area.y + Area.h - Status_H, Area.w, Status_H);
      Root      : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Main_Area), Gap => 6);
      Menu_Def  : constant Menus.Model := Build_Menu_Model (V);
      Top_B    : Stacks.Box;
      Body_B   : Stacks.Box;
      Btn_R    : UI.Widget_Result;
      Sub_Act  : Host_Action := Action_None;
   begin
      Action := Action_None;
      UI.Fill_Rect (C, Area, Colors.panel);
      if Area.w < 200 or else Area.h < 160 then
         return;
      end if;

      -------------------------------------------------------------------------
      --  1. Top 3D Beveled Toolbar (Clean & Focused!)
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root, 38, Top_B);
      declare
         TR : constant UI.Rect := Stacks.To_Rect (Top_B);
         TH : Stacks.HStack := Stacks.Make_HStack ((TR.x + 8, TR.y + 5, UI.Sub_Clamp (TR.w, 16), 28), Gap => 6);
         Slot : Stacks.Box;
         Alert_L : constant String := (if V.Model.Desktop_Alerts then "Alerts: On" else "Alerts: Off");
         Mute_L  : constant String :=
           (if V.Model.Selected_Chat in 1 .. V.Model.Chat_Count
              and then V.Model.Chats (V.Model.Selected_Chat).Muted
            then "Unmute" else "Mute");
         About_L : constant String := (if V.Model.Drawer_Open then "Hide About" else "About");
      begin
         Widgets.Toolbar (C, TR, Colors);

         Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width ("New Chat", Chord_N)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_NEW, Stacks.To_Rect (Slot), Damage, Colors,
                         "New Chat", Btn_R, hint => Chord_N);
         if Btn_R.activated then
            V.Focus := Focus_Composer;
         end if;

         Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width (Alert_L)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ALERTS, Stacks.To_Rect (Slot), Damage, Colors,
                         Alert_L, Btn_R);
         if Btn_R.activated then
            SM.Toggle_Desktop_Alerts (V.Model);
            Action := Action_State_Changed;
         end if;

         Stacks.Take_Left (TH, Stacks.Layout_Coord (Widgets.Button_Width (Mute_L)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_MUTE, Stacks.To_Rect (Slot), Damage, Colors, Mute_L, Btn_R);
         if Btn_R.activated then
            SM.Toggle_Chat_Mute (V.Model);
            Action := Action_State_Changed;
         end if;

         --  Right side: About button (hides Security / Link QR / Credits) + Search bar
         Stacks.Take_Right (TH, Stacks.Layout_Coord (Widgets.Button_Width (About_L, Chord_I)), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_ABOUT, Stacks.To_Rect (Slot), Damage, Colors,
                         About_L, Btn_R, hint => Chord_I);
         if Btn_R.activated then
            SM.Toggle_About_Drawer (V.Model, SM.Tab_Security);
         end if;

         Stacks.Take_Right (TH, 240, Slot);
         Draw_Line_Box
           (C, Map, ID_SEARCH_EDIT, Stacks.To_Rect (Slot), Colors,
            Search_Edits.Content (V.Search), "Search chats & messages...",
            Focused => (V.Focus = Focus_Search));
      end;

      Body_B := Stacks.Remaining_V (Root);

      -------------------------------------------------------------------------
      --  2. Main Workspace: 2-Pane Focus (Conversations + Chat) [+ Optional About Drawer]
      -------------------------------------------------------------------------
      declare
         Pad_R  : constant UI.Rect :=
           (Natural (Body_B.X) + 8, Natural (Body_B.Y) + 2,
            (if Natural (Body_B.W) > 16 then Natural (Body_B.W) - 16 else Natural (Body_B.W)),
            (if Natural (Body_B.H) > 4 then Natural (Body_B.H) - 4 else Natural (Body_B.H)));
         Main_H : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Pad_R), Gap => 8);
         Left_B, Right_B, Chat_B : Stacks.Box;
         Left_W : constant Natural := Natural'Max (250, Natural'Min (310, (Pad_R.w * 28) / 100));
      begin
         --  Left Sidebar: Conversation Filter + Clean Contact List
         Stacks.Take_Left (Main_H, Stacks.Layout_Coord (Left_W), Left_B);
         declare
            LV      : Stacks.VStack := Stacks.Make_VStack (Left_B, Gap => 6);
            Seg_B   : Stacks.Box;
            Lst_B   : Stacks.Box;
            F_Idx   : Natural := SM.Chat_Filter'Pos (V.Model.Filter);
            F_Chg   : Boolean := False;
            LR      : UI.Rect;
            Row_H   : constant Natural := 62;
         begin
            Stacks.Take_Top (LV, 28, Seg_B);
            Widgets.Segmented_Control
              (C, UI_St, Map, ID_FILTER_SEG, Stacks.To_Rect (Seg_B), Damage, Colors,
               Filter_Labels, F_Idx, F_Chg);
            if F_Chg or else F_Idx /= SM.Chat_Filter'Pos (V.Model.Filter) then
               V.Model.Filter := SM.Chat_Filter'Val (F_Idx);
            end if;

            Lst_B := Stacks.Remaining_V (LV);
            LR := Stacks.To_Rect (Lst_B);
            UI.Draw_Sunken_Box (C, LR, Colors.field, Colors);
            V.List_Rect := (LR.x + 2, LR.y + 2, UI.Sub_Clamp (LR.w, 4), UI.Sub_Clamp (LR.h, 4));
            Ctrls.Add_Surface (Map, ID_LIST_SURF, V.List_Rect);

            V.Row_Count := 0;
            if V.Model.Chat_Count = 0 then
               UI.Draw_Emphasis_Text_Transparent (C, LR.x + 14, LR.y + 18, "No conversations", Colors.text);
               UI.Draw_UI_Text_Transparent
                 (C, LR.x + 14, LR.y + 40, "Link a device to sync chats.", Colors.muted);
            end if;
            for I in 1 .. V.Model.Chat_Count loop
               if SM.Matches_Filter (V.Model, I) then
                  V.Row_Count := V.Row_Count + 1;
                  V.Row_Map (V.Row_Count) := I;
                  declare
                     Chat : SM.Chat_Thread renames V.Model.Chats (I);
                     RY   : constant Natural := LR.y + 4 + (V.Row_Count - 1) * Row_H;
                     Sel  : constant Boolean := (I = V.Model.Selected_Chat);
                     Name_Col : constant UI.Color := (if Sel then UI.Color (16#FFFF_FFFF#) else Colors.text);
                     Sub_Col  : constant UI.Color := (if Sel then UI.Color (16#FFD8_EEF5#) else Colors.muted);
                  begin
                     exit when RY + Row_H > LR.y + UI.Sub_Clamp (LR.h, 2);
                     if Sel then
                        UI.Fill_Rect (C, (LR.x + 3, RY, UI.Sub_Clamp (LR.w, 6), Row_H - 2), Colors.accent);
                     elsif V.Row_Count mod 2 = 0 then
                        UI.Fill_Rect (C, (LR.x + 3, RY, UI.Sub_Clamp (LR.w, 6), Row_H - 2), Colors.panel);
                     end if;
                     --  Subtle row separator
                     UI.Fill_Rect (C, (LR.x + 10, RY + Row_H - 2, UI.Sub_Clamp (LR.w, 20), 1), Colors.edge);

                     Draw_Avatar_Badge
                       (C, LR.x + 10, RY + 11, 38,
                        (if Sel then 16#FF14_4D61# else Chat.Avatar_Color), Chat.Initials, Colors);

                     declare
                        Text_X : constant Natural := LR.x + 58;
                        Time_S : constant String :=
                          (if Chat.Last_Time_Len > 0 then Chat.Last_Time (1 .. Chat.Last_Time_Len) else "");
                        Time_W : constant Natural := UI.UI_Text_Width (Time_S);
                        Name_Max : constant Natural :=
                          (if LR.w > 78 + Time_W then LR.w - 78 - Time_W else 80);
                        Name_S : constant String :=
                          SM.Chat_Name (Chat) & (if Chat.Muted then " [Muted]" else "");
                     begin
                        UI.Draw_Emphasis_Text_Transparent
                          (C, Text_X, RY + 10, UI.Fit_UI_Text (Name_S, Name_Max), Name_Col);
                        if Time_S'Length > 0 and then LR.w > Time_W + 14 then
                           UI.Draw_UI_Text_Transparent
                             (C, LR.x + LR.w - 10 - Time_W, RY + 11, Time_S, Sub_Col);
                        end if;

                        declare
                           Badge_W : constant Natural := (if Chat.Unread_Count > 0 then 28 else 0);
                           Prev_Max : constant Natural :=
                             (if LR.w > 72 + Badge_W then LR.w - 72 - Badge_W else 80);
                        begin
                           UI.Draw_UI_Text_Transparent
                             (C, Text_X, RY + 33, UI.Fit_UI_Text (SM.Chat_Preview (Chat), Prev_Max), Sub_Col);
                           if Chat.Unread_Count > 0 and then LR.w > 34 then
                              declare
                                 US : constant String := Trim_Nat (Chat.Unread_Count);
                                 UW : constant Natural := UI.Emphasis_Text_Width (US);
                                 BX : constant Natural := LR.x + UI.Sub_Clamp (LR.w, 30);
                              begin
                                 UI.Fill_Rect (C, (BX, RY + 32, 22, 18),
                                               (if Sel then UI.Color (16#FFFF_FFFF#) else Colors.accent));
                                 UI.Draw_Emphasis_Text_Transparent
                                   (C, BX + (if 22 > UW then (22 - UW) / 2 else 4), RY + 33, US,
                                    (if Sel then Colors.accent else UI.Color (16#FFFF_FFFF#)));
                              end;
                           end if;
                        end;
                     end;
                  end;
               end if;
            end loop;
         end;

         --  Optional Collapsible Right About / Security / Link QR Drawer (hidden by default!)
         if V.Model.Drawer_Open then
            Stacks.Take_Right (Main_H, 290, Right_B);
            Draw_About_Drawer (V, C, UI_St, Map, Stacks.To_Rect (Right_B), Damage, Colors, Sub_Act);
            if Sub_Act /= Action_None then Action := Sub_Act; end if;
         end if;

         --  Center / Right Primary Pane: Active Conversation Thread OR Clean Welcome Empty State
         Chat_B := Stacks.Remaining_H (Main_H);
         if V.Model.Chat_Count = 0 or else V.Model.Selected_Chat not in 1 .. V.Model.Chat_Count then
            declare
               Chat_R : constant UI.Rect := Stacks.To_Rect (Chat_B);
               Btn_W  : constant Natural := Widgets.Button_Width ("Link Signal Device (QR)");
            begin
               UI.Draw_Sunken_Box (C, Chat_R, Colors.field, Colors);
               UI.Draw_Emphasis_Text_Transparent
                 (C, Chat_R.x + 28, Chat_R.y + 32, "Welcome to Signal", Colors.text);
               UI.Draw_UI_Text_Transparent
                 (C, Chat_R.x + 28, Chat_R.y + 58,
                  UI.Fit_UI_Text
                    ("No conversations yet. Link your Signal phone app to start messaging.",
                     UI.Sub_Clamp (Chat_R.w, 56)),
                  Colors.muted);
               Widgets.Button
                 (C, UI_St, Map, ID_BTN_LINK,
                  (Chat_R.x + 28, Chat_R.y + 92, Btn_W, 30), Damage, Colors,
                  "Link Signal Device (QR)", Btn_R);
               if Btn_R.activated then
                  V.Model.Drawer_Open := True;
                  V.Model.Drawer_Active := SM.Tab_Link_QR;
                  Action := Action_State_Changed;
               end if;
            end;
         else
         declare
            Chat_R : constant UI.Rect := Stacks.To_Rect (Chat_B);
            Hdr_H  : constant Natural := 46;
            Cmp_H  : constant Natural := 40;
            Hdr_R  : constant UI.Rect := (Chat_R.x, Chat_R.y, Chat_R.w, Hdr_H);
            Cmp_R  : constant UI.Rect :=
              (Chat_R.x, (if Chat_R.h > Cmp_H then Chat_R.y + Chat_R.h - Cmp_H else Chat_R.y), Chat_R.w, Cmp_H);
            MR     : constant UI.Rect :=
              (Chat_R.x, Chat_R.y + Hdr_H + 6, Chat_R.w,
               (if Chat_R.h > Hdr_H + Cmp_H + 12 then Chat_R.h - Hdr_H - Cmp_H - 12 else 120));
            Chat   : SM.Chat_Thread renames V.Model.Chats (V.Model.Selected_Chat);
         begin
            --  Clean Conversation Header Strip
            declare
               Sub_Info : constant String :=
                 (if Chat.Verified then "Verified" else "Unverified")
                 & "  |  Disappearing: " & SM.Timer_Label (Chat.Timer)
                 & (if Chat.Muted then "  |  Muted" else "");
            begin
               UI.Draw_Raised_Box (C, Hdr_R, Colors);
               Draw_Avatar_Badge (C, Hdr_R.x + 10, Hdr_R.y + 8, 30, Chat.Avatar_Color, Chat.Initials, Colors);
               UI.Draw_Emphasis_Text_Transparent
                 (C, Hdr_R.x + 50, Hdr_R.y + 5, SM.Chat_Name (Chat), Colors.text);
               UI.Draw_UI_Text_Transparent (C, Hdr_R.x + 50, Hdr_R.y + 24, Sub_Info, Colors.muted);
            end;

            --  Bottom Composer Deck
            declare
               CH   : Stacks.HStack := Stacks.Make_HStack ((Cmp_R.x + 8, Cmp_R.y + 6, Cmp_R.w - 16, 28), Gap => 6);
               Slot : Stacks.Box;
               T_Lbl : constant String := "Timer: " & SM.Timer_Label (Chat.Timer);
               Sent_Ok : Boolean := False;
            begin
               UI.Draw_Raised_Box (C, Cmp_R, Colors);

               Stacks.Take_Left (CH, Stacks.Layout_Coord (Widgets.Button_Width ("Attach")), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_ATTACH, Stacks.To_Rect (Slot), Damage, Colors, "Attach", Btn_R);
               if Btn_R.activated then
                  SM.Send_Text (V.Model, "[Attachment] coastal-sunset.png (encrypted via libsignal)", Sent_Ok);
                  if Sent_Ok then Action := Action_State_Changed; end if;
               end if;

               Stacks.Take_Right (CH, Stacks.Layout_Coord (Widgets.Button_Width ("Send", Chord_Enter)), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_SEND, Stacks.To_Rect (Slot), Damage, Colors,
                               "Send", Btn_R, hint => Chord_Enter);
               if Btn_R.activated then
                  declare
                     Txt : constant String := Compose_Edits.Content (V.Composer);
                  begin
                     if Txt'Length > 0 then
                        SM.Send_Text (V.Model, Txt, Sent_Ok);
                        if Sent_Ok then
                           Compose_Edits.Wipe (V.Composer);
                           Action := Action_State_Changed;
                        end if;
                     end if;
                  end;
               end if;

               Stacks.Take_Right (CH, Stacks.Layout_Coord (Widgets.Button_Width (T_Lbl)), Slot);
               Widgets.Button (C, UI_St, Map, ID_BTN_TIMER, Stacks.To_Rect (Slot), Damage, Colors, T_Lbl, Btn_R);
               if Btn_R.activated then
                  SM.Cycle_Disappear_Timer (V.Model);
                  Action := Action_State_Changed;
               end if;

               Draw_Line_Box
                 (C, Map, ID_COMPOSE_EDIT, Stacks.To_Rect (Stacks.Remaining_H (CH)), Colors,
                  Compose_Edits.Content (V.Composer), "Message " & SM.Chat_Name (Chat) & "...",
                  Focused => (V.Focus = Focus_Composer));
            end;

            --  Spacious Recessed Message Thread Area
            declare
               Cur_Y   : Natural := MR.y + 14;
               Max_BW  : constant Natural := Natural'Max (200, (MR.w * 66) / 100);
               Pad_X   : constant Natural := 12;
               Pad_Y   : constant Natural := 8;
               Line_H  : constant Natural := 19;
            begin
               UI.Draw_Sunken_Box (C, MR, UI.Color (16#FFF8_FAFC#), Colors);

               --  Subtle top pill divider
               declare
                  Pill : constant String := "End-to-end encrypted";
                  PW   : constant Natural := UI.UI_Text_Width (Pill) + 22;
                  PX   : constant Natural := MR.x + (if MR.w > PW then (MR.w - PW) / 2 else 8);
               begin
                  UI.Fill_Rect (C, (PX, Cur_Y, PW, 22), Colors.panel);
                  UI.Stroke_Rect (C, (PX, Cur_Y, PW, 22), Colors.highlight, Colors.edge);
                  UI.Draw_UI_Text_Transparent (C, PX + 11, Cur_Y + 4, Pill, Colors.muted);
                  Cur_Y := Cur_Y + 34;
               end;

               for I in 1 .. Chat.Msg_Count loop
                  declare
                     Msg   : SM.Message_Item renames Chat.Messages (I);
                     Lines : Wrapped_Lines;
                     Lens  : Wrapped_Lens;
                     LCnt  : Natural := 0;
                     Max_Line_W : Natural := 90;
                     Meta_S : constant String :=
                       SM.Msg_Time (Msg)
                       & (if Msg.Outgoing then (if Msg.Read_Receipt then "  ✓✓" else "  ✓") else "");
                     Meta_W : constant Natural := UI.UI_Text_Width (Meta_S);
                     Show_Sender : constant Boolean := Chat.Is_Group and then not Msg.Outgoing;
                     Bub_W, Bub_H, Bub_X : Natural;
                  begin
                     Wrap_Text (SM.Msg_Body (Msg), Max_BW - 2 * Pad_X, Lines, Lens, LCnt);
                     if LCnt = 0 then LCnt := 1; end if;
                     for K in 1 .. LCnt loop
                        if Lens (K) > 0 then
                           Max_Line_W := Natural'Max (Max_Line_W, UI.UI_Text_Width (Lines (K) (1 .. Lens (K))));
                        end if;
                     end loop;
                     if Show_Sender then
                        Max_Line_W := Natural'Max (Max_Line_W, UI.Emphasis_Text_Width (SM.Msg_Sender (Msg)));
                     end if;
                     Bub_W := Natural'Min (Max_BW, Natural'Max (Max_Line_W, Meta_W + 24) + 2 * Pad_X);
                     Bub_H := Pad_Y * 2 + LCnt * Line_H + 16 + (if Show_Sender then 18 else 0);

                     exit when Cur_Y + Bub_H > MR.y + MR.h - 10;

                     if Msg.Outgoing then
                        Bub_X := MR.x + MR.w - 16 - Bub_W;
                        UI.Fill_Rect (C, (Bub_X, Cur_Y, Bub_W, Bub_H), Colors.accent);
                        UI.Stroke_Rect (C, (Bub_X, Cur_Y, Bub_W, Bub_H),
                                        UI.Color (16#FF33_87A4#), UI.Color (16#FF15_4C61#));
                     else
                        Bub_X := MR.x + 16;
                        UI.Draw_Raised_Box (C, (Bub_X, Cur_Y, Bub_W, Bub_H), Colors);
                     end if;

                     declare
                        TY : Natural := Cur_Y + Pad_Y;
                        Txt_Col : constant UI.Color :=
                          (if Msg.Outgoing then UI.Color (16#FFFF_FFFF#) else Colors.text);
                        Time_Col : constant UI.Color :=
                          (if Msg.Outgoing then UI.Color (16#FFD0_E8F0#) else Colors.muted);
                     begin
                        if Show_Sender then
                           UI.Draw_Emphasis_Text_Transparent
                             (C, Bub_X + Pad_X, TY, SM.Msg_Sender (Msg), Colors.accent);
                           TY := TY + 18;
                        end if;
                        for K in 1 .. LCnt loop
                           if Lens (K) > 0 then
                              UI.Draw_UI_Text_Transparent
                                (C, Bub_X + Pad_X, TY + (K - 1) * Line_H, Lines (K) (1 .. Lens (K)), Txt_Col);
                           end if;
                        end loop;
                        UI.Draw_UI_Text_Transparent
                          (C, Bub_X + Bub_W - Pad_X - Meta_W, Cur_Y + Bub_H - 20, Meta_S, Time_Col);
                     end;

                     Cur_Y := Cur_Y + Bub_H + 10;
                  end;
               end loop;
            end;
         end;
         end if;
      end;

      -------------------------------------------------------------------------
      --  3. Bottom Alloy Status Line
      -------------------------------------------------------------------------
      declare
         Line : SL.Line;
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Up, "prev");
         SL.Add_Hint (Line, Chord_Down, "next");
         SL.Add_Hint (Line, Chord_F, "search");
         SL.Add_Hint (Line, Chord_I, "about");
         SL.Add_Hint (Line, Chord_Enter, "send");
         SL.Draw (C, Status_R, Colors, SM.Status_Str (V.Model), Line, "End-to-End Encrypted");
      end;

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
                  when CMD_NEW_CHAT => V.Focus := Focus_Composer;
                  when CMD_SEARCH   => V.Focus := Focus_Search;
                  when CMD_CLOSE    => Action := Action_Close;
                  when CMD_ALERTS   => SM.Toggle_Desktop_Alerts (V.Model); Action := Action_State_Changed;
                  when CMD_MUTE     => SM.Toggle_Chat_Mute (V.Model); Action := Action_State_Changed;
                  when CMD_SECURITY => V.Model.Drawer_Open := True; V.Model.Drawer_Active := SM.Tab_Security;
                  when CMD_LINK_QR  => V.Model.Drawer_Open := True; V.Model.Drawer_Active := SM.Tab_Link_QR;
                  when CMD_ABOUT    => V.Model.Drawer_Open := True; V.Model.Drawer_Active := SM.Tab_About;
                  when others       => null;
               end case;
               Handled := True;
               return;
            end if;
         end;
      end if;

      if PAction /= Ctrls.Pointer_Press then return; end if;

      if Target = ID_SEARCH_EDIT then
         V.Focus := Focus_Search;
         Handled := True;
      elsif Target = ID_COMPOSE_EDIT then
         V.Focus := Focus_Composer;
         Handled := True;
      elsif UI.Point_In_Rect (X, Y, V.List_Rect) and then Y >= V.List_Rect.y + 2 then
         declare
            Row_Idx : constant Natural := ((Y - V.List_Rect.y - 2) / 62) + 1;
         begin
            if Row_Idx in 1 .. V.Row_Count then
               SM.Select_Chat (V.Model, Positive (V.Row_Map (Row_Idx)));
               Action := Action_State_Changed;
               Handled := True;
            end if;
         end;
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
      Ok   : Boolean := False;
      Chg  : Boolean := False;
   begin
      Handled := False;
      Action := Action_None;

      if Mods (Keys.Ctrl) and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) then
         if K = Keys.Q then
            Action := Action_Close; Handled := True; return;
         elsif K = Keys.F then
            V.Focus := Focus_Search; Handled := True; return;
         elsif K = Keys.I then
            V.Model.Drawer_Open := not V.Model.Drawer_Open; Handled := True; return;
         elsif K = Keys.N then
            V.Focus := Focus_Composer; Handled := True; return;
         end if;
      end if;

      declare
         M_Def  : constant Menus.Model := Build_Menu_Model (V);
         Cmd    : Natural := 0;
         M_Hand : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, M_Def, (Pressed => K, Modifiers => Mods), Cmd, M_Hand);
         if M_Hand then
            case Cmd is
               when CMD_NEW_CHAT => V.Focus := Focus_Composer;
               when CMD_SEARCH   => V.Focus := Focus_Search;
               when CMD_CLOSE    => Action := Action_Close;
               when CMD_ALERTS   => SM.Toggle_Desktop_Alerts (V.Model); Action := Action_State_Changed;
               when CMD_MUTE     => SM.Toggle_Chat_Mute (V.Model); Action := Action_State_Changed;
               when CMD_SECURITY => V.Model.Drawer_Open := True; V.Model.Drawer_Active := SM.Tab_Security;
               when CMD_LINK_QR  => V.Model.Drawer_Open := True; V.Model.Drawer_Active := SM.Tab_Link_QR;
               when CMD_ABOUT    => V.Model.Drawer_Open := True; V.Model.Drawer_Active := SM.Tab_About;
               when others       => null;
            end case;
            Handled := True;
            return;
         end if;
      end;

      if K = Keys.Escape then
         if V.Model.Drawer_Open then
            V.Model.Drawer_Open := False;
            Handled := True;
         elsif V.Focus = Focus_Search then
            Search_Edits.Wipe (V.Search);
            Sync_Search (V);
            V.Focus := Focus_Composer;
            Handled := True;
         end if;
      elsif K = Keys.Up then
         if V.Model.Selected_Chat > 1 then
            SM.Select_Chat (V.Model, V.Model.Selected_Chat - 1);
            Action := Action_State_Changed;
            Handled := True;
         end if;
      elsif K = Keys.Down then
         if V.Model.Selected_Chat < V.Model.Chat_Count then
            SM.Select_Chat (V.Model, V.Model.Selected_Chat + 1);
            Action := Action_State_Changed;
            Handled := True;
         end if;
      elsif K = Keys.Tab then
         V.Focus := (if V.Focus = Focus_Composer then Focus_Search else Focus_Composer);
         Handled := True;
      elsif K = Keys.Backspace then
         if V.Focus = Focus_Search then
            Search_Edits.Backspace (V.Search, Chg);
            Sync_Search (V);
         else
            Compose_Edits.Backspace (V.Composer, Chg);
         end if;
         Handled := Chg or else True;
      elsif K = Keys.Delete then
         if V.Focus = Focus_Search then
            Search_Edits.Delete_Forward (V.Search, Chg);
            Sync_Search (V);
         else
            Compose_Edits.Delete_Forward (V.Composer, Chg);
         end if;
         Handled := Chg or else True;
      elsif K = Keys.Enter then
         if V.Focus = Focus_Composer then
            declare
               Txt : constant String := Compose_Edits.Content (V.Composer);
            begin
               if Txt'Length > 0 then
                  SM.Send_Text (V.Model, Txt, Ok);
                  if Ok then
                     Compose_Edits.Wipe (V.Composer);
                     Action := Action_State_Changed;
                  end if;
               end if;
            end;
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
      if V.Focus = Focus_Search then
         Search_Edits.Insert (V.Search, [1 => Ch], Chg);
         Sync_Search (V);
      else
         Compose_Edits.Insert (V.Composer, [1 => Ch], Chg);
      end if;
      pragma Unreferenced (Chg);
      Handled := True;
   end Handle_Text;
end Signal_View;
