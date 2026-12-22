------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Machined Alloy HIG-compliant UI implementation for CuBit Signal (signal.app):
--    - CuBit.UI.Boxes container tree with resizable split & scrollable inspector
--    - Cached CuBit Isometric CVIF icons (loaded once in Initialize)
--    - Badges reserved strictly for exceptions (Unverified Key, Disappearing, Muted)
--    - Quiet status bar with raised shortcut keycaps and zero duplicated E2EE copy
--    - Contextual help (more-info) bubbles wired to Tooltips + Message_Dialogs
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.Signal;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Signal_View is
   package UI      renames CuBit.UI;
   package A11y    renames CuBit.UI.Accessibility;
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Ctrls   renames CuBit.UI.Controls;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package M       renames CuBit.UI_Metrics;
   package MD      renames CuBit.UI.Message_Dialogs;
   package Menus   renames CuBit.UI.Menus;
   package SL      renames CuBit.UI.Status_Lines;
   package TT      renames CuBit.UI.Tooltips;
   package Widgets renames CuBit.UI.Widgets;
   package SM      renames Signal_Model;
   package CS      renames CuBit.Signal;
   use type Ctrls.Pointer_Action, Keys.Key;
   use type Codec.Decode_Status, SM.Disappear_Timer, SM.Drawer_Tab;

   --  Stable, non-overlapping control and layout IDs
   ID_BTN_NEW       : constant Ctrls.Control_ID := 10;
   ID_BTN_ALERTS    : constant Ctrls.Control_ID := 11;
   ID_BTN_MUTE      : constant Ctrls.Control_ID := 12;
   ID_SEARCH_EDIT   : constant Ctrls.Control_ID := 13;
   ID_BTN_CLEAR_SRC : constant Ctrls.Control_ID := 14;
   ID_BTN_ABOUT     : constant Ctrls.Control_ID := 15;
   ID_HELP_APP      : constant Ctrls.Control_ID := 16;
   ID_SPLIT_MAIN    : constant Ctrls.Control_ID := 17;

   ID_FILTER_SEG    : constant Ctrls.Control_ID := 20;  --  uses 20 .. 22
   ID_LIST_SURF     : constant Ctrls.Control_ID := 25;
   ID_LIST_SCROLL   : constant Ctrls.Control_ID := 26;

   ID_CHAT_AVATAR   : constant Ctrls.Control_ID := 28;
   ID_HELP_CRYPTO   : constant Ctrls.Control_ID := 29;
   ID_THREAD_AREA   : constant Ctrls.Control_ID := 30;
   ID_THREAD_SCROLL : constant Ctrls.Control_ID := 31;
   ID_BTN_ATTACH    : constant Ctrls.Control_ID := 32;
   ID_COMPOSE_EDIT  : constant Ctrls.Control_ID := 33;
   ID_BTN_TIMER     : constant Ctrls.Control_ID := 34;
   ID_BTN_SEND      : constant Ctrls.Control_ID := 35;
   ID_BTN_LINK      : constant Ctrls.Control_ID := 36;
   ID_HELP_LINK     : constant Ctrls.Control_ID := 37;

   ID_DRAWER_SEG    : constant Ctrls.Control_ID := 40;  --  uses 40 .. 42
   ID_DRAWER_SCROLL : constant Ctrls.Control_ID := 45;
   ID_SAFETY_GRID   : constant Ctrls.Control_ID := 46;
   ID_BTN_VERIFY    : constant Ctrls.Control_ID := 47;
   ID_BTN_RESET     : constant Ctrls.Control_ID := 48;
   ID_BTN_COPY_SN   : constant Ctrls.Control_ID := 49;
   ID_HELP_SAFETY   : constant Ctrls.Control_ID := 50;
   ID_QR_CANVAS     : constant Ctrls.Control_ID := 51;
   ID_HELP_LINK_QR  : constant Ctrls.Control_ID := 52;
   ID_BTN_CLOSE_DR  : constant Ctrls.Control_ID := 53;
   ID_STATUS_BAR    : constant Ctrls.Control_ID := 55;

   ID_ROW_BASE      : constant Ctrls.Control_ID := 100; --  uses 101 .. 112
   ID_MENU_BASE     : constant Menus.ID_Base    := 500; --  uses 500 .. 572

   MENU_HEIGHT      : constant Positive := 24;
   CHAT_ROW_HEIGHT  : constant Positive := 58;
   WIDE_DRAWER_MIN  : constant Positive := 940;

   CMD_NEW_CHAT     : constant Natural := 1;
   CMD_SEARCH       : constant Natural := 2;
   CMD_CLOSE        : constant Natural := 3;
   CMD_ALERTS       : constant Natural := 10;
   CMD_MUTE         : constant Natural := 11;
   CMD_SECURITY     : constant Natural := 20;
   CMD_LINK_QR      : constant Natural := 21;
   CMD_ABOUT        : constant Natural := 22;

   M_SIGNAL_TXT     : aliased constant String := "Signal";
   M_VIEW_TXT       : aliased constant String := "View";
   M_HELP_TXT       : aliased constant String := "Security";
   MI_NEW_TXT       : aliased constant String := "New Message";
   MI_SEARCH_TXT    : aliased constant String := "Search Chats";
   MI_CLOSE_TXT     : aliased constant String := "Close";
   MI_ALERTS_TXT    : aliased constant String := "Desktop Notifications";
   MI_MUTE_TXT      : aliased constant String := "Mute Conversation";
   MI_SEC_TXT       : aliased constant String := "Safety Number & Crypto";
   MI_QR_TXT        : aliased constant String := "Link Device QR...";
   MI_ABOUT_TXT     : aliased constant String := "About Signal";

   CHORD_CLOSE      : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   Chord_N          : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.N);
   Chord_F          : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.F);
   Chord_I          : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.I);
   Chord_Enter      : constant Keys.Chord := Keys."+" (Keys.Enter);
   Chord_Up         : constant Keys.Chord := Keys."+" (Keys.Up);
   Chord_Down       : constant Keys.Chord := Keys."+" (Keys.Down);

   Slot_Small_Base  : constant Natural := 1;
   Slot_Hero_Base   : constant Natural := 30;
   Slot_Empty_Hero  : constant Natural := 50;

   function Small_Slot (Kind : Small_Icon_Kind) return Natural is
     (Slot_Small_Base + Small_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot = Slot_Empty_Hero then
         return Current_View.Empty_Signal_Icon'Unchecked_Access;
      elsif Slot >= Slot_Small_Base
        and then Slot <= Slot_Small_Base + Small_Icon_Kind'Pos (Small_Icon_Kind'Last)
      then
         declare
            K : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot <= Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last)
      then
         declare
            K : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   --  Audit-safe elision for intentionally truncated user content (chat list previews),
   --  avoiding Fit_UI_Text truncation audit alarms on long message snippets.
   function Elide_Snippet (Text : String; Max_W : Natural) return String is
      Ellipsis : constant String := "...";
      Ell_W    : constant Natural := UI.UI_Text_Width (Ellipsis);
   begin
      if Text'Length = 0 or else Max_W = 0 then
         return "";
      end if;
      if UI.UI_Text_Width (Text) <= Max_W then
         return Text;
      end if;
      if Max_W <= Ell_W then
         return "";
      end if;
      declare
         Limit : constant Natural := Max_W - Ell_W;
         Best  : Natural := Text'First - 1;
         Pos   : Positive := Text'First;
      begin
         while Pos <= Text'Last loop
            --  Advance whole UTF-8 codepoint so multi-byte glyphs are never split.
            declare
               Byte : constant Natural := Character'Pos (Text (Pos));
               Step : Positive := 1;
            begin
               if Byte >= 16#F0# then
                  Step := 4;
               elsif Byte >= 16#E0# then
                  Step := 3;
               elsif Byte >= 16#C0# then
                  Step := 2;
               end if;
               declare
                  End_Pos : constant Natural := Natural'Min (Text'Last, Pos + Step - 1);
               begin
                  if UI.UI_Text_Width (Text (Text'First .. End_Pos)) <= Limit then
                     Best := End_Pos;
                     Pos := End_Pos + 1;
                  else
                     exit;
                  end if;
               end;
            end;
         end loop;
         if Best < Text'First then
            return "";
         end if;
         return Text (Text'First .. Best) & Ellipsis;
      end;
   end Elide_Snippet;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 3;
      Mdl.Menus (1) := (Caption => M_SIGNAL_TXT'Access, Mnemonic => 'S');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Menus (3) := (Caption => M_HELP_TXT'Access, Mnemonic => 'e');
      Mdl.Item_Count := 8;
      Mdl.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => Chord_N, Mnemonic => 'N', Command => CMD_NEW_CHAT, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_SEARCH_TXT'Access, Hint => Chord_F, Mnemonic => 'S', Command => CMD_SEARCH, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => MI_ALERTS_TXT'Access, Mnemonic => 'N', Command => CMD_ALERTS, Checked => V.Model.Desktop_Alerts, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => MI_MUTE_TXT'Access, Mnemonic => 'M', Command => CMD_MUTE, others => <>);
      Mdl.Items (6) := (Parent => 3, Caption => MI_SEC_TXT'Access, Hint => Chord_I, Mnemonic => 'S', Command => CMD_SECURITY, others => <>);
      Mdl.Items (7) := (Parent => 3, Caption => MI_QR_TXT'Access, Mnemonic => 'L', Command => CMD_LINK_QR, Separator => True, others => <>);
      Mdl.Items (8) := (Parent => 3, Caption => MI_ABOUT_TXT'Access, Mnemonic => 'A', Command => CMD_ABOUT, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Sync_Search (V : in out View_State) is
      S : constant String := Search_Edits.Content (V.Search);
      L : constant Natural := Natural'Min (S'Length, V.Model.Search_Query'Length);
   begin
      V.Model.Search_Query := [others => ' '];
      if L > 0 then
         V.Model.Search_Query (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      V.Model.Search_Len := L;
      V.List_Scroll := 0;
   end Sync_Search;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice'Length);
   begin
      V.Notice_Len := N;
      if N > 0 then
         V.Notice (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   procedure Load_Icons (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_Small (Slot : Small_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Small_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Small_Icons (Slot));
            end if;
         end if;
      end Load_Small;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Hero_Icons (Slot));
            end if;
         end if;
      end Load_Hero;

      Found_Empty : Boolean := False;
      St_Empty    : Codec.Decode_Status;
   begin
      if V.Icons_Ready then
         return;
      end if;
      V.Icons_Ready := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_Small (Icon_New,        "signal");
      Load_Small (Icon_Security,   "secure");
      Load_Small (Icon_Alerts,     "alerts");
      Load_Small (Icon_Alerts_Off, "alerts-off");
      Load_Small (Icon_Attach,     "attach");
      Load_Small (Icon_Timer,      "timer");
      Load_Small (Icon_Send,       "send");
      Load_Small (Icon_Verify,     "fingerprint");
      Load_Small (Icon_Rekey,      "sync");
      Load_Small (Icon_Copy,       "clipboard");
      Load_Small (Icon_Qr_Code,    "qr-code");
      Load_Small (Icon_Lock,       "lock");
      Load_Small (Icon_Warning,    "warning");
      Load_Small (Icon_Team,       "team");

      Load_Hero (Hero_Secure,  "secure");
      Load_Hero (Hero_Warning, "warning");
      Load_Hero (Hero_Qr_Code, "qr-code");
      Load_Hero (Hero_Signal,  "signal");

      if Status = Codec.OK then
         Icons.Load_From_Pack_Name
           (V.Empty_Signal_Icon, CuBit.UI.Symbols.Bytes, Pack, "signal", Found_Empty, St_Empty);
         if not (Found_Empty and then St_Empty = Codec.OK) then
            Icons.Clear (V.Empty_Signal_Icon);
         end if;
      end if;
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      if not Icons.Is_Loaded (V.Empty_Signal_Icon) then
         return False;
      end if;
      for K in Small_Icon_Kind loop
         if not Icons.Is_Loaded (V.Small_Icons (K)) then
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

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
      Acc : Boolean := False;
   begin
      SM.Initialize (V.Model, Seed_Demo => Seed_Demo);
      Search_Edits.Initialize (V.Search, "", Acc);
      Compose_Edits.Initialize (V.Composer, "", Acc);
      pragma Unreferenced (Acc);
      V.Focus := Focus_Composer;
      V.List_Scroll := 0;
      V.Thread_Scroll := 0;
      V.Thread_Pin_Bottom := True;
      V.Drawer_Scroll := 0;
      V.Notice_Len := 0;
      TT.Clear (V.Tips);
      Load_Icons (V);
   end Initialize;

   procedure Shutdown (V : in out View_State) is
   begin
      SM.Shutdown (V.Model);
   end Shutdown;

   --  Word-wrap a message body into up to 6 lines that fit Max_W pixels cleanly.
   type Wrapped_Lines is array (1 .. 6) of String (1 .. 96);
   type Wrapped_Lens  is array (1 .. 6) of Natural;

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
      if Text'Length = 0 or else Max_W < 40 then
         return;
      end if;

      while Pos <= Text'Last and then Count < Wrapped_Lines'Last loop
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
      R      : UI.Rect;
      Bg     : Interfaces.Unsigned_32;
      Init_S : String;
      Colors : UI.Theme)
   is
      IW : constant Natural := UI.Emphasis_Text_Width (Init_S);
      TH : constant Natural := UI.UI_Text_Height;
      TX : constant Natural := R.x + (if R.w > IW then (R.w - IW) / 2 else 2);
      TY : constant Natural := R.y + (if R.h > TH then (R.h - TH) / 2 else 2);
      Top_Col : constant UI.Color := UI.Blend (UI.Color (16#FFFF_FFFF#), UI.Color (Bg), 26);
      Bot_Col : constant UI.Color := UI.Blend (UI.Color (16#FF00_0000#), UI.Color (Bg), 32);
   begin
      if UI.Is_Empty (R) then
         return;
      end if;
      UI.Fill_Vertical_Gradient (C, R, Top_Col, Bot_Col);
      UI.Stroke_Rect (C, R, Colors.highlight, Colors.edge);
      UI.Draw_Emphasis_Text_Transparent (UI.With_Clip (C, R), TX, TY, Init_S, UI.Color (16#FFFF_FFFF#));
   end Draw_Avatar_Badge;

   procedure Draw_Conversation_List
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Colors : UI.Theme;
      Allow_Input : Boolean)
   is
      LR        : constant UI.Rect := V.List_Rect;
      Inner     : UI.Rect;
      View_R    : UI.Rect;
      SB_R      : UI.Rect;
      Total_H   : Natural;
      Need_SB   : Boolean;
      Scroll_Res : UI.Widget_Result;
      pragma Warnings (Off, Scroll_Res);
   begin
      if UI.Is_Empty (LR) or else LR.w < 24 or else LR.h < 24 then
         return;
      end if;
      UI.Draw_Sunken_Box (C, LR, Colors.field, Colors);
      Inner := (LR.x + 2, LR.y + 2, UI.Sub_Clamp (LR.w, 4), UI.Sub_Clamp (LR.h, 4));

      V.Row_Count := 0;
      for I in 1 .. V.Model.Chat_Count loop
         if SM.Matches_Filter (V.Model, I) then
            V.Row_Count := V.Row_Count + 1;
            V.Row_Map (V.Row_Count) := I;
         end if;
      end loop;

      if V.Row_Count = 0 then
         V.List_Scroll := 0;
         V.List_Max_Scroll := 0;
         declare
            Clip : constant UI.Canvas := UI.With_Clip (C, Inner);
            Msg1 : constant String :=
              (if V.Model.Chat_Count = 0 then "No conversations yet" else "No matching chats");
            Msg2 : constant String :=
              (if V.Model.Chat_Count = 0 then "Link a device to sync." else "Try another filter.");
         begin
            UI.Draw_Emphasis_Text_Transparent (Clip, Inner.x + 12, Inner.y + 16, Msg1, Colors.text);
            UI.Draw_UI_Text_Transparent (Clip, Inner.x + 12, Inner.y + 38, Msg2, Colors.muted);
         end;
         return;
      end if;

      Total_H := V.Row_Count * CHAT_ROW_HEIGHT;
      Need_SB := Total_H > Inner.h and then Inner.w > 24;
      if Need_SB then
         View_R := (Inner.x, Inner.y, Inner.w - 16, Inner.h);
         SB_R := (Inner.x + Inner.w - 14, Inner.y, 14, Inner.h);
         V.List_Max_Scroll := Total_H - Inner.h;
      else
         View_R := Inner;
         SB_R := (0, 0, 0, 0);
         V.List_Max_Scroll := 0;
      end if;
      V.List_Scroll := Natural'Min (V.List_Scroll, V.List_Max_Scroll);

      if Need_SB and then Allow_Input then
         Widgets.Vertical_Scrollbar
           (C, UI_St, Map, ID_LIST_SCROLL, SB_R, LR, Colors,
            0, Total_H - 1, V.List_Scroll, Scroll_Res, Inner.h,
            retainedInput => True, wheelArea => LR, wheelStep => CHAT_ROW_HEIGHT);
         V.List_Scroll := Natural'Min (V.List_Scroll, V.List_Max_Scroll);
      end if;

      declare
         Clip : constant UI.Canvas := UI.With_Clip (C, View_R);
         Dark : constant Boolean := UI.Is_Dark_Theme (Colors);
         Alt_Bg : constant UI.Color :=
           (if Dark then UI.Blend (Colors.panel, Colors.field, 90)
            else UI.Blend (Colors.panel, Colors.field, 140));
         Sep_Col : constant UI.Color :=
           (if Dark then Colors.edge else UI.Blend (Colors.edge, Colors.field, 120));
      begin
         for Pos in 1 .. V.Row_Count loop
            declare
               Idx      : constant Positive := Positive (V.Row_Map (Pos));
               Chat     : SM.Chat_Thread renames V.Model.Chats (Idx);
               Signed_Y : constant Integer :=
                 Integer (View_R.y) + (Pos - 1) * CHAT_ROW_HEIGHT - Integer (V.List_Scroll);
            begin
               if Signed_Y + CHAT_ROW_HEIGHT > Integer (View_R.y)
                 and then Signed_Y < Integer (View_R.y + View_R.h)
               then
                  declare
                     Vis_Top : constant Natural := Natural'Max (View_R.y, Natural (Integer'Max (0, Signed_Y)));
                     Vis_Bot : constant Natural :=
                       Natural'Min (View_R.y + View_R.h,
                                    Natural (Integer'Max (0, Signed_Y + CHAT_ROW_HEIGHT)));
                     Hit_R   : constant UI.Rect :=
                       (View_R.x, Vis_Top, View_R.w,
                        (if Vis_Bot > Vis_Top then Vis_Bot - Vis_Top else 0));
                     RY      : constant Natural := Natural (Integer'Max (0, Signed_Y));
                     Sel     : constant Boolean := (Idx = V.Model.Selected_Chat);
                     Hot     : constant Boolean :=
                       Allow_Input and then UI_St.pointer.enabled
                       and then UI.Point_In_Rect (UI_St.pointer.x, UI_St.pointer.y, Hit_R);
                     Row_ID  : constant Ctrls.Control_ID := ID_ROW_BASE + Ctrls.Control_ID (Pos);
                     Name_Col : constant UI.Color :=
                       (if Sel then UI.Color (16#FFFF_FFFF#) else Colors.text);
                     Sub_Col  : constant UI.Color :=
                       (if Sel then UI.Blend (UI.Color (16#FFFF_FFFF#), Colors.accent, 210)
                        else Colors.muted);
                  begin
                     if Allow_Input and then not UI.Is_Empty (Hit_R) then
                        Ctrls.Add_Button (Map, Row_ID, Hit_R, View_R);
                        Ctrls.Record_Semantic
                          (Map, Row_ID, A11y.Role_List_Item, Hit_R, SM.Chat_Name (Chat),
                           state => (Selected => Sel, others => False));
                     end if;

                     if Signed_Y >= 0 then
                        if Sel then
                           UI.Fill_Rect (Clip, (View_R.x, RY, View_R.w, CHAT_ROW_HEIGHT - 1), Colors.accent);
                        elsif Hot then
                           UI.Fill_Rect
                             (Clip, (View_R.x, RY, View_R.w, CHAT_ROW_HEIGHT - 1),
                              UI.Blend (Colors.accent, Colors.field, (if Dark then 45 else 28)));
                        elsif Pos mod 2 = 0 then
                           UI.Fill_Rect (Clip, (View_R.x, RY, View_R.w, CHAT_ROW_HEIGHT - 1), Alt_Bg);
                        end if;
                        UI.Fill_Rect (Clip, (View_R.x + 8, RY + CHAT_ROW_HEIGHT - 1, UI.Sub_Clamp (View_R.w, 16), 1), Sep_Col);

                        Draw_Avatar_Badge
                          (Clip, (View_R.x + 8, RY + 10, 36, 36),
                           (if Sel then 16#FF14_4D61# else Chat.Avatar_Color), Chat.Initials, Colors);

                        declare
                           Text_X   : constant Natural := View_R.x + 52;
                           Time_S   : constant String :=
                             (if Chat.Last_Time_Len > 0 then Chat.Last_Time (1 .. Chat.Last_Time_Len) else "");
                           Time_W   : constant Natural := UI.UI_Text_Width (Time_S);
                           Right_X  : constant Natural := View_R.x + UI.Sub_Clamp (View_R.w, 8);
                           Name_End : constant Natural :=
                             (if Right_X > Time_W + 8 then Right_X - Time_W - 8 else Right_X);
                           Name_Max : constant Natural :=
                             (if Name_End > Text_X then Name_End - Text_X else 0);
                           --  Trailing status indicators on line 2 (right to left)
                           Trail_X  : Natural := Right_X;
                        begin
                           if Time_S'Length > 0 and then Right_X > Time_W + Text_X then
                              UI.Draw_UI_Text_Transparent (Clip, Right_X - Time_W, RY + 9, Time_S, Sub_Col);
                           end if;

                           --  Optional subtle group icon before contact name
                           declare
                              Name_X   : Natural := Text_X;
                              Eff_Max  : Natural := Name_Max;
                           begin
                              if Chat.Is_Group and then Icons.Is_Loaded (V.Small_Icons (Icon_Team))
                                and then Eff_Max > 24
                              then
                                 Icons.Draw_Icon
                                   (Clip, (Name_X, RY + 9, 16, 16), V.Small_Icons (Icon_Team),
                                    Use_Tint => False);
                                 Name_X := Name_X + 19;
                                 Eff_Max := UI.Sub_Clamp (Eff_Max, 19);
                              end if;
                              UI.Draw_Emphasis_Text_Transparent
                                (Clip, Name_X, RY + 9, Elide_Snippet (SM.Chat_Name (Chat), Eff_Max), Name_Col);
                           end;

                           --  Line 2 trailing indicators: Unread count, Muted icon, Unverified warning icon
                           if Chat.Unread_Count > 0 and then Trail_X > Text_X + 26 then
                              declare
                                 US : constant String := Trim_Nat (Chat.Unread_Count);
                                 UW : constant Natural := UI.Emphasis_Text_Width (US);
                                 BW : constant Natural := Natural'Max (20, UW + 10);
                                 BX : constant Natural := Trail_X - BW;
                              begin
                                 UI.Fill_Rect
                                   (Clip, (BX, RY + 31, BW, 18),
                                    (if Sel then UI.Color (16#FFFF_FFFF#) else Colors.accent));
                                 UI.Draw_Emphasis_Text_Transparent
                                   (Clip, BX + (BW - UW) / 2, RY + 32, US,
                                    (if Sel then Colors.accent else UI.Color (16#FFFF_FFFF#)));
                                 Trail_X := UI.Sub_Clamp (BX, 4);
                              end;
                           end if;

                           if Chat.Muted and then Icons.Is_Loaded (V.Small_Icons (Icon_Alerts_Off))
                             and then Trail_X > Text_X + 20
                           then
                              Trail_X := Trail_X - 16;
                              Icons.Draw_Icon
                                (Clip, (Trail_X, RY + 32, 16, 16), V.Small_Icons (Icon_Alerts_Off),
                                 Use_Tint => False);
                              Trail_X := UI.Sub_Clamp (Trail_X, 4);
                           end if;

                           if not Chat.Verified and then Icons.Is_Loaded (V.Small_Icons (Icon_Warning))
                             and then Trail_X > Text_X + 20
                           then
                              Trail_X := Trail_X - 16;
                              Icons.Draw_Icon
                                (Clip, (Trail_X, RY + 32, 16, 16), V.Small_Icons (Icon_Warning),
                                 Use_Tint => False);
                              Trail_X := UI.Sub_Clamp (Trail_X, 4);
                           end if;

                           declare
                              Prev_Max : constant Natural :=
                                (if Trail_X > Text_X + 4 then Trail_X - Text_X - 4 else 0);
                           begin
                              UI.Draw_UI_Text_Transparent
                                (Clip, Text_X, RY + 32, Elide_Snippet (SM.Chat_Preview (Chat), Prev_Max), Sub_Col);
                           end;
                        end;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end;
   end Draw_Conversation_List;

   procedure Draw_Message_Thread
     (V           : in out View_State;
      C           : UI.Canvas;
      UI_St       : in out UI.State.UI_State;
      Map         : in out Ctrls.Control_Map;
      Colors      : UI.Theme;
      Allow_Input : Boolean)
   is
      MR : constant UI.Rect := V.Thread_Rect;
   begin
      if UI.Is_Empty (MR) or else MR.w < 40 or else MR.h < 40 then
         return;
      end if;
      UI.Draw_Sunken_Box (C, MR, Colors.field, Colors);

      if V.Model.Chat_Count = 0 or else V.Model.Selected_Chat not in 1 .. V.Model.Chat_Count then
         return;
      end if;

      declare
         Chat       : SM.Chat_Thread renames V.Model.Chats (V.Model.Selected_Chat);
         Inner      : constant UI.Rect := (MR.x + 2, MR.y + 2, UI.Sub_Clamp (MR.w, 4), UI.Sub_Clamp (MR.h, 4));
         Pad_X      : constant Natural := 12;
         Pad_Y      : constant Natural := 6;
         Line_H     : constant Natural := M.Line_Height;
         Header_H   : constant Natural := 26;
         Bub_Gap    : constant Natural := 8;

         type Bubble_Layout is record
            Lines       : Wrapped_Lines;
            Lens        : Wrapped_Lens;
            LCnt        : Natural := 0;
            Show_Sender : Boolean := False;
            Bub_W       : Natural := 0;
            Bub_H       : Natural := 0;
            Y_Offset    : Natural := 0;
         end record;
         Layouts : array (1 .. SM.MAX_MSGS) of Bubble_Layout;
         Total_H : Natural := 0;

         procedure Compute_Layout (Avail_W : Natural) is
            Max_BW : constant Natural := Natural'Max (160, (Avail_W * 68) / 100);
            Cur_Y  : Natural := 12 + Header_H;
         begin
            for I in 1 .. Chat.Msg_Count loop
               declare
                  Msg        : SM.Message_Item renames Chat.Messages (I);
                  L          : Bubble_Layout renames Layouts (I);
                  Max_Line_W : Natural := 80;
                  Meta_S     : constant String :=
                    SM.Msg_Time (Msg)
                    & (if Msg.Outgoing then (if Msg.Read_Receipt then "  ✓✓" else "  ✓") else "");
                  Meta_W     : constant Natural := UI.UI_Text_Width (Meta_S);
               begin
                  L.Show_Sender := Chat.Is_Group and then not Msg.Outgoing;
                  Wrap_Text (SM.Msg_Body (Msg), UI.Sub_Clamp (Max_BW, 2 * Pad_X), L.Lines, L.Lens, L.LCnt);
                  if L.LCnt = 0 then
                     L.LCnt := 1;
                  end if;
                  for K in 1 .. L.LCnt loop
                     if L.Lens (K) > 0 then
                        Max_Line_W := Natural'Max (Max_Line_W, UI.UI_Text_Width (L.Lines (K) (1 .. L.Lens (K))));
                     end if;
                  end loop;
                  if L.Show_Sender then
                     Max_Line_W := Natural'Max (Max_Line_W, UI.Emphasis_Text_Width (SM.Msg_Sender (Msg)));
                  end if;
                  L.Bub_W := Natural'Min (Max_BW, Natural'Max (Max_Line_W, Meta_W + 20) + 2 * Pad_X);
                  L.Bub_H := Pad_Y * 2 + L.LCnt * Line_H + 16 + (if L.Show_Sender then 18 else 0);
                  L.Y_Offset := Cur_Y;
                  Cur_Y := Cur_Y + L.Bub_H + Bub_Gap;
               end;
            end loop;
            Total_H := Cur_Y + 8;
         end Compute_Layout;

         Need_SB    : Boolean;
         View_R     : UI.Rect;
         SB_R       : UI.Rect;
         Scroll_Res : UI.Widget_Result;
         pragma Warnings (Off, Scroll_Res);
      begin
         Compute_Layout (Inner.w);
         Need_SB := Total_H > Inner.h and then Inner.w > 32;
         if Need_SB then
            View_R := (Inner.x, Inner.y, Inner.w - 16, Inner.h);
            SB_R := (Inner.x + Inner.w - 14, Inner.y, 14, Inner.h);
            Compute_Layout (View_R.w);
            V.Thread_Max_Scroll := (if Total_H > View_R.h then Total_H - View_R.h else 0);
         else
            View_R := Inner;
            SB_R := (0, 0, 0, 0);
            V.Thread_Max_Scroll := 0;
         end if;

         if V.Thread_Pin_Bottom then
            V.Thread_Scroll := V.Thread_Max_Scroll;
         else
            V.Thread_Scroll := Natural'Min (V.Thread_Scroll, V.Thread_Max_Scroll);
         end if;

         if Need_SB and then Allow_Input then
            declare
               Old_S : constant Natural := V.Thread_Scroll;
            begin
               Widgets.Vertical_Scrollbar
                 (C, UI_St, Map, ID_THREAD_SCROLL, SB_R, MR, Colors,
                  0, Total_H - 1, V.Thread_Scroll, Scroll_Res, View_R.h,
                  retainedInput => True, wheelArea => MR, wheelStep => 44);
               V.Thread_Scroll := Natural'Min (V.Thread_Scroll, V.Thread_Max_Scroll);
               if V.Thread_Scroll /= Old_S then
                  V.Thread_Pin_Bottom := (V.Thread_Scroll >= V.Thread_Max_Scroll);
               end if;
            end;
         end if;

         declare
            Clip : constant UI.Canvas := UI.With_Clip (C, View_R);
            Dark : constant Boolean := UI.Is_Dark_Theme (Colors);
            Out_Hi  : constant UI.Color := UI.Blend (UI.Color (16#FFFF_FFFF#), Colors.accent, 60);
            Out_Sh  : constant UI.Color := UI.Blend (UI.Color (16#FF00_0000#), Colors.accent, 85);
            Out_Bot : constant UI.Color := UI.Blend (UI.Color (16#FF00_0000#), Colors.accent, 22);
            Cap_Y   : constant Integer := Integer (View_R.y) + 12 - Integer (V.Thread_Scroll);
            Cap_Txt : constant String := "End-to-end encrypted with Signal PQXDH";
            Cap_W   : constant Natural := UI.UI_Text_Width (Cap_Txt) + 22;
            Cap_X   : constant Natural := View_R.x + (if View_R.w > Cap_W then (View_R.w - Cap_W) / 2 else 8);
         begin
            --  Quiet E2EE caption (plain muted text + crisp 16px lock icon, NOT a badge pill)
            if Cap_Y >= Integer (View_R.y) and then Cap_Y + 18 <= Integer (View_R.y + View_R.h) then
               declare
                  Y_Nat : constant Natural := Natural (Cap_Y);
               begin
                  if Icons.Is_Loaded (V.Small_Icons (Icon_Lock)) then
                     Icons.Draw_Icon (Clip, (Cap_X, Y_Nat, 16, 16), V.Small_Icons (Icon_Lock), Use_Tint => False);
                  end if;
                  UI.Draw_UI_Text_Transparent (Clip, Cap_X + 22, Y_Nat, Cap_Txt, Colors.muted);
               end;
            end if;

            for I in 1 .. Chat.Msg_Count loop
               declare
                  Msg      : SM.Message_Item renames Chat.Messages (I);
                  L        : Bubble_Layout renames Layouts (I);
                  Signed_Y : constant Integer :=
                    Integer (View_R.y) + Integer (L.Y_Offset) - Integer (V.Thread_Scroll);
               begin
                  if Signed_Y + Integer (L.Bub_H) > Integer (View_R.y)
                    and then Signed_Y < Integer (View_R.y + View_R.h)
                    and then Signed_Y >= 0
                  then
                     declare
                        Cur_Y  : constant Natural := Natural (Signed_Y);
                        Bub_X  : constant Natural :=
                          (if Msg.Outgoing
                           then View_R.x + UI.Sub_Clamp (View_R.w, 14 + L.Bub_W)
                           else View_R.x + 14);
                        Bub_R  : constant UI.Rect := (Bub_X, Cur_Y, L.Bub_W, L.Bub_H);
                        Meta_S : constant String :=
                          SM.Msg_Time (Msg)
                          & (if Msg.Outgoing then (if Msg.Read_Receipt then "  ✓✓" else "  ✓") else "");
                        Meta_W : constant Natural := UI.UI_Text_Width (Meta_S);
                        TY     : Natural := Cur_Y + Pad_Y;
                        Txt_Col : constant UI.Color :=
                          (if Msg.Outgoing then UI.Color (16#FFFF_FFFF#) else Colors.text);
                        Time_Col : constant UI.Color :=
                          (if Msg.Outgoing
                           then UI.Blend (UI.Color (16#FFFF_FFFF#), Colors.accent, 200)
                           else Colors.muted);
                        Sender_Col : constant UI.Color :=
                          (if Dark then UI.Blend (UI.Color (16#FFFF_FFFF#), Colors.accent, 110)
                           else Colors.accent);
                     begin
                        if Msg.Outgoing then
                           UI.Fill_Vertical_Gradient (Clip, Bub_R, Colors.accent, Out_Bot);
                           UI.Stroke_Rect (Clip, Bub_R, Out_Hi, Out_Sh);
                        else
                           UI.Draw_Raised_Box (Clip, Bub_R, Colors);
                        end if;

                        if L.Show_Sender then
                           UI.Draw_Emphasis_Text_Transparent (Clip, Bub_X + Pad_X, TY, SM.Msg_Sender (Msg), Sender_Col);
                           TY := TY + 18;
                        end if;
                        for K in 1 .. L.LCnt loop
                           if L.Lens (K) > 0 then
                              UI.Draw_UI_Text_Transparent
                                (Clip, Bub_X + Pad_X, TY + (K - 1) * Line_H,
                                 L.Lines (K) (1 .. L.Lens (K)), Txt_Col);
                           end if;
                        end loop;
                        UI.Draw_UI_Text_Transparent
                          (Clip, Bub_X + UI.Sub_Clamp (L.Bub_W, Pad_X + Meta_W),
                           Cur_Y + UI.Sub_Clamp (L.Bub_H, 19), Meta_S, Time_Col);
                     end;
                  end if;
               end;
            end loop;
         end;
      end;
   end Draw_Message_Thread;

   procedure Draw_Safety_Number_Grid
     (V      : View_State;
      C      : UI.Canvas;
      Colors : UI.Theme)
   is
      Grid_R : constant UI.Rect := B.Bounds (V.Layout, ID_SAFETY_GRID);
   begin
      if UI.Is_Empty (Grid_R)
        or else V.Model.Chat_Count = 0
        or else V.Model.Selected_Chat not in 1 .. V.Model.Chat_Count
      then
         return;
      end if;
      declare
         Clip : constant UI.Canvas := BR.Clipped_Canvas (C, V.Layout, ID_SAFETY_GRID);
         Chat : SM.Chat_Thread renames V.Model.Chats (V.Model.Selected_Chat);
      begin
         UI.Draw_Sunken_Box (Clip, Grid_R, Colors.field, Colors);
         for Row in 1 .. 3 loop
            declare
               S  : constant String := CS.Safety_Number_Row (Chat.Safety_Digits, Row);
               TW : constant Natural := UI.Code_Text_Width (S);
               TX : constant Natural := Grid_R.x + (if Grid_R.w > TW then (Grid_R.w - TW) / 2 else 6);
            begin
               UI.Draw_Code_Text_Transparent (Clip, TX, Grid_R.y + 8 + (Row - 1) * 20, S, Colors.text);
            end;
         end loop;
      end;
   end Draw_Safety_Number_Grid;

   procedure Draw_QR_Block
     (V      : View_State;
      C      : UI.Canvas;
      Colors : UI.Theme)
   is
      QR_R : constant UI.Rect := B.Bounds (V.Layout, ID_QR_CANVAS);
   begin
      if UI.Is_Empty (QR_R) or else QR_R.w < 40 or else QR_R.h < 40 then
         return;
      end if;
      declare
         Clip : constant UI.Canvas := BR.Clipped_Canvas (C, V.Layout, ID_QR_CANVAS);
         Pad  : constant Natural := 10;
         Max_Side : constant Natural := Natural'Min (UI.Sub_Clamp (QR_R.w, 2 * Pad), UI.Sub_Clamp (QR_R.h, 2 * Pad));
         Cell : constant Natural := Natural'Max (3, Natural'Min (6, Max_Side / CS.QR_SIZE));
         QR_W : constant Natural := Cell * CS.QR_SIZE;
         Box_W : constant Natural := QR_W + 2 * Pad;
         BX   : constant Natural := QR_R.x + (if QR_R.w > Box_W then (QR_R.w - Box_W) / 2 else 0);
         BY   : constant Natural := QR_R.y + (if QR_R.h > Box_W then (QR_R.h - Box_W) / 2 else 0);
      begin
         UI.Fill_Rect (Clip, (BX, BY, Box_W, Box_W), UI.Color (16#FFFF_FFFF#));
         UI.Stroke_Rect (Clip, (BX, BY, Box_W, Box_W), Colors.edge, Colors.highlight);
         for R in 0 .. CS.QR_SIZE - 1 loop
            for Col in 0 .. CS.QR_SIZE - 1 loop
               if V.Model.Link_QR (R, Col) then
                  UI.Fill_Rect
                    (Clip, (BX + Pad + Col * Cell, BY + Pad + R * Cell, Cell, Cell),
                     UI.Color (16#FF11_1827#));
               end if;
            end loop;
         end loop;
      end;
   end Draw_QR_Block;

   procedure Build_Inspector_Pane
     (V           : in out View_State;
      Has_Chat    : Boolean;
      Fixed_Width : Natural)
   is
      Width_Policy : constant B.Growth := (if Fixed_Width > 0 then B.Shrink_Wrap else B.Fill);
   begin
      B.Begin_Section
        (V.Layout, "Inspector",
         Padding       => M.Space_S,
         Spacing       => M.Space_S,
         Width_Growth  => Width_Policy,
         Height_Growth => B.Fill);

         B.Add_Segmented
           (V.Layout, "Security|Link QR|About",
            SM.Drawer_Tab'Pos (V.Model.Drawer_Active), ID_DRAWER_SEG);

         B.Begin_Scroll
           (V.Layout, ID_DRAWER_SCROLL,
            Scroll_Y     => V.Drawer_Scroll,
            Min_Height   => 120,
            Padding      => M.Space_XS,
            Spacing      => M.Space_S,
            Width_Growth => B.Fill,
            Height_Growth => B.Fill);

            if V.Model.Drawer_Active = SM.Tab_Security then
               declare
                  Is_Verified : constant Boolean :=
                    Has_Chat and then V.Model.Chats (V.Model.Selected_Chat).Verified;
                  Hero_K : constant Hero_Icon_Kind :=
                    (if Has_Chat and then not Is_Verified then Hero_Warning else Hero_Secure);
                  Hdr_Title : constant String :=
                    (if Has_Chat then SM.Chat_Name (V.Model.Chats (V.Model.Selected_Chat))
                     else "Safety Number");
               begin
                  B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Icon (V.Layout, Hero_Slot (Hero_K), Edge => 32);
                     B.Begin_Column (V.Layout, Spacing => 2, Width_Growth => B.Fill);
                        B.Add_Label (V.Layout, Hdr_Title, B.Heading_Text, Fill => True);
                        if Has_Chat and then not Is_Verified then
                           B.Add_Badge (V.Layout, "Unverified Key", B.Badge_Danger);
                        elsif Has_Chat then
                           B.Add_Label (V.Layout, "Verified safety number", B.Muted_Text, Fill => True);
                        else
                           B.Add_Label (V.Layout, "No active conversation", B.Muted_Text, Fill => True);
                        end if;
                     B.End_Box (V.Layout);
                     B.Add_Context_Help
                       (V.Layout, ID_HELP_SAFETY,
                        Title => "Safety Numbers",
                        Text  => "Compare these 60 digits with your contact to confirm identity."
                                 & ASCII.LF
                                 & "Matching digits prove no intermediary is intercepting the session. "
                                 & "Re-Key performs a fresh PQXDH (ML-KEM-1024) key exchange.");
                  B.End_Box (V.Layout);

                  if Has_Chat then
                     declare
                        SN_Sample : constant String :=
                          CS.Safety_Number_Row (V.Model.Chats (V.Model.Selected_Chat).Safety_Digits, 1);
                        Grid_Min  : constant B.Extent :=
                          B.Extent (Natural'Max (220, UI.Code_Text_Width (SN_Sample) + 20));
                     begin
                        B.Begin_Section (V.Layout, "60-Digit Safety Number", Padding => M.Space_S, Spacing => M.Space_S);
                           B.Add_Block
                             (V.Layout, ID_SAFETY_GRID,
                              B.Expand_Hint (Minimum => Grid_Min, Preferred => Grid_Min + 8),
                              B.Fixed_Hint (74));
                           B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
                              BR.Add_Icon_Button
                                (V.Layout, (if Is_Verified then "Unverify" else "Verify"), ID_BTN_VERIFY,
                                 Icon_Slot => Small_Slot (Icon_Verify), Icon_Size => 16);
                              BR.Add_Icon_Button
                                (V.Layout, "Re-Key", ID_BTN_RESET,
                                 Icon_Slot => Small_Slot (Icon_Rekey), Icon_Size => 16);
                              BR.Add_Icon_Button
                                (V.Layout, "Copy", ID_BTN_COPY_SN,
                                 Icon_Slot => Small_Slot (Icon_Copy), Icon_Size => 16,
                                 Accessible_Name => "Copy safety number");
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     end;
                  else
                     B.Add_Wrapping_Label
                       (V.Layout, "Link a Signal device to inspect contact safety numbers.", B.Muted_Text);
                  end if;

                  B.Begin_Section (V.Layout, "Encryption & Vault", Padding => M.Space_S, Spacing => M.Space_XS);
                     B.Begin_Form (V.Layout, Row_Spacing => M.Space_XS, Label_Gap => M.Space_M);
                        B.Begin_Form_Row (V.Layout, "Protocol", Label_Style => B.Muted_Text);
                           B.Add_Label (V.Layout, CS.Protocol_Version_String, B.Body_Text, Fill => True);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "PQ KEM", Label_Style => B.Muted_Text);
                           B.Add_Label (V.Layout, "ML-KEM-1024", B.Body_Text, Fill => True);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "Ratchet", Label_Style => B.Muted_Text);
                           B.Add_Label (V.Layout, "Double + SPQR", B.Body_Text, Fill => True);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "Vault", Label_Style => B.Muted_Text);
                           B.Add_Label (V.Layout, "AES-256-GCM", B.Body_Text, Fill => True);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               end;

            elsif V.Model.Drawer_Active = SM.Tab_Link_QR then
               B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Icon (V.Layout, Hero_Slot (Hero_Qr_Code), Edge => 32);
                  B.Begin_Column (V.Layout, Spacing => 2, Width_Growth => B.Fill);
                     B.Add_Label (V.Layout, "Link Secondary Device", B.Heading_Text, Fill => True);
                     B.Add_Label (V.Layout, "Scan with Signal on phone", B.Muted_Text, Fill => True);
                  B.End_Box (V.Layout);
                  B.Add_Context_Help
                    (V.Layout, ID_HELP_LINK_QR,
                     Title => "Device Linking",
                     Text  => "Open Signal on your phone -> Settings -> Linked Devices."
                              & ASCII.LF
                              & "Scan this QR code to pair CuBit Signal as a linked client. "
                              & "Identity keys remain sealed on your devices.");
               B.End_Box (V.Layout);

               B.Add_Block
                 (V.Layout, ID_QR_CANVAS,
                  B.Expand_Hint (Minimum => 180, Preferred => 220),
                  B.Fixed_Hint (188));

               B.Begin_Section (V.Layout, "Pairing Details", Padding => M.Space_S, Spacing => M.Space_XS);
                  B.Begin_Form (V.Layout, Row_Spacing => M.Space_XS, Label_Gap => M.Space_M);
                     B.Begin_Form_Row (V.Layout, "Account", Label_Style => B.Muted_Text);
                        B.Add_Label
                          (V.Layout, V.Model.Local_ID (1 .. V.Model.Local_ID_Len), B.Code_Text, Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Vault", Label_Style => B.Muted_Text);
                        B.Add_Label (V.Layout, "AES-256-GCM", B.Body_Text, Fill => True);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

            else
               B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Icon (V.Layout, Hero_Slot (Hero_Signal), Edge => 32);
                  B.Begin_Column (V.Layout, Spacing => 2, Width_Growth => B.Fill);
                     B.Add_Label (V.Layout, "CuBit Signal", B.Heading_Text, Fill => True);
                     B.Add_Label (V.Layout, "Private encrypted messenger", B.Muted_Text, Fill => True);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               B.Begin_Section (V.Layout, "About", Padding => M.Space_S, Spacing => M.Space_XS);
                  B.Begin_Form (V.Layout, Row_Spacing => M.Space_XS, Label_Gap => M.Space_M);
                     B.Begin_Form_Row (V.Layout, "Engine", Label_Style => B.Muted_Text);
                        B.Add_Label (V.Layout, CS.Protocol_Version_String, B.Body_Text, Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "PQ KEM", Label_Style => B.Muted_Text);
                        B.Add_Label (V.Layout, "ML-KEM-1024", B.Body_Text, Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "License", Label_Style => B.Muted_Text);
                        B.Add_Label (V.Layout, "AGPL-3.0-only", B.Body_Text, Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Messages", Label_Style => B.Muted_Text);
                        B.Add_Label (V.Layout, Trim_Nat (V.Model.Total_Encrypted) & " encrypted", B.Body_Text, Fill => True);
                     B.End_Box (V.Layout);
                     B.Begin_Form_Row (V.Layout, "Credits", Label_Style => B.Muted_Text);
                        B.Add_Label (V.Layout, "Signal Messenger", B.Muted_Text, Fill => True);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            end if;
         B.End_Box (V.Layout);

         B.Begin_Action_Bar (V.Layout, Trailing => True);
            B.Add_Button
              (V.Layout, (if Fixed_Width = 0 then "Back to Chat" else "Hide Panel"), ID_BTN_CLOSE_DR);
         B.End_Box (V.Layout);
      B.End_Box (V.Layout);
   end Build_Inspector_Pane;

   procedure Build_Chat_Pane (V : in out View_State; Has_Chat : Boolean) is
   begin
      if not Has_Chat then
         B.Begin_Panel
           (V.Layout, Sunken => True,
            Padding => M.Space_XL, Spacing => M.Space_M,
            Width_Growth => B.Fill, Height_Growth => B.Fill);
            B.Add_Icon (V.Layout, Slot_Empty_Hero, Edge => 48);
            B.Add_Label (V.Layout, "Welcome to CuBit Signal", B.Heading_Text);
            B.Add_Wrapping_Label
              (V.Layout,
               "No conversations yet. Link your Signal phone app to sync your chats with post-quantum end-to-end encryption.",
               B.Muted_Text);
            B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
               BR.Add_Icon_Button
                 (V.Layout, "Link Signal Device", ID_BTN_LINK,
                  Icon_Slot => Small_Slot (Icon_Qr_Code), Icon_Size => 16,
                  Tone => B.Button_Accent);
               B.Add_Context_Help
                 (V.Layout, ID_HELP_LINK,
                  Title => "Device Linking",
                  Text  => "Pair CuBit Signal with Signal on your phone via QR code."
                           & ASCII.LF
                           & "Open Signal -> Settings -> Linked Devices on your phone and scan the pairing QR code.");
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);
         return;
      end if;

      declare
         Chat : SM.Chat_Thread renames V.Model.Chats (V.Model.Selected_Chat);
         Timer_Str : constant String := SM.Timer_Label (Chat.Timer);
      begin
         B.Begin_Column
           (V.Layout, Spacing => M.Space_S,
            Width_Growth => B.Fill, Height_Growth => B.Fill);

            --  1. Active Conversation Header
            B.Begin_Panel (V.Layout, Sunken => False, Padding => M.Space_S, Spacing => M.Space_XS);
               B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                  B.Add_Block (V.Layout, ID_CHAT_AVATAR, B.Fixed_Hint (32), B.Fixed_Hint (32));
                  B.Begin_Column (V.Layout, Spacing => 2, Width_Growth => B.Fill);
                     B.Begin_Row (V.Layout, Spacing => M.Space_XS, Align => B.Align_Center, Width_Growth => B.Fill);
                        if Chat.Is_Group then
                           B.Add_Icon (V.Layout, Small_Slot (Icon_Team), Edge => 16);
                        end if;
                        B.Add_Label (V.Layout, SM.Chat_Name (Chat), B.Heading_Text, Fill => True);
                     B.End_Box (V.Layout);

                     --  Quiet healthy text; badges strictly for exceptions (Unverified Key / Disappearing / Muted)
                     B.Begin_Flow_Row (V.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS);
                        if not Chat.Verified then
                           B.Add_Badge (V.Layout, "Unverified Key", B.Badge_Danger);
                        else
                           B.Add_Label (V.Layout, "Verified", B.Muted_Text);
                        end if;
                        if Chat.Timer /= SM.Timer_Off then
                           B.Add_Badge (V.Layout, "Disappearing: " & Timer_Str, B.Badge_Neutral);
                        end if;
                        if Chat.Muted then
                           B.Add_Badge (V.Layout, "Muted", B.Badge_Neutral);
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
                  B.Add_Context_Help
                    (V.Layout, ID_HELP_CRYPTO,
                     Title => "End-to-End Encryption",
                     Text  => "Messages use Signal PQXDH (ML-KEM-1024) and Double Ratchet."
                              & ASCII.LF
                              & "Open Security (Ctrl+I) to compare the 60-digit safety number or re-key the session.");
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);

            --  2. Recessed Message Thread Area
            B.Add_Block
              (V.Layout, ID_THREAD_AREA,
               B.Expand_Hint (Minimum => 180),
               B.Expand_Hint (Minimum => 100),
               Scrolls => True);

            --  3. Composer Bar
            B.Begin_Panel (V.Layout, Sunken => False, Padding => M.Space_S, Spacing => M.Space_S);
               B.Begin_Row (V.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                  BR.Add_Icon_Button
                    (V.Layout, "Attach", ID_BTN_ATTACH,
                     Icon_Slot => Small_Slot (Icon_Attach), Icon_Size => 16);
                  B.Add_Block
                    (V.Layout, ID_COMPOSE_EDIT,
                     B.Expand_Hint (Minimum => 100, Preferred => 260),
                     B.Fixed_Hint (M.Default_Input_Height));
                  BR.Add_Icon_Button
                    (V.Layout, Timer_Str, ID_BTN_TIMER,
                     Icon_Slot => Small_Slot (Icon_Timer), Icon_Size => 16,
                     Accessible_Name => "Disappearing timer: " & Timer_Str);
                  BR.Add_Icon_Button
                    (V.Layout, "Send", ID_BTN_SEND,
                     Icon_Slot => Small_Slot (Icon_Send), Icon_Size => 16,
                     Tone => B.Button_Accent,
                     Shortcut => Chord_Enter);
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);

         B.End_Box (V.Layout);
      end;
   end Build_Chat_Pane;

   procedure Execute_Control
     (V      : in out View_State;
      ID     : Ctrls.Control_ID;
      Action : out Host_Action;
      Found  : out Boolean)
   is
      Sent_Ok : Boolean := False;
      Has_Chat : constant Boolean :=
        V.Model.Chat_Count > 0 and then V.Model.Selected_Chat in 1 .. V.Model.Chat_Count;
   begin
      Action := Action_None;
      Found := True;

      if ID = ID_BTN_NEW then
         V.Focus := Focus_Composer;
         Clear_Notice (V);
      elsif ID = ID_BTN_ALERTS then
         SM.Toggle_Desktop_Alerts (V.Model);
         Set_Notice (V, (if V.Model.Desktop_Alerts then "Desktop alerts enabled" else "Desktop alerts paused"));
         Action := Action_State_Changed;
      elsif ID = ID_BTN_MUTE then
         if Has_Chat then
            SM.Toggle_Chat_Mute (V.Model);
            Set_Notice
              (V, (if V.Model.Chats (V.Model.Selected_Chat).Muted
                   then "Conversation muted" else "Conversation unmuted"));
            Action := Action_State_Changed;
         end if;
      elsif ID = ID_BTN_CLEAR_SRC then
         Search_Edits.Wipe (V.Search);
         Sync_Search (V);
         V.Focus := Focus_Composer;
      elsif ID = ID_BTN_ABOUT then
         SM.Toggle_About_Drawer (V.Model, SM.Tab_Security);
      elsif ID in ID_HELP_APP | ID_HELP_CRYPTO | ID_HELP_LINK | ID_HELP_SAFETY | ID_HELP_LINK_QR then
         V.Activate_Help_ID := ID;
      elsif ID in ID_FILTER_SEG .. ID_FILTER_SEG + 2 then
         V.Model.Filter := SM.Chat_Filter'Val (Natural (ID - ID_FILTER_SEG));
         V.List_Scroll := 0;
      elsif ID in ID_DRAWER_SEG .. ID_DRAWER_SEG + 2 then
         V.Model.Drawer_Active := SM.Drawer_Tab'Val (Natural (ID - ID_DRAWER_SEG));
         V.Drawer_Scroll := 0;
      elsif ID = ID_BTN_ATTACH then
         if Has_Chat then
            SM.Send_Text (V.Model, "[Attachment] coastal-sunset.png (encrypted via libsignal)", Sent_Ok);
            if Sent_Ok then
               V.Thread_Pin_Bottom := True;
               Set_Notice (V, "Encrypted attachment sent");
               Action := Action_State_Changed;
            end if;
         end if;
      elsif ID = ID_BTN_TIMER then
         if Has_Chat then
            SM.Cycle_Disappear_Timer (V.Model);
            Set_Notice (V, "Disappearing messages: " & SM.Timer_Label (V.Model.Chats (V.Model.Selected_Chat).Timer));
            Action := Action_State_Changed;
         end if;
      elsif ID = ID_BTN_SEND then
         if Has_Chat then
            declare
               Txt : constant String := Compose_Edits.Content (V.Composer);
            begin
               if Txt'Length > 0 then
                  SM.Send_Text (V.Model, Txt, Sent_Ok);
                  if Sent_Ok then
                     Compose_Edits.Wipe (V.Composer);
                     V.Thread_Pin_Bottom := True;
                     Clear_Notice (V);
                     Action := Action_State_Changed;
                  end if;
               end if;
            end;
         end if;
      elsif ID = ID_BTN_LINK then
         V.Model.Drawer_Open := True;
         V.Model.Drawer_Active := SM.Tab_Link_QR;
         V.Drawer_Scroll := 0;
         Action := Action_State_Changed;
      elsif ID = ID_BTN_VERIFY then
         if Has_Chat then
            SM.Mark_Active_Verified (V.Model);
            Set_Notice
              (V, (if V.Model.Chats (V.Model.Selected_Chat).Verified
                   then "Marked safety number verified" else "Marked contact unverified"));
            Action := Action_State_Changed;
         end if;
      elsif ID = ID_BTN_RESET then
         if Has_Chat then
            SM.Reset_Active_Session (V.Model);
            Set_Notice (V, "Re-keyed PQXDH session for " & SM.Chat_Name (V.Model.Chats (V.Model.Selected_Chat)));
            Action := Action_State_Changed;
         end if;
      elsif ID = ID_BTN_COPY_SN then
         if Has_Chat then
            Set_Notice (V, "Safety number ready to verify");
         end if;
      elsif ID = ID_BTN_CLOSE_DR then
         V.Model.Drawer_Open := False;
      elsif ID > ID_ROW_BASE and then Natural (ID - ID_ROW_BASE) <= V.Row_Count then
         declare
            Pos : constant Positive := Positive (ID - ID_ROW_BASE);
            Idx : constant Natural := V.Row_Map (Pos);
         begin
            if Idx in 1 .. V.Model.Chat_Count then
               SM.Select_Chat (V.Model, Positive (Idx));
               V.Thread_Pin_Bottom := True;
               Clear_Notice (V);
               Action := Action_State_Changed;
            end if;
         end;
      else
         Found := False;
      end if;
   end Execute_Control;

   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out UI.State.UI_State;
      Map    : in out Ctrls.Control_Map;
      Area   : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Menu_Rect  : constant UI.Rect := (Area.x, Area.y, Area.w, Natural'Min (MENU_HEIGHT, Area.h));
      Shell_Rect : constant UI.Rect :=
        (Area.x, Area.y + Menu_Rect.h, Area.w, UI.Sub_Clamp (Area.h, Menu_Rect.h));
      Menu_Def   : constant Menus.Model := Build_Menu_Model (V);
      Has_Chat   : constant Boolean :=
        V.Model.Chat_Count > 0 and then V.Model.Selected_Chat in 1 .. V.Model.Chat_Count;
      Is_Muted   : constant Boolean := Has_Chat and then V.Model.Chats (V.Model.Selected_Chat).Muted;
      Search_Txt : constant String := Search_Edits.Content (V.Search);
      Has_Search : constant Boolean := Search_Txt'Length > 0;
      Side_By_Side_Drawer : constant Boolean := V.Model.Drawer_Open and then Area.w >= WIDE_DRAWER_MIN;
      Modal_Open : constant Boolean := MD.Is_Open (V.Help_Dialog);
      Pull_Ignored : Boolean;
      pragma Unreferenced (Damage);
   begin
      Action := Action_None;
      if not V.Icons_Ready then
         Load_Icons (V);
      end if;

      --  Pull any retained scrollbar/split drag values before building this frame's tree.
      Pull_Ignored := BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split);
      Pull_Ignored := BR.Pull_Value (Map, ID_DRAWER_SCROLL, V.Drawer_Scroll);
      Pull_Ignored := BR.Pull_Value (Map, ID_LIST_SCROLL, V.List_Scroll);
      Pull_Ignored := BR.Pull_Value (Map, ID_THREAD_SCROLL, V.Thread_Scroll);
      pragma Unreferenced (Pull_Ignored);

      Ctrls.Clear (Map);
      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Area, Colors.face);

      if Area.w < 480 or else Area.h < 280 then
         UI.Draw_UI_Text_Transparent
           (C, Area.x + 16, Area.y + 16, "Enlarge window to view Signal.", Colors.muted);
         return;
      end if;

      -------------------------------------------------------------------------
      --  1. Describe full window hierarchy in CuBit.UI.Boxes
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => M.Space_S, Spacing => M.Space_S);
         --  Top Toolbar
         B.Begin_Toolbar (V.Layout, Spacing => M.Space_S, Pad_X => M.Space_S, Pad_Y => M.Space_XS + 1);
            BR.Add_Icon_Button
              (V.Layout, "New", ID_BTN_NEW,
               Icon_Slot => Small_Slot (Icon_New), Icon_Size => 16,
               Shortcut => Chord_N,
               Accessible_Name => "New Message");
            B.Add_Checkbox (V.Layout, "Alerts", V.Model.Desktop_Alerts, ID_BTN_ALERTS);
            BR.Add_Icon_Button
              (V.Layout, (if Is_Muted then "Unmute" else "Mute"), ID_BTN_MUTE,
               Icon_Slot => Small_Slot (if Is_Muted then Icon_Alerts_Off else Icon_Alerts),
               Icon_Size => 16,
               Enabled => Has_Chat);
            B.Add_Block
              (V.Layout, ID_SEARCH_EDIT,
               B.Expand_Hint (Minimum => 110, Preferred => 220),
               B.Fixed_Hint (M.Default_Input_Height));
            if Has_Search then
               B.Add_Button (V.Layout, "Clear", ID_BTN_CLEAR_SRC);
            end if;
            BR.Add_Icon_Button
              (V.Layout, (if V.Model.Drawer_Open then "Hide Info" else "Security"), ID_BTN_ABOUT,
               Icon_Slot => Small_Slot (Icon_Security), Icon_Size => 16,
               Selected => V.Model.Drawer_Open,
               Shortcut => Chord_I);
            B.Add_Context_Help
              (V.Layout, ID_HELP_APP,
               Title => "CuBit Signal",
               Text  => "End-to-end encrypted messenger powered by libsignal PQXDH (ML-KEM-1024)."
                        & ASCII.LF
                        & "Toggle Alerts to control desktop notifications, or press Ctrl+I to verify "
                        & "60-digit safety numbers and pair linked devices.");
         B.End_Box (V.Layout);

         --  Resizable Master-Detail Split
         declare
            Max_Left : constant Natural := Natural'Max (248, (Shell_Rect.w * 34) / 100);
            Split_Pos : constant Natural := Natural'Max (248, Natural'Min (V.Split, Max_Left));
         begin
            B.Begin_Split
              (V.Layout, ID_SPLIT_MAIN,
               Position     => Split_Pos,
               Min_First    => 246,
               Min_Second   => 340,
               Divider_Size => 7);

               --  Left Pane: Conversations Sidebar
               B.Begin_Section
                 (V.Layout, "Conversations",
                  Padding => M.Space_S, Spacing => M.Space_S,
                  Height_Growth => B.Fill);
                  B.Add_Segmented
                    (V.Layout, "All|Groups|Unread",
                     SM.Chat_Filter'Pos (V.Model.Filter), ID_FILTER_SEG);
                  B.Add_Block
                    (V.Layout, ID_LIST_SURF,
                     B.Expand_Hint (Minimum => 180),
                     B.Expand_Hint (Minimum => 120),
                     Scrolls => True);
               B.End_Box (V.Layout);

               --  Right Pane: Active Chat (+ optional side-by-side Inspector on wide windows)
               if Side_By_Side_Drawer then
                  B.Begin_Row
                    (V.Layout, Spacing => M.Space_S, Align => B.Align_Start,
                     Width_Growth => B.Fill, Height_Growth => B.Fill);
                     Build_Chat_Pane (V, Has_Chat);
                     Build_Inspector_Pane (V, Has_Chat, Fixed_Width => 296);
                  B.End_Box (V.Layout);
               elsif V.Model.Drawer_Open then
                  --  On narrow windows, Inspector replaces the right pane cleanly with Back to Chat!
                  Build_Inspector_Pane (V, Has_Chat, Fixed_Width => 0);
               else
                  Build_Chat_Pane (V, Has_Chat);
               end if;

            B.End_Box (V.Layout);
         end;

         --  Quiet Bottom Status Bar
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Shell_Rect);
      BR.Clamp_Scroll (V.Layout, ID_DRAWER_SCROLL, V.Drawer_Scroll);

      -------------------------------------------------------------------------
      --  2. Render Boxes Tree + Custom Blocks
      -------------------------------------------------------------------------
      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Area,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : UI.State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Open then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Shell_Rect, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Shell_Rect, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Ctrls.NO_CONTROL;
      end;

      --  Sync immediate-mode Segmented controls if activated via UI_St
      if BR.Activated (V.Layout, ID_FILTER_SEG) then
         V.Model.Filter := SM.Chat_Filter'Val (BR.Value_Of (V.Layout, ID_FILTER_SEG));
         V.List_Scroll := 0;
      end if;
      if V.Model.Drawer_Open and then BR.Activated (V.Layout, ID_DRAWER_SEG) then
         V.Model.Drawer_Active := SM.Drawer_Tab'Val (BR.Value_Of (V.Layout, ID_DRAWER_SEG));
         V.Drawer_Scroll := 0;
      end if;

      --  Search Line Edit
      declare
         SR : constant UI.Rect := B.Bounds (V.Layout, ID_SEARCH_EDIT);
      begin
         if not UI.Is_Empty (SR) then
            if not Modal_Open then
               Ctrls.Add (Map, ID_SEARCH_EDIT, SR, Area, UI.Pointer_Text);
               Ctrls.Record_Semantic (Map, ID_SEARCH_EDIT, A11y.Role_Text_Field, SR, "Search chats");
            end if;
            UI.Draw_Text_Edit_Field
              (C, SR, Colors, Search_Txt,
               Search_Edits.Cursor (V.Search) - 1,
               Search_Edits.Selection_First (V.Search) - 1,
               Search_Edits.Selection_Last (V.Search) - 1,
               focused     => (V.Focus = Focus_Search) and then not Modal_Open,
               hot         => False,
               placeholder => "Search...");
         end if;
      end;

      --  Conversations List
      V.List_Rect := B.Bounds (V.Layout, ID_LIST_SURF);
      Draw_Conversation_List (V, C, UI_St, Map, Colors, Allow_Input => not Modal_Open);

      --  Active Chat custom blocks (Avatar, Message Thread, Composer)
      V.Thread_Rect := B.Bounds (V.Layout, ID_THREAD_AREA);
      if Has_Chat and then not UI.Is_Empty (V.Thread_Rect) then
         declare
            Chat : SM.Chat_Thread renames V.Model.Chats (V.Model.Selected_Chat);
            Av_R : constant UI.Rect := B.Bounds (V.Layout, ID_CHAT_AVATAR);
            CR   : constant UI.Rect := B.Bounds (V.Layout, ID_COMPOSE_EDIT);
            Cmp_Txt : constant String := Compose_Edits.Content (V.Composer);
         begin
            Draw_Avatar_Badge (C, Av_R, Chat.Avatar_Color, Chat.Initials, Colors);
            Draw_Message_Thread (V, C, UI_St, Map, Colors, Allow_Input => not Modal_Open);
            if not UI.Is_Empty (CR) then
               if not Modal_Open then
                  Ctrls.Add (Map, ID_COMPOSE_EDIT, CR, Area, UI.Pointer_Text);
                  Ctrls.Record_Semantic (Map, ID_COMPOSE_EDIT, A11y.Role_Text_Field, CR, "Message composer");
               end if;
               UI.Draw_Text_Edit_Field
                 (C, CR, Colors, Cmp_Txt,
                  Compose_Edits.Cursor (V.Composer) - 1,
                  Compose_Edits.Selection_First (V.Composer) - 1,
                  Compose_Edits.Selection_Last (V.Composer) - 1,
                  focused     => (V.Focus = Focus_Composer) and then not Modal_Open,
                  hot         => False,
                  placeholder => "Write a message...");
            end if;
         end;
      end if;

      --  Inspector custom blocks (60-digit Safety Number / Link QR)
      V.Drawer_Rect := B.Bounds (V.Layout, ID_DRAWER_SCROLL);
      if V.Model.Drawer_Open then
         if V.Model.Drawer_Active = SM.Tab_Security then
            Draw_Safety_Number_Grid (V, C, Colors);
         elsif V.Model.Drawer_Active = SM.Tab_Link_QR then
            Draw_QR_Block (V, C, Colors);
         end if;
      end if;

      -------------------------------------------------------------------------
      --  3. Quiet Status Bar (transient notice only; keycaps + compact count)
      -------------------------------------------------------------------------
      declare
         Line   : SL.Line;
         Unread : constant Natural := SM.Total_Unread (V.Model);
         Lead   : constant String :=
           (if V.Notice_Len > 0 then V.Notice (1 .. V.Notice_Len) else "");
         Right  : constant String :=
           Trim_Nat (V.Model.Chat_Count)
           & (if V.Model.Chat_Count = 1 then " chat" else " chats")
           & (if Unread > 0 then " · " & Trim_Nat (Unread) & " unread" else "");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, Chord_Up, "prev");
         SL.Add_Hint (Line, Chord_Down, "next");
         SL.Add_Hint (Line, Chord_F, "search");
         SL.Add_Hint (Line, Chord_I, "security");
         SL.Add_Hint (Line, Chord_Enter, "send");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead, Line, Right);
      end;

      -------------------------------------------------------------------------
      --  4. Menubar, Help Dialog & Tooltips (drawn last)
      -------------------------------------------------------------------------
      if Modal_Open then
         --  Clear background controls so open modal never overlaps or receives background hits
         Ctrls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Area, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         Menus.Draw
           (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
            Popup_Width => Menus.Required_Width (Menu_Def));
         TT.Draw (C, V.Tip, V.Tips, Area, Colors);
      end if;
   end Render;

   procedure Handle_Pointer
     (V       : in out View_State;
      Map     : in out Ctrls.Control_Map;
      Target  : Ctrls.Control_ID;
      PAction : Ctrls.Pointer_Action;
      X, Y    : Natural;
      Handled : out Boolean;
      Action  : out Host_Action;
      Now_Ms  : Interfaces.Unsigned_64 := 0)
   is
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Action := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, PAction, X, Y, Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      if PAction = Ctrls.Pointer_Move then
         TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Tip_Dmg);
         if not UI.Is_Empty (Tip_Dmg) then
            Handled := True;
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

      if PAction = Ctrls.Pointer_Press then
         TT.Dismiss (V.Tip, Tip_Dmg);
         if Target = ID_SEARCH_EDIT then
            V.Focus := Focus_Search;
            Handled := True;
         elsif Target = ID_COMPOSE_EDIT then
            V.Focus := Focus_Composer;
            Handled := True;
         end if;
         return;
      end if;

      if PAction = Ctrls.Pointer_Release then
         if Ctrls.Take_Activated (Map, Target) then
            declare
               Found : Boolean := False;
            begin
               Execute_Control (V, Target, Action, Found);
               if Found then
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
      Step : constant Natural := 42;
   begin
      Handled := False;
      if MD.Is_Open (V.Help_Dialog) or else Delta_Y = 0 then
         return;
      end if;

      if UI.Point_In_Rect (X, Y, V.List_Rect) and then V.List_Max_Scroll > 0 then
         if Delta_Y > 0 then
            V.List_Scroll := UI.Sub_Clamp (V.List_Scroll, Step);
         else
            V.List_Scroll := Natural'Min (V.List_Max_Scroll, V.List_Scroll + Step);
         end if;
         Handled := True;
      elsif UI.Point_In_Rect (X, Y, V.Thread_Rect) and then V.Thread_Max_Scroll > 0 then
         if Delta_Y > 0 then
            V.Thread_Scroll := UI.Sub_Clamp (V.Thread_Scroll, Step);
            V.Thread_Pin_Bottom := False;
         else
            V.Thread_Scroll := Natural'Min (V.Thread_Max_Scroll, V.Thread_Scroll + Step);
            V.Thread_Pin_Bottom := (V.Thread_Scroll >= V.Thread_Max_Scroll);
         end if;
         Handled := True;
      elsif V.Model.Drawer_Open and then UI.Point_In_Rect (X, Y, V.Drawer_Rect) then
         if Delta_Y > 0 then
            V.Drawer_Scroll := UI.Sub_Clamp (V.Drawer_Scroll, Step);
         else
            V.Drawer_Scroll := V.Drawer_Scroll + Step;
         end if;
         BR.Clamp_Scroll (V.Layout, ID_DRAWER_SCROLL, V.Drawer_Scroll);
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
      Ok      : Boolean := False;
      Chg     : Boolean := False;
      Tip_Dmg : UI.Rect;
   begin
      Handled := False;
      Action := Action_None;

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, (Pressed => K, Modifiers => Mods), Ans);
            pragma Unreferenced (Ans);
            Handled := True;
            return;
         end;
      end if;

      TT.Dismiss (V.Tip, Tip_Dmg);

      if Mods (Keys.Ctrl) and then not Mods (Keys.Alt) and then not Mods (Keys.Shift) then
         if K = Keys.Q then
            Action := Action_Close;
            Handled := True;
            return;
         elsif K = Keys.F then
            V.Focus := Focus_Search;
            Handled := True;
            return;
         elsif K = Keys.I then
            V.Model.Drawer_Open := not V.Model.Drawer_Open;
            Handled := True;
            return;
         elsif K = Keys.N then
            V.Focus := Focus_Composer;
            Handled := True;
            return;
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
            V.Thread_Pin_Bottom := True;
            Clear_Notice (V);
            Action := Action_State_Changed;
            Handled := True;
         end if;
      elsif K = Keys.Down then
         if V.Model.Selected_Chat < V.Model.Chat_Count then
            SM.Select_Chat (V.Model, V.Model.Selected_Chat + 1);
            V.Thread_Pin_Bottom := True;
            Clear_Notice (V);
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
                     V.Thread_Pin_Bottom := True;
                     Clear_Notice (V);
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
      if MD.Is_Open (V.Help_Dialog) then
         Handled := True;
         return;
      end if;
      if V.Focus = Focus_Search then
         Search_Edits.Insert (V.Search, [1 => Ch], Chg);
         Sync_Search (V);
      else
         Compose_Edits.Insert (V.Composer, [1 => Ch], Chg);
      end if;
      pragma Unreferenced (Chg);
      Handled := True;
   end Handle_Text;

   function Next_Tooltip_Deadline (V : View_State) return Interfaces.Unsigned_64 is
     (TT.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Interfaces.Unsigned_64;
      Damage : out CuBit.UI.Rect)
   is
   begin
      TT.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out CuBit.UI.Rect) is
   begin
      TT.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Signal_View;
