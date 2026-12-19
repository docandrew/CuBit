------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit On-Screen Keyboard & Emoji Picker (osk.app): Machined Alloy keyboard
--  on Input_Method_Layer (Anchor_Bottom, Edge_Bottom, Focus_Never).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Monotonic;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with OSK_Layouts;
with Startup;

procedure Main is
   package DP renames CuBit.Desktop_Protocol;
   package L  renames OSK_Layouts;
   package M  renames CuBit.UI_Metrics;
   use type DP.Status_Code, DP.Input_Method_Hint, L.Keyboard_Mode, L.Key_Kind;

   OSK_Width  : constant Natural := 760;
   OSK_Height : constant Natural := 248;
   Header_H   : constant Natural := 34;
   Pad        : constant Natural := 8;
   Key_Gap    : constant Natural := 5;

   ID_Tab_ABC   : constant CuBit.UI.Controls.Control_ID := 1;
   ID_Tab_Sym   : constant CuBit.UI.Controls.Control_ID := 2;
   ID_Tab_Intl  : constant CuBit.UI.Controls.Control_ID := 3;
   ID_Tab_Greek : constant CuBit.UI.Controls.Control_ID := 4;
   ID_Tab_Cyr   : constant CuBit.UI.Controls.Control_ID := 5;
   ID_Tab_Emoji : constant CuBit.UI.Controls.Control_ID := 6;
   ID_Btn_Close : constant CuBit.UI.Controls.Control_ID := 7;
   ID_Key_Base  : constant CuBit.UI.Controls.Control_ID := 100;

   Win       : CuBit.UI.App.Window;
   UI        : CuBit.UI.State.UI_State;
   Controls  : CuBit.UI.Controls.Control_Map;
   Mode      : L.Keyboard_Mode := L.Mode_ABC;
   Shifted   : Boolean := False;
   Caps_Lock : Boolean := False;
   Admitted  : Boolean := False;
   Is_Sensitive : Boolean := False;
   Next_Poll : Unsigned_64 := 0;

   procedure Try_Attach_Layer is
      OK : Boolean := False;
   begin
      if Admitted then
         return;
      end if;
      CuBit.UI.App.Configure_Layer
        (win                => Win,
         role               => DP.Layer_Input_Method,
         anchor             => DP.Anchor_Bottom,
         marginLeft         => 0,
         marginTop          => 0,
         marginRight        => 0,
         marginBottom       => 0,
         exclusiveEdge      => DP.Edge_Bottom,
         exclusiveThickness => DP.Layer_Exclusive_Thickness (OSK_Height),
         inputMode          => DP.Input_Interactive,
         focusPolicy        => DP.Focus_Never,
         alphaMode          => DP.Alpha_Opaque,
         attachSurface      => 0,
         admitted           => OK);
      if OK then
         declare
            Announced : Boolean;
         begin
            Admitted := True;
            CuBit.Logging.Announce
              ("osk: admitted on Input_Method_Layer (Anchor_Bottom, Focus_Never)",
               Announced, Startup.Logstore);
         end;
      end if;
   end Try_Attach_Layer;

   procedure Poll_IME_Hint (Dirty : in out CuBit.UI.Rect) is
      Q : DP.IME_Query_Result;
      Was_Sensitive : constant Boolean := Is_Sensitive;
   begin
      if not Admitted then
         Try_Attach_Layer;
         if not Admitted then
            return;
         end if;
      end if;
      CuBit.UI.App.Query_IME_State (Win, Q);
      if Q.Status = DP.Success then
         Is_Sensitive := Q.Active and then Q.Hint = DP.IME_Hint_Password;
         if Is_Sensitive and then Mode = L.Mode_Emoji then
            Mode := L.Mode_ABC;
         end if;
         if Is_Sensitive /= Was_Sensitive then
            Dirty := (0, 0, CuBit.UI.App.Width (Win), CuBit.UI.App.Height (Win));
         end if;
      end if;
   end Poll_IME_Hint;

   procedure Handle_Key_Tap (K : L.Key_Def; Running : in out Boolean) is
      OK : Boolean;
      Eff_Shift : constant Boolean := Shifted or else Caps_Lock;
   begin
      case K.Kind is
         when L.Key_None =>
            null;
         when L.Key_Char =>
            if not Admitted then
               Try_Attach_Layer;
            end if;
            CuBit.UI.App.Inject_IME_Text (Win, L.Key_Codepoint (K, Eff_Shift), OK);
            if Shifted and then not Caps_Lock then
               Shifted := False;
            end if;
         when L.Key_HID =>
            if not Admitted then
               Try_Attach_Layer;
            end if;
            CuBit.UI.App.Inject_IME_Key
              (Win, K.HID,
               modifiers => (Shift => Eff_Shift, others => <>),
               accepted  => OK);
            if Shifted and then not Caps_Lock then
               Shifted := False;
            end if;
         when L.Key_Shift =>
            if Shifted and then not Caps_Lock then
               Caps_Lock := True;
            elsif Caps_Lock then
               Caps_Lock := False;
               Shifted := False;
            else
               Shifted := True;
            end if;
         when L.Key_Mode_ABC =>
            Mode := L.Mode_ABC;
         when L.Key_Mode_Sym =>
            Mode := L.Mode_Symbols;
         when L.Key_Mode_Intl =>
            Mode := L.Mode_Intl;
         when L.Key_Mode_Greek =>
            Mode := L.Mode_Greek;
         when L.Key_Mode_Cyrillic =>
            Mode := L.Mode_Cyrillic;
         when L.Key_Mode_Emoji =>
            if not Is_Sensitive then
               Mode := L.Mode_Emoji;
            end if;
         when L.Key_Hide =>
            Running := False;
      end case;
   end Handle_Key_Tap;

   function Key_Control_ID (Row : L.Row_Index; Col : L.Col_Index) return CuBit.UI.Controls.Control_ID is
     (ID_Key_Base + (Row - 1) * L.Max_Cols + (Col - 1));

   procedure Render (W : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (W, Damage);
      Th     : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      WW     : constant Natural := CuBit.UI.App.Width (W);
      WH     : constant Natural := CuBit.UI.App.Height (W);
      Grid   : constant L.Key_Grid := L.Grid_For (Mode);
      Eff_Sh : constant Boolean := Shifted or else Caps_Lock;
      Full   : constant CuBit.UI.Rect := (0, 0, WW, WH);
      Res    : CuBit.UI.Widget_Result;
      Tab_X  : Natural := Pad;
      Tab_W  : constant Natural := 60;
      Tab_H  : constant Natural := Header_H - 8;
      Tab_Y  : constant Natural := 4;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Controls);
      CuBit.UI.Fill_Rect (C, Full, Th.panel);
      CuBit.UI.Stroke_Rect (C, Full, Th.highlight, Th.darkShadow);
      CuBit.UI.Fill_Rect (C, (1, 1, (if WW > 2 then WW - 2 else 1), 2), Th.accent);
      CuBit.UI.Fill_Vertical_Gradient (C, (1, 3, (if WW > 2 then WW - 2 else 1), Header_H - 3), Th.face, Th.panel);
      CuBit.UI.Fill_Rect (C, (1, Header_H - 1, (if WW > 2 then WW - 2 else 1), 1), Th.shadow);

      --  Top mode tabs (ABC / 123 / Intl / Emoji) + privacy indicator + Close.
      declare
         procedure Draw_Mode_Tab
           (ID : CuBit.UI.Controls.Control_ID; Label : String; Active : Boolean; Enabled : Boolean := True)
         is
            R : constant CuBit.UI.Rect := (Tab_X, Tab_Y, Tab_W, Tab_H);
            St : CuBit.UI.Button_Style;
         begin
            if Enabled then
               CuBit.UI.Controls.Add_Button (Controls, ID, R, Full);
               Res :=
                 (hot       => UI.pointer.enabled and then CuBit.UI.Point_In_Rect (UI.pointer.x, UI.pointer.y, R),
                  active    => CuBit.UI.Controls.Is_Active (Controls, ID),
                  activated => False);
            else
               Res := (others => False);
            end if;
            St := (if Res.active or else Active then CuBit.UI.Button_Pressed
                   elsif Res.hot then CuBit.UI.Button_Hot
                   else CuBit.UI.Button_Normal);
            CuBit.UI.Draw_Button_Frame (C, R, Th, St);
            if Active then
               CuBit.UI.Fill_Rect (C, (R.x + 3, R.y + R.h - 3, R.w - 6, 2), Th.accent);
            end if;
            declare
               TW : constant Natural := CuBit.UI.Emphasis_Text_Width (Label);
               TX : constant Natural := R.x + (if R.w > TW then (R.w - TW) / 2 else 4);
               TY : constant Natural := R.y + (if R.h > M.Line_Height then (R.h - M.Line_Height) / 2 else 0);
            begin
               CuBit.UI.Draw_Emphasis_Text_Transparent
                 (C, TX, TY, Label, (if not Enabled then Th.muted elsif Active then Th.accent else Th.text));
            end;
            Tab_X := Tab_X + Tab_W + 6;
         end Draw_Mode_Tab;
      begin
         Draw_Mode_Tab (ID_Tab_ABC,   "ABC",   Mode = L.Mode_ABC);
         Draw_Mode_Tab (ID_Tab_Sym,   "123",   Mode = L.Mode_Symbols);
         Draw_Mode_Tab (ID_Tab_Intl,  "Intl",  Mode = L.Mode_Intl);
         Draw_Mode_Tab (ID_Tab_Greek, "Ελλ",   Mode = L.Mode_Greek);
         Draw_Mode_Tab (ID_Tab_Cyr,   "Рус",   Mode = L.Mode_Cyrillic);
         Draw_Mode_Tab (ID_Tab_Emoji, "Emoji", Mode = L.Mode_Emoji, Enabled => not Is_Sensitive);
      end;

      --  Status / Privacy badge on header bar
      declare
         Status_Txt : constant String :=
           (if Is_Sensitive then "Protected PIN/Password · No History"
            elsif Caps_Lock then "CAPS LOCK"
            elsif Shifted then "Shift"
            elsif Admitted then "Input Method Ready"
            else "Keyboard Preview");
         Ink : constant CuBit.UI.Color :=
           (if Is_Sensitive then 16#FF05_9669# elsif Caps_Lock then Th.accent else Th.muted);
      begin
         CuBit.UI.Draw_UI_Text_Transparent
           (C, Tab_X + 10, (Header_H - M.Line_Height) / 2, Status_Txt, Ink);
      end;

      --  Hide button at top right
      if WW > 84 then
         declare
            Close_R : constant CuBit.UI.Rect := (WW - 68 - Pad, Tab_Y, 68, Tab_H);
         begin
            CuBit.UI.Widgets.Button
              (C, UI, Controls, ID_Btn_Close, Close_R, Full, Th, "Hide", Res, retainedInput => True);
         end;
      end if;

      --  4 rows of Machined Alloy tactile keys
      declare
         Body_Y : constant Natural := Header_H + Pad;
         Body_H : constant Natural := (if WH > Body_Y + Pad then WH - Body_Y - Pad else 1);
         Row_H  : constant Natural := (if Body_H > 3 * Key_Gap then (Body_H - 3 * Key_Gap) / 4 else 24);
         Inner_W : constant Natural := (if WW > 2 * Pad then WW - 2 * Pad else 1);
      begin
         for Row in L.Row_Index loop
            declare
               Total_Weight : Natural := 0;
               Key_Count    : Natural := 0;
               RY           : constant Natural := Body_Y + (Row - 1) * (Row_H + Key_Gap);
               Avail_W      : Natural;
               Cur_X        : Natural := Pad;
            begin
               for Col in L.Col_Index loop
                  if Grid (Row) (Col).Kind /= L.Key_None then
                     Total_Weight := Total_Weight + Grid (Row) (Col).Weight;
                     Key_Count := Key_Count + 1;
                  end if;
               end loop;
               if Total_Weight > 0 and then Key_Count > 0 then
                  Avail_W := (if Inner_W > (Key_Count - 1) * Key_Gap
                              then Inner_W - (Key_Count - 1) * Key_Gap else Key_Count);
                  declare
                     Seen : Natural := 0;
                  begin
                  for Col in L.Col_Index loop
                     declare
                        K : constant L.Key_Def := Grid (Row) (Col);
                     begin
                        if K.Kind /= L.Key_None then
                           Seen := Seen + 1;
                           declare
                              KW  : constant Natural :=
                                (if Seen = Key_Count and then Pad + Inner_W > Cur_X
                                 then Natural'Max (24, Pad + Inner_W - Cur_X)
                                 else Natural'Max (24, (Avail_W * K.Weight) / Total_Weight));
                              KR  : constant CuBit.UI.Rect := (Cur_X, RY, KW, Row_H);
                              KID : constant CuBit.UI.Controls.Control_ID := Key_Control_ID (Row, Col);
                              Lbl : constant String :=
                                (if K.Kind = L.Key_Shift and then Caps_Lock then "CAPS"
                                 else L.Key_Label (K, Eff_Sh));
                              Hot : Boolean;
                              Act : Boolean;
                              St  : CuBit.UI.Button_Style;
                           begin
                              CuBit.UI.Controls.Add_Button (Controls, KID, KR, Full);
                              Hot := UI.pointer.enabled and then CuBit.UI.Point_In_Rect (UI.pointer.x, UI.pointer.y, KR);
                              Act := CuBit.UI.Controls.Is_Active (Controls, KID)
                                or else (K.Kind = L.Key_Shift and then Eff_Sh);
                              St := (if Act then CuBit.UI.Button_Pressed
                                     elsif Hot then CuBit.UI.Button_Hot
                                     else CuBit.UI.Button_Normal);
                              CuBit.UI.Draw_Button_Frame (C, KR, Th, St);
                              if K.Accent and then KR.h > 6 then
                                 CuBit.UI.Fill_Rect (C, (KR.x + 3, KR.y + 3, 3, KR.h - 6), Th.accent);
                              end if;
                              declare
                                 TW : constant Natural := CuBit.UI.Emphasis_Text_Width (Lbl);
                                 TX : constant Natural := KR.x + (if KR.w > TW then (KR.w - TW) / 2 else 2);
                                 TY : constant Natural := KR.y + (if KR.h > M.Line_Height then (KR.h - M.Line_Height) / 2 else 0);
                              begin
                                 CuBit.UI.Draw_Emphasis_Text_Transparent
                                   (C, TX, TY, Lbl,
                                    (if K.Kind = L.Key_Shift and then Eff_Sh then Th.accent else Th.text));
                              end;
                              Cur_X := Cur_X + KW + Key_Gap;
                           end;
                        end if;
                     end;
                  end loop;
                  end;
               end if;
            end;
         end loop;
      end;
      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Handle_Event
     (W       : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (W);
      Full : constant CuBit.UI.Rect := (0, 0, CuBit.UI.App.Width (Win), CuBit.UI.App.Height (Win));
      Grid : constant L.Key_Grid := L.Grid_For (Mode);
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         if CuBit.Keys."=" (CuBit.UI.Input.Chord_Of (Event).Pressed, CuBit.Keys.Escape) then
            Running := False;
            return;
         end if;
      end if;

      if CuBit.UI.Controls.Take_Activated (Controls, ID_Tab_ABC) then
         Mode := L.Mode_ABC;
         Dirty := Full;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_Tab_Sym) then
         Mode := L.Mode_Symbols;
         Dirty := Full;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_Tab_Intl) then
         Mode := L.Mode_Intl;
         Dirty := Full;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_Tab_Greek) then
         Mode := L.Mode_Greek;
         Dirty := Full;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_Tab_Cyr) then
         Mode := L.Mode_Cyrillic;
         Dirty := Full;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_Tab_Emoji) then
         if not Is_Sensitive then
            Mode := L.Mode_Emoji;
            Dirty := Full;
         end if;
      elsif CuBit.UI.Controls.Take_Activated (Controls, ID_Btn_Close) then
         Running := False;
         return;
      else
         for Row in L.Row_Index loop
            for Col in L.Col_Index loop
               if Grid (Row) (Col).Kind /= L.Key_None then
                  if CuBit.UI.Controls.Take_Activated (Controls, Key_Control_ID (Row, Col)) then
                     Handle_Key_Tap (Grid (Row) (Col), Running);
                     Dirty := Full;
                     return;
                  end if;
               end if;
            end loop;
         end loop;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is (Next_Poll);

   procedure On_Deadline
     (W       : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (W, Running);
   begin
      Poll_IME_Hint (Dirty);
      Next_Poll := CuBit.Monotonic.Milliseconds + (if Admitted then 400 else 100);
   end On_Deadline;

   procedure Run_OSK is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline);

   Open_Res  : CuBit.UI.App.Open_Result;
   Announced : Boolean;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Logging.Announce ("osk: started", Announced, Startup.Logstore);

   CuBit.UI.App.Open
     (win              => Win,
      width            => OSK_Width,
      height           => OSK_Height,
      flags            => CuBit.UI.App.WINDOW_FLAG_FIXED_SIZE,
      Result           => Open_Res,
      title            => "On-Screen Keyboard",
      protected_frames => True,
      preferred_size   => True);
   if not CuBit.UI.App."=" (Open_Res, CuBit.UI.App.Opened) then
      return;
   end if;

   Try_Attach_Layer;
   Next_Poll := CuBit.Monotonic.Milliseconds + 100;
   Run_OSK (Win);
   CuBit.UI.App.Close (Win);
end Main;
