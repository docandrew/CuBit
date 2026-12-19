------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Calendar_View: Alloy 3D-beveled Month/Week/Agenda views
--  built on CuBit.UI.Calendar_Grids with live weather.app CVIF icons/temps
--  and clickable notes.app To-Do checkboxes.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Icons;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Calendar_View is
   package Keys    renames CuBit.Keys;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   use type Keys.Key, Controls.Pointer_Action, State.Widget_ID,
            CG.Calendar_Date, M.View_Mode, M.Event_Category;

   --  Disjoint Control_IDs.
   ID_BTN_PREV       : constant Controls.Control_ID := 10;
   ID_BTN_NEXT       : constant Controls.Control_ID := 11;
   ID_BTN_TODAY      : constant Controls.Control_ID := 12;
   ID_BTN_NEW        : constant Controls.Control_ID := 13;
   ID_SEG_VIEW       : constant Controls.Control_ID := 20; -- 20 .. 22
   ID_SPLIT_MAIN     : constant Controls.Control_ID := 30;
   ID_GRID_SURF      : constant Controls.Control_ID := 31;
   ID_WEEK_SURF      : constant Controls.Control_ID := 32;
   ID_AGENDA_SURF    : constant Controls.Control_ID := 33;
   ID_SCHED_SURF     : constant Controls.Control_ID := 34;
   ID_BTN_SIDE_ADD   : constant Controls.Control_ID := 40;
   ID_BTN_SIDE_DEL   : constant Controls.Control_ID := 41;
   ID_BTN_SIDE_EXP   : constant Controls.Control_ID := 42;
   ID_TODO_CHK_BASE  : constant Controls.Control_ID := 50; -- 50 .. 65
   ID_MODAL_TITLE    : constant Controls.Control_ID := 80;
   ID_MODAL_TIME     : constant Controls.Control_ID := 81;
   ID_MODAL_CAT_SEG  : constant Controls.Control_ID := 82; -- 82 .. 85
   ID_MODAL_OK       : constant Controls.Control_ID := 88;
   ID_MODAL_CANCEL   : constant Controls.Control_ID := 89;
   ID_COL_BASE       : constant Tables.Column_ID_Base := 100;
   ID_HOLIDAY_COMBO  : constant Combo.ID_Base := 200;
   ID_MENU_BASE      : constant Menus.ID_Base := 500;

   MENU_HEIGHT       : constant Positive := 24;
   CMD_NEW_EV        : constant Natural := 1;
   CMD_EXPORT        : constant Natural := 2;
   CMD_CLOSE         : constant Natural := 3;
   CMD_TODAY         : constant Natural := 10;
   CMD_MONTH         : constant Natural := 11;
   CMD_WEEK          : constant Natural := 12;
   CMD_AGENDA        : constant Natural := 13;

   M_CAL_TXT         : aliased constant String := "Calendar";
   M_VIEW_TXT        : aliased constant String := "View";
   MI_NEW_TXT        : aliased constant String := "New Event...";
   MI_EXPORT_TXT     : aliased constant String := "Export .ics...";
   MI_CLOSE_TXT      : aliased constant String := "Close";
   MI_TODAY_TXT      : aliased constant String := "Go to Today";
   CHORD_CLOSE       : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   VIEW_M_TXT : aliased constant String := "Month";
   VIEW_W_TXT : aliased constant String := "Week";
   VIEW_A_TXT : aliased constant String := "Agenda";
   VIEW_LABELS : constant Widgets.Tab_Title_List (1 .. 3) :=
     [VIEW_M_TXT'Access, VIEW_W_TXT'Access, VIEW_A_TXT'Access];

   CAT_W_TXT : aliased constant String := "Work";
   CAT_P_TXT : aliased constant String := "Personal";
   CAT_M_TXT : aliased constant String := "Errand";
   CAT_H_TXT : aliased constant String := "Holiday";
   CAT_LABELS : constant Widgets.Tab_Title_List (1 .. 4) :=
     [CAT_W_TXT'Access, CAT_P_TXT'Access, CAT_M_TXT'Access, CAT_H_TXT'Access];

   HOL_AUTO_TXT : aliased constant String := "Holidays: Home";
   HOL_US_TXT   : aliased constant String := "US Holidays";
   HOL_CA_TXT   : aliased constant String := "Canada Holidays";
   HOL_UK_TXT   : aliased constant String := "UK Holidays";
   HOL_JP_TXT   : aliased constant String := "Japan Holidays";
   HOL_INTL_TXT : aliased constant String := "Intl Holidays";
   HOL_NONE_TXT : aliased constant String := "Holidays: Off";

   function Build_Holiday_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 7;
      Def.Choices (1) := (Caption => HOL_AUTO_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => HOL_US_TXT'Access,   Enabled => True);
      Def.Choices (3) := (Caption => HOL_CA_TXT'Access,   Enabled => True);
      Def.Choices (4) := (Caption => HOL_UK_TXT'Access,   Enabled => True);
      Def.Choices (5) := (Caption => HOL_JP_TXT'Access,   Enabled => True);
      Def.Choices (6) := (Caption => HOL_INTL_TXT'Access, Enabled => True);
      Def.Choices (7) := (Caption => HOL_NONE_TXT'Access, Enabled => True);
      return Def;
   end Build_Holiday_Combo_Model;

   procedure Sync_Holiday_Combo (V : in out View_State) is
      Def : constant Combo.Model := Build_Holiday_Combo_Model;
   begin
      Combo.Sync_Selection (V.Holiday_Combo, Def, M.Holiday_Pref'Pos (V.Model.Holiday_Setting) + 1);
   end Sync_Holiday_Combo;

   CHORD_TODAY  : constant Keys.Chord := Keys."+" (Keys.T);
   CHORD_NEW    : constant Keys.Chord := Keys."+" (Keys.N);
   CHORD_MONTH  : constant Keys.Chord := Keys."+" (Keys.M);
   CHORD_WEEK   : constant Keys.Chord := Keys."+" (Keys.W);
   CHORD_AGENDA : constant Keys.Chord := Keys."+" (Keys.A);
   CHORD_ENTER  : constant Keys.Chord := Keys."+" (Keys.Enter);
   CHORD_ESC    : constant Keys.Chord := Keys."+" (Keys.Escape);

   CONTROL_HEIGHT : constant Positive := Metrics.Default_Button_Height;
   HEADER_HEIGHT  : constant Positive := Metrics.Header_Height;
   ROW_HEIGHT     : constant Positive := Metrics.Default_Row_Height;
   STATUS_HEIGHT  : constant Positive := Metrics.Header_Height;

   function Int_Img (V : Integer) return String is
      Raw : constant String := Integer'Image (V);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Img;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   procedure Set_Notice (V : in out View_State; Msg : String) is
      N : constant Natural := Natural'Min (V.Notice_Buf'Length, Msg'Length);
   begin
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := N;
      if N > 0 then
         V.Notice_Buf (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
   end Set_Notice;

   function Category_Accent (Cat : M.Event_Category) return UI.Color is
   begin
      case Cat is
         when M.Cat_Work        => return 16#256E80#; -- CuBit teal
         when M.Cat_Personal    => return 16#2A78D6#; -- Alloy cobalt
         when M.Cat_Meal_Errand => return 16#2E8B57#; -- Sage green
         when M.Cat_Holiday     => return 16#7C5CBA#; -- Subtle violet
      end case;
   end Category_Accent;

   procedure Rebuild_Agenda (V : in out View_State) is
      Ev_Slots : M.Slot_List;
      Ev_Cnt   : Natural;
      Td_Slots : M.Slot_List;
      Td_Cnt   : Natural;
   begin
      V.Agenda_Count := 0;
      for Offset in 0 .. 30 loop
         declare
            D : constant CG.Calendar_Date := CG.Add_Days (V.Model.Today, Offset);
         begin
            M.Events_For_Date (V.Model, D, Ev_Slots, Ev_Cnt);
            for I in 1 .. Ev_Cnt loop
               exit when V.Agenda_Count >= Max_Agenda_Rows;
               V.Agenda_Count := V.Agenda_Count + 1;
               V.Agenda_Items (V.Agenda_Count) := (Date => D, Is_Todo => False, Slot => Ev_Slots (I));
            end loop;

            M.Todos_For_Date (V.Model, D, Td_Slots, Td_Cnt);
            for I in 1 .. Td_Cnt loop
               exit when V.Agenda_Count >= Max_Agenda_Rows;
               V.Agenda_Count := V.Agenda_Count + 1;
               V.Agenda_Items (V.Agenda_Count) := (Date => D, Is_Todo => True, Slot => Td_Slots (I));
            end loop;
         end;
      end loop;
      if V.Agenda_Sel > V.Agenda_Count and then V.Agenda_Count > 0 then
         V.Agenda_Sel := V.Agenda_Count;
      elsif V.Agenda_Count > 0 and then V.Agenda_Sel = 0 then
         V.Agenda_Sel := 1;
      end if;
   end Rebuild_Agenda;

   procedure Parse_Time_Span
     (Spec      : String;
      Start_Min : out Natural;
      End_Min   : out Natural;
      All_Day   : out Boolean)
   is
      function Parse_HHMM (S : String; Ok : out Boolean) return Natural is
         F : Integer := S'First;
         L : Integer := S'Last;
         Colon : Integer := 0;
         H, Min : Natural := 0;
      begin
         Ok := False;
         while F <= L and then S (F) = ' ' loop F := F + 1; end loop;
         while L >= F and then S (L) = ' ' loop L := L - 1; end loop;
         if F > L then
            return 0;
         end if;
         for I in F .. L loop
            if S (I) = ':' then
               Colon := I;
               exit;
            end if;
         end loop;
         if Colon = 0 or else Colon = F or else Colon = L then
            return 0;
         end if;
         for I in F .. Colon - 1 loop
            if S (I) not in '0' .. '9' then return 0; end if;
            H := H * 10 + (Character'Pos (S (I)) - Character'Pos ('0'));
            if H > 23 then return 0; end if;
         end loop;
         for I in Colon + 1 .. L loop
            if S (I) not in '0' .. '9' then return 0; end if;
            Min := Min * 10 + (Character'Pos (S (I)) - Character'Pos ('0'));
            if Min > 59 then return 0; end if;
         end loop;
         Ok := True;
         return H * 60 + Min;
      end Parse_HHMM;

      Dash : Integer := 0;
      Ok1, Ok2 : Boolean := False;
      S_Min, E_Min : Natural := 0;
   begin
      Start_Min := 600;
      End_Min := 660;
      All_Day := False;

      if Spec'Length = 0 then
         All_Day := True;
         Start_Min := 0;
         End_Min := 1440;
         return;
      end if;

      for I in Spec'Range loop
         if Spec (I) = '-' then
            Dash := I;
            exit;
         end if;
      end loop;

      if Dash > Spec'First and then Dash < Spec'Last then
         S_Min := Parse_HHMM (Spec (Spec'First .. Dash - 1), Ok1);
         E_Min := Parse_HHMM (Spec (Dash + 1 .. Spec'Last), Ok2);
         if Ok1 and then Ok2 and then E_Min > S_Min then
            Start_Min := S_Min;
            End_Min := E_Min;
         elsif Ok1 then
            Start_Min := S_Min;
            End_Min := Natural'Min (1439, S_Min + 60);
         end if;
      else
         S_Min := Parse_HHMM (Spec, Ok1);
         if Ok1 then
            Start_Min := S_Min;
            End_Min := Natural'Min (1439, S_Min + 60);
         elsif Spec'Length >= 3 and then (Spec (Spec'First) = 'a' or else Spec (Spec'First) = 'A') then
            All_Day := True;
            Start_Min := 0;
            End_Min := 1440;
         end if;
      end if;
   end Parse_Time_Span;

   procedure Initialize (V : out View_State; Seed_Examples : Boolean := False) is
      Acc : Boolean := False;
   begin
      M.Init_Default (V.Model, Seed_Examples => Seed_Examples);
      V.Icons := (others => <>);
      V.Split_Pos := 760;
      V.Split_Sized := False;
      V.Has_Hover := False;
      V.Hovered_Date := V.Model.Today;
      V.Week_Rect := (others => 0);
      V.Week_Start := CG.Add_Days (V.Model.Selected_Date, -Integer (CG.Weekday_Of (V.Model.Selected_Date)));
      V.Agenda_Rows_R := (others => 0);
      V.Agenda_Count := 0;
      V.Agenda_Sel := 1;
      V.Agenda_Hover := 0;
      V.Schedule_Rect := (others => 0);
      V.Day_Ev_Slots := [others => 0];
      V.Day_Ev_Count := 0;
      V.Add_Modal := False;
      V.Add_Focus := MF_Title;
      Title_Edits.Initialize (V.Title_Edit, "", Acc);
      Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
      pragma Unreferenced (Acc);
      V.Add_Category := M.Cat_Work;
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := 0;
      V.Last_Bounds := (0, 0, 1100, 720);

      --  Agenda table: Date | Time | Title | Category / Source | Weather
      V.Agenda_Cols.Count := 5;
      V.Agenda_Cols.Flexible := 3;
      V.Agenda_Cols.Cell_Padding := 6;
      V.Agenda_Cols.Width (1 .. 5) := [140, 108, 240, 148, 184];
      V.Agenda_Cols.Minimum (1 .. 5) := [96, 76, 120, 96, 110];

      Combo.Set_Selection
        (V.Holiday_Combo, Build_Holiday_Combo_Model,
         M.Holiday_Pref'Pos (V.Model.Holiday_Setting) + 1);
      Rebuild_Agenda (V);
   end Initialize;

   ---------------------------------------------------------------------------
   --  Pill helper for Month grid cells (events + Note To-Dos)
   ---------------------------------------------------------------------------
   procedure Draw_Cell_Pill
     (C          : UI.Canvas;
      R          : UI.Rect;
      BG         : UI.Color;
      Border     : UI.Color;
      Stripe     : UI.Color;
      Text       : String;
      Text_Color : UI.Color;
      Is_Todo    : Boolean := False;
      Checked    : Boolean := False)
   is
      Pad_L : constant Natural := (if Is_Todo then 18 else 7);
   begin
      if R.w < 24 or else R.h < 14 then
         return;
      end if;
      UI.Fill_Rect (C, R, BG);
      UI.Stroke_Rect (C, R, Border, Border);
      if Is_Todo then
         --  Mini 10x10 3D-feel checkbox indicator inside the To-Do pill.
         declare
            BX : constant Natural := R.x + 4;
            BY : constant Natural := R.y + (R.h - 10) / 2;
         begin
            UI.Fill_Rect (C, (BX, BY, 10, 10), (if Checked then Stripe else 16#FFFFFF#));
            UI.Stroke_Rect (C, (BX, BY, 10, 10), Stripe, Stripe);
            if Checked then
               UI.Fill_Rect (C, (BX + 2, BY + 4, 2, 2), 16#FFFFFF#);
               UI.Fill_Rect (C, (BX + 4, BY + 6, 2, 2), 16#FFFFFF#);
               UI.Fill_Rect (C, (BX + 6, BY + 3, 2, 3), 16#FFFFFF#);
            end if;
         end;
      else
         UI.Fill_Rect (C, (R.x + 1, R.y + 1, 3, R.h - 2), Stripe);
      end if;
      UI.Draw_UI_Text_Transparent
        (C, R.x + Pad_L, R.y + (if R.h > UI.UI_Text_Height then (R.h - UI.UI_Text_Height) / 2 else 0),
         UI.Fit_UI_Text (Text, (if R.w > Pad_L + 4 then R.w - Pad_L - 4 else 0)),
         Text_Color);
   end Draw_Cell_Pill;

   ---------------------------------------------------------------------------
   --  Week Hourly Schedule Renderer (7-day column strip with inline CVIF weather)
   ---------------------------------------------------------------------------
   procedure Draw_Week_View
     (V      : in out View_State;
      C      : UI.Canvas;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Colors : UI.Theme)
   is
      Start_Hr : constant Natural := 8;
      End_Hr   : constant Natural := 19;
      Hours    : constant Natural := End_Hr - Start_Hr + 1; -- 12 rows (08:00..19:00)
      Gutter_W : constant Natural := 54;
      Hdr_H    : constant Natural := 42;
      In_R     : constant UI.Rect :=
        (Bounds.x + 1, Bounds.y + 1,
         (if Bounds.w > 2 then Bounds.w - 2 else 0),
         (if Bounds.h > 2 then Bounds.h - 2 else 0));
      Grid_X   : constant Natural := In_R.x + Gutter_W;
      Grid_W   : constant Natural := (if In_R.w > Gutter_W then In_R.w - Gutter_W else 0);
      Grid_Y   : constant Natural := In_R.y + Hdr_H;
      Grid_H   : constant Natural := (if In_R.h > Hdr_H then In_R.h - Hdr_H else 0);
      H_Top    : constant UI.Color := UI.Blend (Colors.highlight, Colors.panel, 110);
      H_Bot    : constant UI.Color := UI.Blend (Colors.shadow, Colors.panel, 28);
      Grid_Ln  : constant UI.Color := UI.Blend (Colors.edge, Colors.field, 78);
   begin
      V.Week_Start := CG.Add_Days (V.Model.Selected_Date, -Integer (CG.Weekday_Of (V.Model.Selected_Date)));
      V.Week_Rect := (Grid_X, In_R.y, Grid_W, In_R.h);
      UI.Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      Controls.Add_Surface (Map, ID_WEEK_SURF, V.Week_Rect);

      if Grid_W < 140 or else Grid_H < 120 then
         return;
      end if;

      --  Raised Alloy 7-day header strip with inline CVIF weather icon + Hi/Lo.
      UI.Fill_Vertical_Gradient (C, (In_R.x, In_R.y, In_R.w, Hdr_H), H_Top, H_Bot);
      UI.Fill_Rect (C, (In_R.x, Grid_Y - 1, In_R.w, 1), Colors.edge);

      for Col in CG.Weekday loop
         declare
            D      : constant CG.Calendar_Date := CG.Add_Days (V.Week_Start, Col);
            X0     : constant Natural := Grid_X + (Col * Grid_W) / 7;
            X1     : constant Natural := Grid_X + ((Col + 1) * Grid_W) / 7;
            CW     : constant Natural := (if X1 > X0 then X1 - X0 else 0);
            Is_Sel : constant Boolean := (D = V.Model.Selected_Date);
            Is_Tod : constant Boolean := (D = V.Model.Today);
            W_Idx  : constant Natural := M.Weather_For_Date (V.Model, D);
            Day_S  : constant String := CG.Weekday_Short (Col) & " " & Int_Img (D.Day);
         begin
            if Is_Sel then
               UI.Fill_Rect (C, (X0 + 1, In_R.y + 1, (if CW > 2 then CW - 2 else 0), Hdr_H - 2),
                             UI.Blend (Colors.selection, Colors.panel, 46));
            end if;
            UI.Fill_Rect (C, (X0, In_R.y, 1, In_R.h), Grid_Ln);

            if Is_Tod or else Is_Sel then
               UI.Draw_Emphasis_Text_Transparent
                 (C, X0 + 6, In_R.y + 4, Day_S,
                  (if Is_Tod then Colors.selection else Colors.text));
            else
               UI.Draw_UI_Text_Transparent (C, X0 + 6, In_R.y + 4, Day_S, Colors.text);
            end if;

            if W_Idx > 0 and then CW > 74 then
               declare
                  W : M.Day_Weather renames V.Model.Forecast (W_Idx);
                  TS : constant String :=
                    M.Format_Temp_Short (W.High_C10, V.Model.Use_Metric)
                    & "/" & M.Format_Temp_Short (W.Low_C10, V.Model.Use_Metric);
               begin
                  Calendar_Icons.Draw_Cell_Icon (C, V.Icons, X0 + 6, In_R.y + 22, W.Icon);
                  UI.Draw_UI_Text_Transparent (C, X0 + 25, In_R.y + 22, TS, Colors.muted);
               end;
            end if;
         end;
      end loop;

      --  Hourly rows & time labels.
      for H_Idx in 0 .. Hours - 1 loop
         declare
            Y0 : constant Natural := Grid_Y + (H_Idx * Grid_H) / Hours;
            Lbl : constant String := M.Format_Time ((Start_Hr + H_Idx) * 60);
         begin
            if H_Idx > 0 then
               UI.Fill_Rect (C, (In_R.x, Y0, In_R.w, 1), Grid_Ln);
            end if;
            UI.Draw_UI_Text_Transparent (C, In_R.x + 6, Y0 + 4, Lbl, Colors.muted);
         end;
      end loop;

      --  Draw timed event blocks & due To-Dos inside each day column.
      for Col in CG.Weekday loop
         declare
            D        : constant CG.Calendar_Date := CG.Add_Days (V.Week_Start, Col);
            X0       : constant Natural := Grid_X + (Col * Grid_W) / 7;
            X1       : constant Natural := Grid_X + ((Col + 1) * Grid_W) / 7;
            CW       : constant Natural := (if X1 > X0 then X1 - X0 else 0);
            Ev_Slots : M.Slot_List;
            Ev_Cnt   : Natural;
            Td_Slots : M.Slot_List;
            Td_Cnt   : Natural;
         begin
            M.Events_For_Date (V.Model, D, Ev_Slots, Ev_Cnt);
            for I in 1 .. Ev_Cnt loop
               declare
                  E   : M.Calendar_Event renames V.Model.Events (Ev_Slots (I));
                  S_M : constant Natural := Natural'Max (Start_Hr * 60, Natural'Min (End_Hr * 60, E.Start_Min));
                  E_M : constant Natural := Natural'Max (S_M + 45, Natural'Min ((End_Hr + 1) * 60, E.End_Min));
                  EY0 : constant Natural := Grid_Y + ((S_M - Start_Hr * 60) * Grid_H) / (Hours * 60);
                  EY1 : constant Natural := Grid_Y + ((E_M - Start_Hr * 60) * Grid_H) / (Hours * 60);
                  EH  : constant Natural := Natural'Max (22, (if EY1 > EY0 then EY1 - EY0 else 22));
                  Acc : constant UI.Color := Category_Accent (E.Category);
                  BG  : constant UI.Color := UI.Blend (Acc, Colors.field, 38);
                  BR  : constant UI.Color := UI.Blend (Acc, Colors.field, 130);
                  ER  : constant UI.Rect := (X0 + 3, EY0 + 1, (if CW > 6 then CW - 6 else 0), EH - 2);
               begin
                  UI.Fill_Rect (C, ER, BG);
                  UI.Stroke_Rect (C, ER, BR, BR);
                  UI.Fill_Rect (C, (ER.x + 1, ER.y + 1, 3, (if ER.h > 2 then ER.h - 2 else 0)), Acc);
                  UI.Draw_Emphasis_Text_Transparent
                    (C, ER.x + 7, ER.y + 3,
                     UI.Fit_UI_Text (E.Title (1 .. E.Title_Len), (if ER.w > 10 then ER.w - 10 else 0)),
                     Colors.text);
                  if ER.h >= 34 then
                     UI.Draw_UI_Text_Transparent
                       (C, ER.x + 7, ER.y + 19,
                        UI.Fit_UI_Text (M.Format_Time (E.Start_Min) & "-" & M.Format_Time (E.End_Min),
                                        (if ER.w > 10 then ER.w - 10 else 0)),
                        Colors.muted);
                  end if;
               end;
            end loop;

            --  Show due Note To-Dos cleanly near the top of the day column (08:00 band).
            M.Todos_For_Date (V.Model, D, Td_Slots, Td_Cnt);
            for I in 1 .. Natural'Min (2, Td_Cnt) loop
               declare
                  T  : M.Synced_Todo renames V.Model.Todos (Td_Slots (I));
                  TR : constant UI.Rect := (X0 + 3, Grid_Y + 3 + (I - 1) * 20,
                                            (if CW > 6 then CW - 6 else 0), 18);
               begin
                  Draw_Cell_Pill
                    (C, TR,
                     BG => 16#FEF6DC#, Border => 16#D9B85B#, Stripe => 16#B8860B#,
                     Text => T.Text (1 .. T.Text_Len),
                     Text_Color => (if T.Checked then Colors.muted else Colors.text),
                     Is_Todo => True, Checked => T.Checked);
               end;
            end loop;
         end;
      end loop;
   end Draw_Week_View;

   ---------------------------------------------------------------------------
   --  Agenda Table Renderer (CuBit.UI.Tables)
   ---------------------------------------------------------------------------
   procedure Draw_Agenda_View
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T   : constant UI.Rect :=
        (Bounds.x + 1, Bounds.y + 1,
         (if Bounds.w > 2 then Bounds.w - 2 else 0),
         (if Bounds.h > 2 then Bounds.h - 2 else 0));
      H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
      R_Area : constant UI.Rect :=
        (In_T.x, In_T.y + H_Rect.h, In_T.w,
         (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
      Right_F : constant Tables.Column_Flags := [others => False];

      function Title (Col : Tables.Column_Index) return String is
        (case Col is
            when 1 => "Date",
            when 2 => "Time",
            when 3 => "Event / Note To-Do",
            when 4 => "Source / Category",
            when others => "Forecast");
      procedure Draw_H is new Tables.Columns_Header (Title);
   begin
      Rebuild_Agenda (V);
      V.Agenda_Rows_R := R_Area;

      UI.Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      Controls.Add_Surface (Map, ID_AGENDA_SURF, R_Area);
      Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
              V.Agenda_Cols, Right_Aligned => Right_F);

      for R in 1 .. V.Agenda_Count loop
         exit when (R - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
         declare
            Item  : Agenda_Row renames V.Agenda_Items (R);
            RBox  : constant UI.Rect := (R_Area.x, R_Area.y + (R - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
            Sel   : constant Boolean := (R = V.Agenda_Sel);
            W_Idx : constant Natural := M.Weather_For_Date (V.Model, Item.Date);
            Date_S : constant String :=
              (if Item.Date = V.Model.Today then "Today - " else CG.Weekday_Short (CG.Weekday_Of (Item.Date)) & " ")
              & CG.Month_Short (Item.Date.Month) & " " & Int_Img (Item.Date.Day);

            function Cell (Col : Tables.Column_Index) return String is
            begin
               case Col is
                  when 1 => return Date_S;
                  when 2 =>
                     if Item.Is_Todo then
                        return "Due To-Do";
                     elsif V.Model.Events (Item.Slot).All_Day then
                        return "All Day";
                     else
                        return M.Format_Time (V.Model.Events (Item.Slot).Start_Min)
                          & "-" & M.Format_Time (V.Model.Events (Item.Slot).End_Min);
                     end if;
                  when 3 =>
                     if Item.Is_Todo then
                        return (if V.Model.Todos (Item.Slot).Checked then "[x] " else "[ ] ")
                          & V.Model.Todos (Item.Slot).Text (1 .. V.Model.Todos (Item.Slot).Text_Len);
                     else
                        return V.Model.Events (Item.Slot).Title (1 .. V.Model.Events (Item.Slot).Title_Len);
                     end if;
                  when 4 =>
                     if Item.Is_Todo then
                        return "Notes: " & V.Model.Todos (Item.Slot).Source (1 .. V.Model.Todos (Item.Slot).Source_Len);
                     else
                        return M.Category_Label (V.Model.Events (Item.Slot).Category);
                     end if;
                  when others =>
                     if W_Idx > 0 then
                        declare
                           W : M.Day_Weather renames V.Model.Forecast (W_Idx);
                        begin
                           return M.Format_Temp_Short (W.High_C10, V.Model.Use_Metric)
                             & "/" & M.Format_Temp_Short (W.Low_C10, V.Model.Use_Metric)
                             & " " & W.Cond (1 .. W.Cond_Len);
                        end;
                     else
                        return "-";
                     end if;
               end case;
            end Cell;

            function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
            begin
               if Sel then
                  return Default;
               elsif Col = 2 or else Col = 4 or else Col = 5 then
                  return Colors.muted;
               elsif Item.Is_Todo and then V.Model.Todos (Item.Slot).Checked then
                  return Colors.muted;
               else
                  return Default;
               end if;
            end Ink;

            procedure Draw_Accessory
              (Col      : Tables.Column_Index;
               Cell_C   : UI.Canvas;
               Cell_Box : UI.Rect;
               Selected : Boolean)
            is
               pragma Unreferenced (Selected);
            begin
               if Col = 5 and then W_Idx > 0 then
                  Calendar_Icons.Draw_Cell_Icon
                    (Cell_C, V.Icons, Cell_Box.x + V.Agenda_Cols.Cell_Padding,
                     Cell_Box.y + (if Cell_Box.h > 16 then (Cell_Box.h - 16) / 2 else 0),
                     V.Model.Forecast (W_Idx).Icon);
               end if;
            end Draw_Accessory;

            Indents : constant Tables.Column_Widths :=
              [5 => (if W_Idx > 0 then 22 else 0), others => 0];
            procedure Draw_R is new Tables.Draw_Columns_Row_Rich (Cell, Ink, Draw_Accessory);
         begin
            Draw_R (C, RBox, Colors, V.Agenda_Cols, Sel, R = V.Agenda_Hover,
                    Right_Aligned => Right_F, Column_Indents => Indents);
         end;
      end loop;
   end Draw_Agenda_View;

   ---------------------------------------------------------------------------
   --  Main Render
   ---------------------------------------------------------------------------
   procedure Render
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Outer_Box   : constant Stacks.Box := Stacks.To_Box (Body_Bounds);
      Inner_Box   : constant Stacks.Box := Stacks.Inset (Outer_Box, Widgets.DEFAULT_PADDING, Widgets.DEFAULT_PADDING);
      Root_V      : Stacks.VStack := Stacks.Make_VStack (Inner_Box, Gap => 10);
      Toolbar_B   : Stacks.Box;
      Body_B      : Stacks.Box;
      Status_R    : UI.Rect;
      Left_R      : UI.Rect;
      Right_R     : UI.Rect;
      Holiday_R   : UI.Rect := (0, 0, 0, 0);
      Hol_Def     : constant Combo.Model := Build_Holiday_Combo_Model;
      Menu_Def    : Menus.Model;
   begin
      Menu_Def.Menu_Count := 2;
      Menu_Def.Menus (1) := (Caption => M_CAL_TXT'Access, Mnemonic => 'C');
      Menu_Def.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Menu_Def.Item_Count := 7;
      Menu_Def.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW, Mnemonic => 'N', Command => CMD_NEW_EV, others => <>);
      Menu_Def.Items (2) := (Parent => 1, Caption => MI_EXPORT_TXT'Access, Mnemonic => 'E', Command => CMD_EXPORT, Separator => True, others => <>);
      Menu_Def.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Menu_Def.Items (4) := (Parent => 2, Caption => MI_TODAY_TXT'Access, Hint => CHORD_TODAY, Mnemonic => 'T', Command => CMD_TODAY, Separator => True, others => <>);
      Menu_Def.Items (5) := (Parent => 2, Caption => VIEW_M_TXT'Access, Hint => CHORD_MONTH, Mnemonic => 'M', Command => CMD_MONTH, Checked => V.Model.Mode = M.Mode_Month, others => <>);
      Menu_Def.Items (6) := (Parent => 2, Caption => VIEW_W_TXT'Access, Hint => CHORD_WEEK, Mnemonic => 'W', Command => CMD_WEEK, Checked => V.Model.Mode = M.Mode_Week, others => <>);
      Menu_Def.Items (7) := (Parent => 2, Caption => VIEW_A_TXT'Access, Hint => CHORD_AGENDA, Mnemonic => 'A', Command => CMD_AGENDA, Checked => V.Model.Mode = M.Mode_Agenda, others => <>);

      Action := Action_None;
      V.Last_Bounds := Bounds;
      UI.Fill_Rect (C, Bounds, Colors.panel);
      if Bounds.w < 200 or else Bounds.h < 160 then
         return;
      end if;

      Status_R :=
        (x => Bounds.x,
         y => Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT),
         w => Bounds.w,
         h => Natural'Min (STATUS_HEIGHT, Bounds.h));
      if Root_V.Bottom_Y > STATUS_HEIGHT + Widgets.DEFAULT_PADDING then
         Root_V.Bottom_Y := Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT + Widgets.DEFAULT_PADDING);
      end if;

      Stacks.Take_Top (Root_V, Stacks.Layout_Coord (CONTROL_HEIGHT + 8), Toolbar_B);
      Body_B := Stacks.Remaining_V (Root_V);

      ------------------------------------------------------------------------
      --  1. Top Single-Row Toolbar
      ------------------------------------------------------------------------
      declare
         TB_Rect  : constant UI.Rect := Stacks.To_Rect (Toolbar_B);
         TB_In    : constant Stacks.Box := Stacks.Inset (Toolbar_B, 4, 4);
         TB_H     : Stacks.HStack := Stacks.Make_HStack (TB_In, Gap => Metrics.Space_S);
         Slot     : Stacks.Box;
         Prev_R, Next_R, Tod_R, New_R : UI.Widget_Result;
         Mo_Title : constant String :=
           CG.Month_Name (V.Model.View_Month) & " " & Int_Img (V.Model.View_Year);
         Mo_W     : constant Natural := UI.Emphasis_Text_Width (Mo_Title) + 14;
         Tod_W    : constant Natural := Widgets.Button_Width ("Today", CHORD_TODAY);
         New_W    : constant Natural := Widgets.Button_Width ("     Event", CHORD_NEW);
         Seg_W    : constant Natural := 216;
         Sync_S   : constant String :=
           (if V.Model.City_Len > 0
            then V.Model.City_Name (1 .. V.Model.City_Len)
            else "Local Calendar");
         Mode_Idx : Natural := M.View_Mode'Pos (V.Model.Mode);
         Mode_Chg : Boolean := False;
      begin
         Widgets.Toolbar (C, TB_Rect, Colors);

         Stacks.Take_Left (TB_H, 28, Slot);
         declare
            PR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_PREV, PR, Damage, Colors, "", Prev_R);
            CuBit.UI.Icons.Draw
              (C, PR.x + (if PR.w > 16 then (PR.w - 16) / 2 else 0),
               PR.y + (if PR.h > 16 then (PR.h - 16) / 2 else 0), CuBit.UI.Icons.Go_Back);
         end;
         Stacks.Take_Left (TB_H, 28, Slot);
         declare
            NR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_NEXT, NR, Damage, Colors, "", Next_R);
            CuBit.UI.Icons.Draw
              (C, NR.x + (if NR.w > 16 then (NR.w - 16) / 2 else 0),
               NR.y + (if NR.h > 16 then (NR.h - 16) / 2 else 0), CuBit.UI.Icons.Go_Forward);
         end;

         Stacks.Take_Left (TB_H, Stacks.Layout_Coord (Mo_W), Slot);
         declare
            MR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            UI.Draw_Emphasis_Text_Transparent
              (C, MR.x + 6, MR.y + (if MR.h > UI.UI_Text_Height then (MR.h - UI.UI_Text_Height) / 2 else 0),
               Mo_Title, Colors.text);
         end;

         Stacks.Take_Left (TB_H, Stacks.Layout_Coord (Tod_W), Slot);
         Widgets.Button (C, UI_St, Map, ID_BTN_TODAY, Stacks.To_Rect (Slot), Damage, Colors,
                         "Today", Tod_R, hint => CHORD_TODAY);

         Stacks.Take_Left (TB_H, Stacks.Layout_Coord (New_W), Slot);
         declare
            ER : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_NEW, ER, Damage, Colors,
                            "     Event", New_R, hint => CHORD_NEW);
            CuBit.UI.Icons.Draw
              (C, ER.x + 6, ER.y + (if ER.h > 16 then (ER.h - 16) / 2 else 0), CuBit.UI.Icons.Add);
         end;

         Stacks.Take_Right (TB_H, Stacks.Layout_Coord (Widgets.Metadata_Width (Sync_S, with_dot => True) + 4), Slot);
         declare
            BR     : constant UI.Rect := Stacks.To_Rect (Slot);
            Synced : constant Boolean := V.Model.Weather_Synced or else V.Model.Notes_Synced;
         begin
            Widgets.Metadata_Item
              (C, BR, Colors, Sync_S,
               dot_color => (if Synced then Colors.good else Colors.muted),
               with_dot => True, muted => not Synced);
         end;

         Stacks.Take_Right (TB_H, Stacks.Layout_Coord (Seg_W), Slot);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_SEG_VIEW, Stacks.To_Rect (Slot), Damage, Colors,
            VIEW_LABELS, Mode_Idx, Mode_Chg);

         Stacks.Take_Right (TB_H, 148, Slot);
         Holiday_R := Stacks.To_Rect (Slot);

         if Prev_R.activated then
            M.Step_Period (V.Model, -1);
         elsif Next_R.activated then
            M.Step_Period (V.Model, 1);
         elsif Tod_R.activated then
            M.Go_Today (V.Model);
         elsif New_R.activated then
            V.Add_Modal := True;
            V.Add_Focus := MF_Title;
            declare
               Acc : Boolean := False;
            begin
               Title_Edits.Initialize (V.Title_Edit, "", Acc);
               Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
               pragma Unreferenced (Acc);
            end;
            UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
         elsif Mode_Chg and then Mode_Idx <= 2 then
            M.Set_Mode (V.Model, M.View_Mode'Val (Mode_Idx));
         end if;
      end;

      ------------------------------------------------------------------------
      --  2. Main 2-Pane Split: Calendar View (Left) | Day Inspector (Right)
      ------------------------------------------------------------------------
      declare
         Main_R : constant UI.Rect := Stacks.To_Rect (Body_B);
      begin
         if not V.Split_Sized and then Main_R.w > 500 then
            V.Split_Pos := (Main_R.w * 72) / 100;
            V.Split_Sized := True;
         end if;
         Widgets.Split_Pane
           (C, UI_St, Map, ID_SPLIT_MAIN, Main_R, Damage, Colors,
            vertical => True, position => V.Split_Pos,
            first => Left_R, second => Right_R, minFirst => 440, minSecond => 260);
      end;

      --  2A. Left Pane: Month / Week / Agenda
      case V.Model.Mode is
         when M.Mode_Month =>
            declare
               procedure Draw_Cell_Content
                 (Cell_C       : UI.Canvas;
                  Date         : CG.Calendar_Date;
                  In_Month     : Boolean;
                  Is_Today     : Boolean;
                  Is_Selected  : Boolean;
                  Header_Right : UI.Rect;
                  Body_Rect    : UI.Rect;
                  Th           : UI.Theme)
               is
                  pragma Unreferenced (In_Month, Is_Today, Is_Selected);
                  W_Idx    : constant Natural := M.Weather_For_Date (V.Model, Date);
                  Ev_Slots : M.Slot_List;
                  Ev_Cnt   : Natural;
                  Td_Slots : M.Slot_List;
                  Td_Cnt   : Natural;
                  Cur_Y    : Natural := Body_Rect.y;
                  Pill_H   : constant Natural := 18;
                  Drawn    : Natural := 0;
                  Total    : Natural;
               begin
                  --  Inline mini CVIF weather icon + Hi/Lo temp in top-right corner!
                  if W_Idx > 0 and then Header_Right.w >= 40 then
                     declare
                        W  : M.Day_Weather renames V.Model.Forecast (W_Idx);
                        TS : constant String :=
                          M.Format_Temp_Short (W.High_C10, V.Model.Use_Metric)
                          & "/" & M.Format_Temp_Short (W.Low_C10, V.Model.Use_Metric);
                        TW : constant Natural := UI.UI_Text_Width (TS);
                        TX : constant Natural :=
                          (if Header_Right.x + Header_Right.w > TW then Header_Right.x + Header_Right.w - TW else Header_Right.x);
                     begin
                        UI.Draw_UI_Text_Transparent (Cell_C, TX, Header_Right.y + 2, TS, Th.muted);
                        if TX >= Header_Right.x + 16 then
                           Calendar_Icons.Draw_Cell_Icon (Cell_C, V.Icons, TX - 18, Header_Right.y + 2, W.Icon);
                        end if;
                     end;
                  end if;

                  M.Events_For_Date (V.Model, Date, Ev_Slots, Ev_Cnt);
                  M.Todos_For_Date (V.Model, Date, Td_Slots, Td_Cnt);
                  Total := Ev_Cnt + Td_Cnt;

                  for I in 1 .. Ev_Cnt loop
                     exit when Cur_Y + Pill_H > Body_Rect.y + Body_Rect.h;
                     declare
                        E   : M.Calendar_Event renames V.Model.Events (Ev_Slots (I));
                        Acc : constant UI.Color := Category_Accent (E.Category);
                        BG  : constant UI.Color := UI.Blend (Acc, Th.field, 32);
                        BR  : constant UI.Color := UI.Blend (Acc, Th.field, 105);
                        Lbl : constant String :=
                          (if E.All_Day then E.Title (1 .. E.Title_Len)
                           else M.Format_Time (E.Start_Min) & " " & E.Title (1 .. E.Title_Len));
                     begin
                        Draw_Cell_Pill (Cell_C, (Body_Rect.x, Cur_Y, Body_Rect.w, Pill_H),
                                        BG, BR, Acc, Lbl, Th.text);
                        Cur_Y := Cur_Y + Pill_H + 3;
                        Drawn := Drawn + 1;
                     end;
                  end loop;

                  for I in 1 .. Td_Cnt loop
                     exit when Cur_Y + Pill_H > Body_Rect.y + Body_Rect.h;
                     declare
                        T : M.Synced_Todo renames V.Model.Todos (Td_Slots (I));
                     begin
                        Draw_Cell_Pill
                          (Cell_C, (Body_Rect.x, Cur_Y, Body_Rect.w, Pill_H),
                           BG => 16#FEF6DC#, Border => 16#D9B85B#, Stripe => 16#B8860B#,
                           Text => T.Text (1 .. T.Text_Len),
                           Text_Color => (if T.Checked then Th.muted else Th.text),
                           Is_Todo => True, Checked => T.Checked);
                        Cur_Y := Cur_Y + Pill_H + 3;
                        Drawn := Drawn + 1;
                     end;
                  end loop;

                  if Total > Drawn and then Cur_Y + 14 <= Body_Rect.y + Body_Rect.h then
                     UI.Draw_UI_Text_Transparent
                       (Cell_C, Body_Rect.x + 4, Cur_Y,
                        "+" & Int_Img (Total - Drawn) & " more", Th.muted);
                  end if;
               end Draw_Cell_Content;

               procedure Draw_Cal is new CG.Draw_Month (Draw_Cell_Content);
            begin
               Draw_Cal
                 (C, Map, ID_GRID_SURF, Left_R, Colors,
                  V.Model.View_Year, V.Model.View_Month,
                  V.Model.Today, V.Model.Selected_Date,
                  V.Has_Hover, V.Hovered_Date,
                  Focused => (UI_St.keyboardItem = State.Widget_ID (ID_GRID_SURF)),
                  Layout  => V.Grid_Layout);
            end;

         when M.Mode_Week =>
            Draw_Week_View (V, C, Map, Left_R, Colors);

         when M.Mode_Agenda =>
            Draw_Agenda_View (V, C, UI_St, Map, Left_R, Damage, Colors);
      end case;

      ------------------------------------------------------------------------
      --  2B. Right Pane: Selected Day Inspector (Weather + Schedule + To-Dos)
      ------------------------------------------------------------------------
      declare
         Side_V   : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Right_R), Gap => 10);
         Title_B  : Stacks.Box;
         Weath_B  : Stacks.Box;
         Sched_B  : Stacks.Box;
         Todos_B  : Stacks.Box;
         Sel_D    : constant CG.Calendar_Date := V.Model.Selected_Date;
         Day_Head : constant String :=
           CG.Weekday_Name (CG.Weekday_Of (Sel_D)) & ", "
           & CG.Month_Short (Sel_D.Month) & " " & Int_Img (Sel_D.Day);
         W_Idx    : constant Natural := M.Weather_For_Date (V.Model, Sel_D);
         Td_Slots : M.Slot_List;
         Td_Cnt   : Natural;
      begin
         M.Events_For_Date (V.Model, Sel_D, V.Day_Ev_Slots, V.Day_Ev_Count);
         M.Todos_For_Date (V.Model, Sel_D, Td_Slots, Td_Cnt);

         Stacks.Take_Top (Side_V, 26, Title_B);
         declare
            TR : constant UI.Rect := Stacks.To_Rect (Title_B);
         begin
            UI.Draw_Emphasis_Text_Transparent (C, TR.x + 2, TR.y + 4, Day_Head, Colors.text);
            if Sel_D = V.Model.Today then
               declare
                  BW : constant Natural := Widgets.Badge_Width ("Today");
               begin
                  if TR.w >= BW + 8 then
                     Widgets.Badge (C, (TR.x + TR.w - BW, TR.y + 2, BW, 20), Colors, "Today", Widgets.Badge_Good);
                  end if;
               end;
            end if;
         end;

         --  Day Forecast GroupBox (pulled live from com.cubit-os.weather.forecast).
         Stacks.Take_Top (Side_V, 118, Weath_B);
         declare
            W_In  : UI.Rect;
            W_Hdr : constant String := "Day Forecast - " & V.Model.City_Name (1 .. V.Model.City_Len);
         begin
            Widgets.Group_Box (C, Stacks.To_Rect (Weath_B), Colors, W_Hdr, W_In, padding => 8);
            if W_Idx > 0 and then W_In.w > 120 then
               declare
                  W : M.Day_Weather renames V.Model.Forecast (W_Idx);
                  TX : constant Natural := W_In.x + 48;
                  AW : constant Natural := (if W_In.x + W_In.w > TX + 4 then W_In.x + W_In.w - TX - 4 else 0);
                  L1 : constant String :=
                    "High " & M.Format_Temp_Unit (W.High_C10, V.Model.Use_Metric)
                    & " / Low " & M.Format_Temp_Unit (W.Low_C10, V.Model.Use_Metric);
                  L2 : constant String :=
                    "Precip " & Int_Img (W.Precip_Pct) & "%  |  "
                    & M.Format_Wind_Short (W.Wind_Kph10, W.Wind_Deg, V.Model.Use_Metric);
                  Av_Tag : constant String := V.Model.ICAO & " " & V.Model.Flight_Cat (1 .. V.Model.Flight_Cat_Len);
                  BW : constant Natural := Widgets.Metadata_Width (Av_Tag, with_dot => True);
               begin
                  Calendar_Icons.Draw_Card_Icon (C, V.Icons, W_In.x + 4, W_In.y + 4, W.Icon);
                  UI.Draw_Emphasis_Text_Transparent
                    (C, TX, W_In.y + 2, UI.Fit_UI_Text (W.Cond (1 .. W.Cond_Len), AW), Colors.text);
                  UI.Draw_UI_Text_Transparent
                    (C, TX, W_In.y + 21, UI.Fit_UI_Text (L1, AW), Colors.muted);
                  UI.Draw_UI_Text_Transparent
                    (C, TX, W_In.y + 39, UI.Fit_UI_Text (L2, AW), Colors.muted);
                  Widgets.Metadata_Item
                    (C, (TX, W_In.y + 60, BW, 20), Colors, Av_Tag,
                     dot_color => Colors.good, with_dot => True, muted => False);
                  if AW > BW + 18 then
                     Widgets.Metadata_Item
                       (C, (TX + BW + 10, W_In.y + 60, AW - BW - 10, 20), Colors,
                        "Region & Time", muted => True);
                  end if;
               end;
            else
               UI.Draw_UI_Text_Transparent
                 (C, W_In.x + 4, W_In.y + 18, "No 7-day forecast cached for this date.", Colors.muted);
               UI.Draw_UI_Text_Transparent
                 (C, W_In.x + 4, W_In.y + 38,
                  (if V.Model.Forecast_Count = 0
                   then "Open Weather to sync the 7-day forecast."
                   else "Forecast covers the next 7 days."),
                  Colors.muted);
            end if;
         end;

         --  Schedule GroupBox (events on selected date + quick action buttons).
         Stacks.Take_Top (Side_V, 240, Sched_B);
         declare
            S_In   : UI.Rect;
            S_Hdr  : constant String := "Schedule (" & Int_Img (V.Day_Ev_Count) & ")";
            Add_R, Del_R, Exp_R : UI.Widget_Result;
         begin
            Widgets.Group_Box (C, Stacks.To_Rect (Sched_B), Colors, S_Hdr, S_In, padding => 8);
            if S_In.w > 100 and then S_In.h > CONTROL_HEIGHT + 24 then
               declare
                  List_R : constant UI.Rect :=
                    (S_In.x, S_In.y, S_In.w, S_In.h - CONTROL_HEIGHT - 8);
                  Btn_Y  : constant Natural := S_In.y + S_In.h - CONTROL_HEIGHT;
                  Add_W  : constant Natural := Widgets.Button_Width ("+ Add");
                  Del_W  : constant Natural := Widgets.Button_Width ("Delete");
                  Exp_W  : constant Natural := Widgets.Button_Width ("Export");
               begin
                  V.Schedule_Rect := List_R;
                  UI.Draw_Sunken_Box (C, List_R, Colors.field, Colors);
                  Controls.Add_Surface (Map, ID_SCHED_SURF, List_R);

                  if V.Day_Ev_Count = 0 then
                     UI.Draw_UI_Text_Transparent
                       (C, List_R.x + 10, List_R.y + 14, "No events scheduled.", Colors.muted);
                  else
                     for I in 1 .. V.Day_Ev_Count loop
                        declare
                           E    : M.Calendar_Event renames V.Model.Events (V.Day_Ev_Slots (I));
                           EY   : constant Natural := List_R.y + 4 + (I - 1) * 46;
                           Sel  : constant Boolean := (E.Id = V.Model.Selected_Ev_Id);
                           Acc  : constant UI.Color := Category_Accent (E.Category);
                           Card : constant UI.Rect := (List_R.x + 4, EY, List_R.w - 8, 42);
                           T_S  : constant String :=
                             (if E.All_Day then "All Day  "
                              else M.Format_Time (E.Start_Min) & " - " & M.Format_Time (E.End_Min) & "  ");
                           Sub  : constant String :=
                             M.Category_Label (E.Category)
                             & (if E.Loc_Len > 0 then "  |  " & E.Location (1 .. E.Loc_Len) else "")
                             & (if E.Reminder_Min > 0 then "  |  " & Int_Img (E.Reminder_Min) & "m" else "");
                        begin
                           exit when EY + 42 > List_R.y + List_R.h - 2;
                           if Sel then
                              UI.Fill_Rect (C, Card, UI.Blend (Colors.selection, Colors.field, 28));
                           elsif I mod 2 = 0 then
                              UI.Fill_Rect (C, Card, UI.Blend (Colors.panel, Colors.field, 30));
                           end if;
                           UI.Fill_Rect (C, (Card.x, Card.y + 2, 4, Card.h - 4), Acc);
                           UI.Draw_Emphasis_Text_Transparent
                             (C, Card.x + 10, Card.y + 4,
                              UI.Fit_UI_Text (T_S & E.Title (1 .. E.Title_Len), Card.w - 14),
                              Colors.text);
                           UI.Draw_UI_Text_Transparent
                             (C, Card.x + 10, Card.y + 22,
                              UI.Fit_UI_Text (Sub, Card.w - 14), Colors.muted);
                        end;
                     end loop;
                  end if;

                  Widgets.Button (C, UI_St, Map, ID_BTN_SIDE_ADD,
                                  (S_In.x, Btn_Y, Add_W, CONTROL_HEIGHT), Damage, Colors, "+ Add", Add_R);
                  if V.Model.Selected_Ev_Id > 0 then
                     Widgets.Button (C, UI_St, Map, ID_BTN_SIDE_DEL,
                                     (S_In.x + Add_W + 6, Btn_Y, Del_W, CONTROL_HEIGHT), Damage, Colors, "Delete", Del_R);
                  else
                     Widgets.Disabled_Button (C, (S_In.x + Add_W + 6, Btn_Y, Del_W, CONTROL_HEIGHT), Colors, "Delete");
                     Del_R := (others => False);
                  end if;
                  if S_In.w >= Add_W + Del_W + Exp_W + 12 then
                     Widgets.Button (C, UI_St, Map, ID_BTN_SIDE_EXP,
                                     (S_In.x + S_In.w - Exp_W, Btn_Y, Exp_W, CONTROL_HEIGHT),
                                     Damage, Colors, "Export", Exp_R);
                  else
                     Exp_R := (others => False);
                  end if;

                  if Add_R.activated then
                     V.Add_Modal := True;
                     V.Add_Focus := MF_Title;
                     declare
                        Acc : Boolean := False;
                     begin
                        Title_Edits.Initialize (V.Title_Edit, "", Acc);
                        Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
                        pragma Unreferenced (Acc);
                     end;
                     UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
                  elsif Del_R.activated then
                     declare
                        Del_Ok : Boolean := False;
                     begin
                        M.Delete_Event (V.Model, V.Model.Selected_Ev_Id, Del_Ok);
                        if Del_Ok then
                           Set_Notice (V, "Deleted event.");
                           Rebuild_Agenda (V);
                           Action := Action_Events_Changed;
                        end if;
                     end;
                  elsif Exp_R.activated then
                     Set_Notice (V, "Exported RFC 5545 .ics snapshot.");
                     Action := Action_Export_ICS;
                  end if;
               end;
            end if;
         end;

         --  Due To-Dos from Notes GroupBox (clickable 3D Checkboxes!).
         Todos_B := Stacks.Remaining_V (Side_V);
         declare
            T_In  : UI.Rect;
            T_Hdr : constant String := "Due To-Dos from Notes (" & Int_Img (Td_Cnt) & ")";
         begin
            Widgets.Group_Box (C, Stacks.To_Rect (Todos_B), Colors, T_Hdr, T_In, padding => 8);
            if T_In.w > 100 and then T_In.h > 44 then
               declare
                  Box_R : constant UI.Rect := (T_In.x, T_In.y, T_In.w, T_In.h - 24);
               begin
                  UI.Draw_Sunken_Box (C, Box_R, Colors.field, Colors);
                  if Td_Cnt = 0 then
                     UI.Draw_UI_Text_Transparent
                       (C, Box_R.x + 10, Box_R.y + 12, "No Note To-Dos due this day.", Colors.muted);
                  else
                     for I in 1 .. Natural'Min (16, Td_Cnt) loop
                        declare
                           Slot : constant Positive := Td_Slots (I);
                           T    : M.Synced_Todo renames V.Model.Todos (Slot);
                           TY   : constant Natural := Box_R.y + 6 + (I - 1) * 28;
                           Chk  : Boolean := T.Checked;
                           Res  : UI.Widget_Result;
                           CB_W : constant Natural := (if Box_R.w > 16 then Box_R.w - 16 else 0);
                        begin
                           exit when TY + 24 > Box_R.y + Box_R.h - 2;
                           Widgets.Checkbox
                             (C, UI_St, Map, ID_TODO_CHK_BASE + Controls.Control_ID (I - 1),
                              (Box_R.x + 8, TY, CB_W, 24), Damage, Colors, Chk, Res,
                              label => UI.Fit_UI_Text (T.Text (1 .. T.Text_Len), (if CB_W > 26 then CB_W - 26 else 0)));
                           if Chk /= T.Checked then
                              M.Toggle_Todo_Slot (V.Model, Slot);
                              Set_Notice (V, "Updated To-Do status.");
                              Rebuild_Agenda (V);
                              Action := Action_Todo_Toggled;
                           end if;
                        end;
                     end loop;
                  end if;
                  if T_In.h >= 20 then
                     UI.Draw_UI_Text_Transparent
                       (C, T_In.x + 2, T_In.y + UI.Sub_Clamp (T_In.h, 17),
                        "Synced with Notes", Colors.muted);
                  end if;
               end;
            end if;
         end;
      end;

      ------------------------------------------------------------------------
      --  3. Bottom Status Line (with raised 3D shortcut keycaps)
      ------------------------------------------------------------------------
      declare
         Line    : SL.Line;
         Lead_S  : constant String :=
           (if V.Notice_Len > 0
            then V.Notice_Buf (1 .. V.Notice_Len)
            else CG.Month_Short (V.Model.View_Month) & " " & Int_Img (V.Model.View_Year)
                 & "  |  " & Int_Img (V.Model.Event_Count) & " events  |  "
                 & Int_Img (V.Model.Open_Todos) & " open Note To-Dos");
         Right_S : constant String := "Synced with Weather & Notes";
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_NEW,    "new");
         SL.Add_Hint (Line, CHORD_TODAY,  "today");
         SL.Add_Hint (Line, CHORD_MONTH,  "month");
         SL.Add_Hint (Line, CHORD_WEEK,   "week");
         SL.Add_Hint (Line, CHORD_AGENDA, "agenda");
         SL.Draw (C, Status_R, Colors, Lead_S, Line, Right_S);
      end;

      Combo.Sync_Selection
        (V.Holiday_Combo, Hol_Def, M.Holiday_Pref'Pos (V.Model.Holiday_Setting) + 1);
      Combo.Draw
        (C, Map, V.Holiday_Combo, Hol_Def, ID_HOLIDAY_COMBO, Holiday_R, Colors,
         Focused => (UI_St.keyboardItem = State.Widget_ID (ID_HOLIDAY_COMBO)));

      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      ------------------------------------------------------------------------
      --  4. Add Event Modal (3D Alloy Draw_Modal_Frame)
      ------------------------------------------------------------------------
      if V.Add_Modal then
         declare
            Frame   : UI.Rect;
            OK_Res, Can_Res, R1, R2 : UI.Widget_Result;
            Add_W   : constant Natural := Widgets.Button_Width ("Add Event", CHORD_ENTER);
            Can_W   : constant Natural := Widgets.Button_Width ("Cancel", CHORD_ESC);
            Cat_Idx : Natural := M.Event_Category'Pos (V.Add_Category);
            Cat_Chg : Boolean := False;
         begin
            UI.Draw_Modal_Frame
              (C, Bounds, Colors, 440, 232,
               "New Event - " & CG.Format_ISO (V.Model.Selected_Date), Frame);

            UI.Draw_UI_Text_Transparent (C, Frame.x + 14, Frame.y + 34, "Title:", Colors.muted);
            if V.Add_Focus = MF_Title then
               UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
               UI_St.textCursor := Title_Edits.Cursor (V.Title_Edit) - 1;
               UI_St.textSelectionStart := Title_Edits.Selection_First (V.Title_Edit) - 1;
               UI_St.textSelectionEnd := Title_Edits.Selection_Last (V.Title_Edit) - 1;
            end if;
            Widgets.Text_Field
              (C, UI_St, Map, ID_MODAL_TITLE,
               (Frame.x + 14, Frame.y + 52, Frame.w - 28, CONTROL_HEIGHT),
               Damage, Colors, Title_Edits.Content (V.Title_Edit), R1);
            if R1.activated then V.Add_Focus := MF_Title; end if;

            UI.Draw_UI_Text_Transparent (C, Frame.x + 14, Frame.y + 88, "Time (HH:MM-HH:MM):", Colors.muted);
            if V.Add_Focus = MF_Time then
               UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TIME);
               UI_St.textCursor := Time_Edits.Cursor (V.Time_Edit) - 1;
               UI_St.textSelectionStart := Time_Edits.Selection_First (V.Time_Edit) - 1;
               UI_St.textSelectionEnd := Time_Edits.Selection_Last (V.Time_Edit) - 1;
            end if;
            Widgets.Text_Field
              (C, UI_St, Map, ID_MODAL_TIME,
               (Frame.x + 14, Frame.y + 106, 150, CONTROL_HEIGHT),
               Damage, Colors, Time_Edits.Content (V.Time_Edit), R2);
            if R2.activated then V.Add_Focus := MF_Time; end if;

            UI.Draw_UI_Text_Transparent (C, Frame.x + 14, Frame.y + 142, "Category:", Colors.muted);
            Widgets.Segmented_Control
              (C, UI_St, Map, ID_MODAL_CAT_SEG,
               (Frame.x + 14, Frame.y + 160, Frame.w - 28, CONTROL_HEIGHT),
               Damage, Colors, CAT_LABELS, Cat_Idx, Cat_Chg);
            if Cat_Chg and then Cat_Idx <= 3 then
               V.Add_Category := M.Event_Category'Val (Cat_Idx);
            end if;

            declare
               BY   : constant Natural := Frame.y + Frame.h - CONTROL_HEIGHT - 10;
               OK_X : constant Natural := Frame.x + Frame.w - 14 - Add_W;
               CN_X : constant Natural := OK_X - 8 - Can_W;
            begin
               Widgets.Button (C, UI_St, Map, ID_MODAL_CANCEL,
                               (CN_X, BY, Can_W, CONTROL_HEIGHT), Damage, Colors,
                               "Cancel", Can_Res, hint => CHORD_ESC);
               Widgets.Button (C, UI_St, Map, ID_MODAL_OK,
                               (OK_X, BY, Add_W, CONTROL_HEIGHT), Damage, Colors,
                               "Add Event", OK_Res, hint => CHORD_ENTER);
               if Can_Res.activated then
                  V.Add_Modal := False;
                  UI_St.keyboardItem := State.NO_ITEM;
               elsif OK_Res.activated then
                  declare
                     Sel_D   : constant CG.Calendar_Date := V.Model.Selected_Date;
                     Created : Natural := 0;
                     S_Min, E_Min : Natural;
                     Is_All_Day   : Boolean;
                  begin
                     Parse_Time_Span (Time_Edits.Content (V.Time_Edit), S_Min, E_Min, Is_All_Day);
                     M.Add_Event (V.Model, Sel_D,
                                  Title_Edits.Content (V.Title_Edit),
                                  Start_Min => S_Min, End_Min => E_Min,
                                  All_Day => Is_All_Day,
                                  Category => V.Add_Category, Created_Id => Created);
                     if Created > 0 then
                        V.Add_Modal := False;
                        UI_St.keyboardItem := State.NO_ITEM;
                        Set_Notice (V, "Added event on " & CG.Format_ISO (Sel_D));
                        Rebuild_Agenda (V);
                        Action := Action_Events_Changed;
                     end if;
                  end;
               end if;
            end;
         end;
      end if;
   end Render;

   ---------------------------------------------------------------------------
   --  Keyboard, Text & Pointer Handling
   ---------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      K : constant Keys.Key := Pressed.Pressed;
      Has_Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
   begin
      Changed := False;
      Action := Action_None;

      if V.Add_Modal then
         if K = Keys.Escape then
            V.Add_Modal := False;
            UI_St.keyboardItem := State.NO_ITEM;
            Changed := True;
            return;
         elsif K = Keys.Tab then
            V.Add_Focus := (if V.Add_Focus = MF_Title then MF_Time else MF_Title);
            Changed := True;
            return;
         elsif K = Keys.Enter then
            declare
               Sel_D   : constant CG.Calendar_Date := V.Model.Selected_Date;
               Created : Natural := 0;
               S_Min, E_Min : Natural;
               Is_All_Day   : Boolean;
            begin
               Parse_Time_Span (Time_Edits.Content (V.Time_Edit), S_Min, E_Min, Is_All_Day);
               M.Add_Event (V.Model, Sel_D,
                            Title_Edits.Content (V.Title_Edit),
                            Start_Min => S_Min, End_Min => E_Min,
                            All_Day => Is_All_Day,
                            Category => V.Add_Category, Created_Id => Created);
               if Created > 0 then
                  V.Add_Modal := False;
                  UI_St.keyboardItem := State.NO_ITEM;
                  Set_Notice (V, "Added event on " & CG.Format_ISO (Sel_D));
                  Rebuild_Agenda (V);
                  Action := Action_Events_Changed;
                  Changed := True;
               end if;
            end;
            return;
         else
            declare
               Ed : Boolean := False;
            begin
               if V.Add_Focus = MF_Title then
                  case K is
                     when Keys.Backspace => Title_Edits.Backspace (V.Title_Edit, Ed); Changed := Ed;
                     when Keys.Delete    => Title_Edits.Delete_Forward (V.Title_Edit, Ed); Changed := Ed;
                     when Keys.Left      => Title_Edits.Move (V.Title_Edit, Title_Edits.Move_Left, Has_Shift); Changed := True;
                     when Keys.Right     => Title_Edits.Move (V.Title_Edit, Title_Edits.Move_Right, Has_Shift); Changed := True;
                     when others         => null;
                  end case;
               else
                  case K is
                     when Keys.Backspace => Time_Edits.Backspace (V.Time_Edit, Ed); Changed := Ed;
                     when Keys.Delete    => Time_Edits.Delete_Forward (V.Time_Edit, Ed); Changed := Ed;
                     when Keys.Left      => Time_Edits.Move (V.Time_Edit, Time_Edits.Move_Left, Has_Shift); Changed := True;
                     when Keys.Right     => Time_Edits.Move (V.Time_Edit, Time_Edits.Move_Right, Has_Shift); Changed := True;
                     when others         => null;
                  end case;
               end if;
            end;
            return;
         end if;
      end if;

      if not V.Add_Modal and then Combo.Is_Open (V.Holiday_Combo) then
         declare
            Def   : constant Combo.Model := Build_Holiday_Combo_Model;
            C_Chg : Boolean := False;
            C_Hnd : Boolean := False;
            CK    : Combo.Key := Combo.Cancel;
         begin
            case K is
               when Keys.Up     => CK := Combo.Up;
               when Keys.Down   => CK := Combo.Down;
               when Keys.Enter  => CK := Combo.Commit;
               when Keys.Escape => CK := Combo.Cancel;
               when others      => return;
            end case;
            Combo.Handle_Key (V.Holiday_Combo, Def, CK, C_Chg, C_Hnd);
            if C_Chg and then Combo.Selection (V.Holiday_Combo) in 1 .. 7 then
               declare
                  H_Chg : Boolean := False;
               begin
                  M.Set_Holiday_Pref
                    (V.Model, M.Holiday_Pref'Val (Combo.Selection (V.Holiday_Combo) - 1), H_Chg);
                  if H_Chg then
                     Rebuild_Agenda (V);
                     Action := Action_Holiday_Changed;
                  end if;
               end;
            end if;
            Changed := C_Hnd;
            return;
         end;
      end if;

      if Pressed.Modifiers (Keys.Ctrl) and then not Pressed.Modifiers (Keys.Alt)
        and then not Pressed.Modifiers (Keys.Shift) and then K = Keys.Q
      then
         Action := Action_Close;
         Changed := True;
         return;
      end if;

      declare
         Menu_Def : Menus.Model;
         Cmd      : Natural := 0;
         M_Hand   : Boolean := False;
      begin
         Menu_Def.Menu_Count := 2;
         Menu_Def.Menus (1) := (Caption => M_CAL_TXT'Access, Mnemonic => 'C');
         Menu_Def.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
         Menu_Def.Item_Count := 7;
         Menu_Def.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW, Mnemonic => 'N', Command => CMD_NEW_EV, others => <>);
         Menu_Def.Items (2) := (Parent => 1, Caption => MI_EXPORT_TXT'Access, Mnemonic => 'E', Command => CMD_EXPORT, Separator => True, others => <>);
         Menu_Def.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
         Menu_Def.Items (4) := (Parent => 2, Caption => MI_TODAY_TXT'Access, Hint => CHORD_TODAY, Mnemonic => 'T', Command => CMD_TODAY, Separator => True, others => <>);
         Menu_Def.Items (5) := (Parent => 2, Caption => VIEW_M_TXT'Access, Hint => CHORD_MONTH, Mnemonic => 'M', Command => CMD_MONTH, Checked => V.Model.Mode = M.Mode_Month, others => <>);
         Menu_Def.Items (6) := (Parent => 2, Caption => VIEW_W_TXT'Access, Hint => CHORD_WEEK, Mnemonic => 'W', Command => CMD_WEEK, Checked => V.Model.Mode = M.Mode_Week, others => <>);
         Menu_Def.Items (7) := (Parent => 2, Caption => VIEW_A_TXT'Access, Hint => CHORD_AGENDA, Mnemonic => 'A', Command => CMD_AGENDA, Checked => V.Model.Mode = M.Mode_Agenda, others => <>);
         Menus.Handle_Chord (V.Menu_State, Menu_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            case Cmd is
               when CMD_NEW_EV =>
                  V.Add_Modal := True;
                  V.Add_Focus := MF_Title;
                  declare
                     Acc : Boolean := False;
                  begin
                     Title_Edits.Initialize (V.Title_Edit, "", Acc);
                     Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
                     pragma Unreferenced (Acc);
                  end;
                  UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
               when CMD_EXPORT => Set_Notice (V, "Exported .ics calendar."); Action := Action_Export_ICS;
               when CMD_CLOSE  => Action := Action_Close;
               when CMD_TODAY  => M.Go_Today (V.Model);
               when CMD_MONTH  => M.Set_Mode (V.Model, M.Mode_Month);
               when CMD_WEEK   => M.Set_Mode (V.Model, M.Mode_Week);
               when CMD_AGENDA => M.Set_Mode (V.Model, M.Mode_Agenda);
               when others     => null;
            end case;
            Changed := True;
            return;
         end if;
      end;

      case K is
         when Keys.T =>
            M.Go_Today (V.Model);
            Changed := True;
         when Keys.N =>
            V.Add_Modal := True;
            V.Add_Focus := MF_Title;
            declare
               Acc : Boolean := False;
            begin
               Title_Edits.Initialize (V.Title_Edit, "", Acc);
               Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
               pragma Unreferenced (Acc);
            end;
            UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
            Changed := True;
         when Keys.M =>
            M.Set_Mode (V.Model, M.Mode_Month);
            Changed := True;
         when Keys.W =>
            M.Set_Mode (V.Model, M.Mode_Week);
            Changed := True;
         when Keys.A =>
            M.Set_Mode (V.Model, M.Mode_Agenda);
            Changed := True;
         when Keys.Left_Bracket =>
            M.Step_Period (V.Model, -1);
            Changed := True;
         when Keys.Right_Bracket =>
            M.Step_Period (V.Model, 1);
            Changed := True;
         when others =>
            declare
               New_D : CG.Calendar_Date := V.Model.Selected_Date;
               Nav_Ok : Boolean := False;
            begin
               CG.Handle_Key (New_D, Pressed, Nav_Ok);
               if Nav_Ok then
                  M.Select_Date (V.Model, New_D);
                  Changed := True;
               end if;
            end;
      end case;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      Ins : Boolean := False;
   begin
      Changed := False;
      Action := Action_None;
      if V.Add_Modal and then Text'Length > 0 then
         if V.Add_Focus = MF_Title then
            Title_Edits.Insert (V.Title_Edit, Text, Ins);
         else
            Time_Edits.Insert (V.Time_Edit, Text, Ins);
         end if;
         Changed := Ins;
      end if;
   end Handle_Text;

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action)
   is
      Hit_D : CG.Calendar_Date;
      Valid : Boolean := False;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
      if V.Add_Modal then
         return;
      end if;

      declare
         Target : constant Controls.Control_ID := Controls.Hit (Map, X, Y);
      begin
         if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
            declare
               Menu_Def : Menus.Model;
               Cmd      : Natural := 0;
               M_Hand   : Boolean := False;
            begin
               Menu_Def.Menu_Count := 2;
               Menu_Def.Menus (1) := (Caption => M_CAL_TXT'Access, Mnemonic => 'C');
               Menu_Def.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
               Menu_Def.Item_Count := 7;
               Menu_Def.Items (1) := (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW, Mnemonic => 'N', Command => CMD_NEW_EV, others => <>);
               Menu_Def.Items (2) := (Parent => 1, Caption => MI_EXPORT_TXT'Access, Mnemonic => 'E', Command => CMD_EXPORT, Separator => True, others => <>);
               Menu_Def.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
               Menu_Def.Items (4) := (Parent => 2, Caption => MI_TODAY_TXT'Access, Hint => CHORD_TODAY, Mnemonic => 'T', Command => CMD_TODAY, Separator => True, others => <>);
               Menu_Def.Items (5) := (Parent => 2, Caption => VIEW_M_TXT'Access, Hint => CHORD_MONTH, Mnemonic => 'M', Command => CMD_MONTH, Checked => V.Model.Mode = M.Mode_Month, others => <>);
               Menu_Def.Items (6) := (Parent => 2, Caption => VIEW_W_TXT'Access, Hint => CHORD_WEEK, Mnemonic => 'W', Command => CMD_WEEK, Checked => V.Model.Mode = M.Mode_Week, others => <>);
               Menu_Def.Items (7) := (Parent => 2, Caption => VIEW_A_TXT'Access, Hint => CHORD_AGENDA, Mnemonic => 'A', Command => CMD_AGENDA, Checked => V.Model.Mode = M.Mode_Agenda, others => <>);
               Menus.Handle_Pointer (V.Menu_State, Menu_Def, Map, ID_MENU_BASE, Target, Action_P, Cmd, M_Hand);
               if M_Hand then
                  case Cmd is
                     when CMD_NEW_EV =>
                        V.Add_Modal := True;
                        V.Add_Focus := MF_Title;
                        declare
                           Acc : Boolean := False;
                        begin
                           Title_Edits.Initialize (V.Title_Edit, "", Acc);
                           Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
                           pragma Unreferenced (Acc);
                        end;
                        UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
                     when CMD_EXPORT => Set_Notice (V, "Exported .ics calendar."); Action := Action_Export_ICS;
                     when CMD_CLOSE  => Action := Action_Close;
                     when CMD_TODAY  => M.Go_Today (V.Model);
                     when CMD_MONTH  => M.Set_Mode (V.Model, M.Mode_Month);
                     when CMD_WEEK   => M.Set_Mode (V.Model, M.Mode_Week);
                     when CMD_AGENDA => M.Set_Mode (V.Model, M.Mode_Agenda);
                     when others     => null;
                  end case;
                  Consumed := True;
                  Changed := True;
                  return;
               end if;
            end;
         end if;

         if not V.Add_Modal and then
           (Combo.Is_Open (V.Holiday_Combo) or else Combo.Is_Combo_Control (ID_HOLIDAY_COMBO, Target))
         then
            declare
               Def   : constant Combo.Model := Build_Holiday_Combo_Model;
               C_Chg : Boolean := False;
               C_Hnd : Boolean := False;
            begin
               Combo.Handle_Pointer
                 (V.Holiday_Combo, Def, Map, ID_HOLIDAY_COMBO, Target, Action_P, C_Chg, C_Hnd);
               if C_Chg and then Combo.Selection (V.Holiday_Combo) in 1 .. 7 then
                  declare
                     H_Chg : Boolean := False;
                  begin
                     M.Set_Holiday_Pref
                       (V.Model, M.Holiday_Pref'Val (Combo.Selection (V.Holiday_Combo) - 1), H_Chg);
                     if H_Chg then
                        Rebuild_Agenda (V);
                        Action := Action_Holiday_Changed;
                     end if;
                  end;
               end if;
               if C_Hnd then
                  Consumed := True;
                  Changed := True;
                  return;
               end if;
            end;
         end if;
      end;

      --  Month grid click & hover via CuBit.UI.Calendar_Grids.Hit_Test!
      if V.Model.Mode = M.Mode_Month then
         CG.Hit_Test (V.Grid_Layout, X, Y, Hit_D, Valid);
         if Valid then
            if Action_P = Controls.Pointer_Press then
               M.Select_Date (V.Model, Hit_D);
               UI_St.keyboardItem := State.Widget_ID (ID_GRID_SURF);
               Changed := True;
               Consumed := True;
            elsif not V.Has_Hover or else V.Hovered_Date /= Hit_D then
               V.Has_Hover := True;
               V.Hovered_Date := Hit_D;
               Changed := True;
            end if;
         elsif V.Has_Hover and then Action_P = Controls.Pointer_Move then
            V.Has_Hover := False;
            Changed := True;
         end if;
      elsif V.Model.Mode = M.Mode_Week and then Action_P = Controls.Pointer_Press
        and then Point_In (V.Week_Rect, X, Y)
      then
         declare
            Col : constant CG.Weekday :=
              CG.Weekday'Min (6, ((X - V.Week_Rect.x) * 7) / V.Week_Rect.w);
         begin
            M.Select_Date (V.Model, CG.Add_Days (V.Week_Start, Col));
            Changed := True;
            Consumed := True;
         end;
      elsif V.Model.Mode = M.Mode_Agenda and then Point_In (V.Agenda_Rows_R, X, Y) then
         declare
            Row_Hit : constant Natural := 1 + (Y - V.Agenda_Rows_R.y) / ROW_HEIGHT;
         begin
            if Row_Hit in 1 .. V.Agenda_Count then
               if Action_P = Controls.Pointer_Press then
                  V.Agenda_Sel := Row_Hit;
                  M.Select_Date (V.Model, V.Agenda_Items (Row_Hit).Date);
                  Changed := True;
                  Consumed := True;
               elsif Row_Hit /= V.Agenda_Hover then
                  V.Agenda_Hover := Row_Hit;
                  Changed := True;
               end if;
            end if;
         end;
      end if;

      --  Schedule sidebar event click selection.
      if Action_P = Controls.Pointer_Press and then Point_In (V.Schedule_Rect, X, Y) then
         declare
            Idx : constant Natural := 1 + (Y - V.Schedule_Rect.y) / 46;
         begin
            if Idx in 1 .. V.Day_Ev_Count then
               V.Model.Selected_Ev_Id := V.Model.Events (V.Day_Ev_Slots (Idx)).Id;
               Changed := True;
               Consumed := True;
            end if;
         end;
      end if;
   end Handle_Pointer;
end Calendar_View;
