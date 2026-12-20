------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Clock_View using strictly standard 3D-beveled CuBit.UI
--  widgets (Tab_Panel, Panel, Group_Box, Split_Pane, Tables, Level_Meter,
--  Segmented_Control, Combo_Boxes, Checkbox, Button + Keycaps, Badge,
--  Key_Value, Status_Lines, Message_Dialogs, Layout.Stacks).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Civil_Time;
with CuBit.UI.Icons;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Time_Zones;

package body Clock_View is
   package Keys    renames CuBit.Keys;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   use type Keys.Key, Controls.Pointer_Action, Dialogs.Answer,
            M.Tab_Kind, M.Sync_Quality, M.Timer_State, M.Event_Kind, M.Repeat_Kind;

   --  Disjoint Control_ID ranges.
   ID_FMT_FIRST       : constant Controls.Control_ID := 10; -- 10..11 (12h / 24h)
   ID_TAB_FIRST       : constant Controls.Control_ID := 20; -- 20..23 (4 tabs)
   ID_WORLD_SPLIT     : constant Controls.Control_ID := 30;
   ID_WORLD_ADD       : constant Controls.Control_ID := 31;
   ID_WORLD_REMOVE    : constant Controls.Control_ID := 32;
   ID_WORLD_COPY      : constant Controls.Control_ID := 33;
   ID_TIMER_SPLIT     : constant Controls.Control_ID := 40;
   ID_TIMER_P1M       : constant Controls.Control_ID := 41;
   ID_TIMER_P5M       : constant Controls.Control_ID := 42;
   ID_TIMER_P10M      : constant Controls.Control_ID := 43;
   ID_TIMER_P25M      : constant Controls.Control_ID := 44;
   ID_TIMER_TOGGLE    : constant Controls.Control_ID := 45;
   ID_TIMER_RESET     : constant Controls.Control_ID := 46;
   ID_TIMER_DELETE    : constant Controls.Control_ID := 47;
   ID_TIMER_TOGGLE_2  : constant Controls.Control_ID := 48;
   ID_TIMER_RESET_2   : constant Controls.Control_ID := 49;
   ID_SW_TOGGLE       : constant Controls.Control_ID := 60;
   ID_SW_LAP          : constant Controls.Control_ID := 61;
   ID_SW_RESET        : constant Controls.Control_ID := 62;
   ID_SW_COPY         : constant Controls.Control_ID := 63;
   ID_ALARM_SPLIT     : constant Controls.Control_ID := 70;
   ID_ALARM_ADD       : constant Controls.Control_ID := 71;
   ID_ALARM_TOGGLE    : constant Controls.Control_ID := 72;
   ID_ALARM_DELETE    : constant Controls.Control_ID := 73;
   ID_ALARM_HR_MINUS  : constant Controls.Control_ID := 74;
   ID_ALARM_HR_PLUS   : constant Controls.Control_ID := 75;
   ID_ALARM_MIN_MINUS : constant Controls.Control_ID := 76;
   ID_ALARM_MIN_PLUS  : constant Controls.Control_ID := 77;
   ID_ALARM_ENABLED   : constant Controls.Control_ID := 78;
   ID_TABLE_SURFACE   : constant Controls.Control_ID := 85;
   ID_COL_BASE        : constant Tables.Column_ID_Base := 100; -- 100..115
   ID_CITY_COMBO      : constant Combo.ID_Base := 200;         -- 200..266
   ID_REPEAT_COMBO    : constant Combo.ID_Base := 300;         -- 300..366
   ID_MENU_BASE       : constant Menus.ID_Base := 500;         -- 500..572

   MENU_HEIGHT        : constant Positive := 24;
   CMD_COPY_TIME      : constant Natural := 1;
   CMD_TOGGLE_24H     : constant Natural := 2;
   CMD_CLOSE          : constant Natural := 3;
   CMD_TAB_WORLD      : constant Natural := 10;
   CMD_TAB_TIMERS     : constant Natural := 11;
   CMD_TAB_STOPWATCH  : constant Natural := 12;
   CMD_TAB_ALARMS     : constant Natural := 13;

   M_CLOCK_TXT        : aliased constant String := "Clock";
   M_VIEW_TXT         : aliased constant String := "View";
   MI_COPY_TXT        : aliased constant String := "Copy Current Time";
   MI_24H_TXT         : aliased constant String := "24-Hour Time";
   MI_CLOSE_TXT       : aliased constant String := "Close";
   CHORD_CLOSE        : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);

   --  Static labels.
   FMT_12H : aliased constant String := "12h";
   FMT_24H : aliased constant String := "24h";
   FMT_LABELS : constant Widgets.Tab_Title_List (1 .. 2) := [FMT_12H'Access, FMT_24H'Access];

   TAB_WORLD_TXT : aliased constant String := "World Clock";
   TAB_TIMER_TXT : aliased constant String := "Timers";
   TAB_SW_TXT    : aliased constant String := "Stopwatch";
   TAB_ALARM_TXT : aliased constant String := "Alarms";
   TAB_LABELS : constant Widgets.Tab_Title_List (1 .. 4) :=
     [TAB_WORLD_TXT'Access, TAB_TIMER_TXT'Access, TAB_SW_TXT'Access, TAB_ALARM_TXT'Access];

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_CLOCK_TXT'Access, Mnemonic => 'C');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 7;
      Mdl.Items (1) := (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => Keys."+" (Keys.Ctrl, Keys.C), Mnemonic => 'C', Command => CMD_COPY_TIME, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_24H_TXT'Access, Mnemonic => '2', Command => CMD_TOGGLE_24H, Checked => V.Model.Use_24h, Separator => True, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) := (Parent => 2, Caption => TAB_WORLD_TXT'Access, Hint => Keys."+" (Keys.Digit_1), Mnemonic => 'W', Command => CMD_TAB_WORLD, Checked => V.Model.Active_Tab = M.Tab_World, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => TAB_TIMER_TXT'Access, Hint => Keys."+" (Keys.Digit_2), Mnemonic => 'T', Command => CMD_TAB_TIMERS, Checked => V.Model.Active_Tab = M.Tab_Timers, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => TAB_SW_TXT'Access, Hint => Keys."+" (Keys.Digit_3), Mnemonic => 'S', Command => CMD_TAB_STOPWATCH, Checked => V.Model.Active_Tab = M.Tab_Stopwatch, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => TAB_ALARM_TXT'Access, Hint => Keys."+" (Keys.Digit_4), Mnemonic => 'A', Command => CMD_TAB_ALARMS, Checked => V.Model.Active_Tab = M.Tab_Alarms, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Dispatch_Menu_Command
     (V      : in out View_State;
      Cmd    : Natural;
      Action : out Host_Action)
   is
   begin
      Action := Action_None;
      case Cmd is
         when CMD_COPY_TIME     => Action := Action_Copy_Summary;
         when CMD_TOGGLE_24H    => V.Model.Use_24h := not V.Model.Use_24h; Action := Action_Save_Prefs;
         when CMD_CLOSE         => Action := Action_Close;
         when CMD_TAB_WORLD     => V.Model.Active_Tab := M.Tab_World;
         when CMD_TAB_TIMERS    => V.Model.Active_Tab := M.Tab_Timers;
         when CMD_TAB_STOPWATCH => V.Model.Active_Tab := M.Tab_Stopwatch;
         when CMD_TAB_ALARMS    => V.Model.Active_Tab := M.Tab_Alarms;
         when others            => null;
      end case;
   end Dispatch_Menu_Command;

   --  Curated world cities catalog for Add City combo box.
   type City_Catalog_Entry is record
      Caption : Combo.Text;
      IANA    : Combo.Text;
      Short   : Combo.Text;
   end record;

   C_LA_CAP : aliased constant String := "Los Angeles (UTC-8)";
   C_LA_Z   : aliased constant String := "America/Los_Angeles";
   C_LA_S   : aliased constant String := "Los Angeles";
   C_CHI_CAP : aliased constant String := "Chicago (UTC-6)";
   C_CHI_Z   : aliased constant String := "America/Chicago";
   C_CHI_S   : aliased constant String := "Chicago";
   C_NYC_CAP : aliased constant String := "New York (UTC-5)";
   C_NYC_Z   : aliased constant String := "America/New_York";
   C_NYC_S   : aliased constant String := "New York";
   C_LON_CAP : aliased constant String := "London (UTC+0)";
   C_LON_Z   : aliased constant String := "Europe/London";
   C_LON_S   : aliased constant String := "London";
   C_PAR_CAP : aliased constant String := "Paris (UTC+1)";
   C_PAR_Z   : aliased constant String := "Europe/Paris";
   C_PAR_S   : aliased constant String := "Paris";
   C_BER_CAP : aliased constant String := "Berlin (UTC+1)";
   C_BER_Z   : aliased constant String := "Europe/Berlin";
   C_BER_S   : aliased constant String := "Berlin";
   C_SGP_CAP : aliased constant String := "Singapore (UTC+8)";
   C_SGP_Z   : aliased constant String := "Asia/Singapore";
   C_SGP_S   : aliased constant String := "Singapore";
   C_TYO_CAP : aliased constant String := "Tokyo (UTC+9)";
   C_TYO_Z   : aliased constant String := "Asia/Tokyo";
   C_TYO_S   : aliased constant String := "Tokyo";
   C_SYD_CAP : aliased constant String := "Sydney (UTC+11)";
   C_SYD_Z   : aliased constant String := "Australia/Sydney";
   C_SYD_S   : aliased constant String := "Sydney";
   C_HNL_CAP : aliased constant String := "Honolulu (UTC-10)";
   C_HNL_Z   : aliased constant String := "Pacific/Honolulu";
   C_HNL_S   : aliased constant String := "Honolulu";

   City_Catalog : constant array (1 .. 10) of City_Catalog_Entry :=
     [(C_LA_CAP'Access,  C_LA_Z'Access,  C_LA_S'Access),
      (C_CHI_CAP'Access, C_CHI_Z'Access, C_CHI_S'Access),
      (C_NYC_CAP'Access, C_NYC_Z'Access, C_NYC_S'Access),
      (C_LON_CAP'Access, C_LON_Z'Access, C_LON_S'Access),
      (C_PAR_CAP'Access, C_PAR_Z'Access, C_PAR_S'Access),
      (C_BER_CAP'Access, C_BER_Z'Access, C_BER_S'Access),
      (C_SGP_CAP'Access, C_SGP_Z'Access, C_SGP_S'Access),
      (C_TYO_CAP'Access, C_TYO_Z'Access, C_TYO_S'Access),
      (C_SYD_CAP'Access, C_SYD_Z'Access, C_SYD_S'Access),
      (C_HNL_CAP'Access, C_HNL_Z'Access, C_HNL_S'Access)];

   REP_ONCE_TXT : aliased constant String := "Once";
   REP_DAY_TXT  : aliased constant String := "Daily";
   REP_WKD_TXT  : aliased constant String := "Weekdays";
   REP_WKE_TXT  : aliased constant String := "Weekends";

   CHORD_SPACE : constant Keys.Chord := Keys."+" (Keys.Space);
   CHORD_RESET : constant Keys.Chord := Keys."+" (Keys.R);
   CHORD_LAP   : constant Keys.Chord := Keys."+" (Keys.L);
   CHORD_DEL   : constant Keys.Chord := Keys."+" (Keys.Delete);
   CHORD_COPY  : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.C);
   CHORD_NEW   : constant Keys.Chord := Keys."+" (Keys.N);

   ROW_HEIGHT     : constant Positive := Metrics.Default_Row_Height;
   HEADER_HEIGHT  : constant Positive := Metrics.Header_Height;
   CONTROL_HEIGHT : constant Positive := Metrics.Default_Button_Height;
   STATUS_HEIGHT  : constant Positive := Metrics.Header_Height;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   function City_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := City_Catalog'Length;
      for I in City_Catalog'Range loop
         Def.Choices (I) := (Caption => City_Catalog (I).Caption, Enabled => True);
      end loop;
      return Def;
   end City_Combo_Model;

   function Repeat_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 4;
      Def.Choices (1) := (Caption => REP_ONCE_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => REP_DAY_TXT'Access, Enabled => True);
      Def.Choices (3) := (Caption => REP_WKD_TXT'Access, Enabled => True);
      Def.Choices (4) := (Caption => REP_WKE_TXT'Access, Enabled => True);
      return Def;
   end Repeat_Combo_Model;

   procedure Init_Tables (V : in out View_State) is
   begin
      --  World Clock: City | Local Time | Date | Offset | Diff
      V.World_Columns.Count := 5;
      V.World_Columns.Flexible := 1;
      V.World_Columns.Cell_Padding := 6;
      V.World_Columns.Width (1 .. 5) := [170, 110, 86, 82, 70];
      V.World_Columns.Minimum (1 .. 5) := [100, 86, 68, 64, 54];

      --  Timers: Name | Remaining | Duration | State | Progress
      V.Timer_Columns.Count := 5;
      V.Timer_Columns.Flexible := 1;
      V.Timer_Columns.Cell_Padding := 6;
      V.Timer_Columns.Width (1 .. 5) := [196, 88, 84, 78, 76];
      V.Timer_Columns.Minimum (1 .. 5) := [110, 72, 72, 64, 64];

      --  Stopwatch Laps: Lap # | Split | Total | Note
      V.Lap_Columns.Count := 4;
      V.Lap_Columns.Flexible := 4;
      V.Lap_Columns.Cell_Padding := 6;
      V.Lap_Columns.Width (1 .. 4) := [76, 130, 130, 160];
      V.Lap_Columns.Minimum (1 .. 4) := [56, 100, 100, 90];

      --  Alarms: Time | Label | Repeat | Status
      V.Alarm_Columns.Count := 4;
      V.Alarm_Columns.Flexible := 2;
      V.Alarm_Columns.Cell_Padding := 6;
      V.Alarm_Columns.Width (1 .. 4) := [96, 190, 96, 86];
      V.Alarm_Columns.Minimum (1 .. 4) := [78, 100, 76, 68];
   end Init_Tables;

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False) is
      C_Def : constant Combo.Model := City_Combo_Model;
      R_Def : constant Combo.Model := Repeat_Combo_Model;
   begin
      M.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.World_Split := 620;
      V.Timer_Split := 620;
      V.Alarm_Split := 620;
      V.Splits_Sized := False;
      V.Table_Rows_Rect := (others => 0);
      V.Hovered_Row := 0;
      V.Pointer_X := 0;
      V.Pointer_Y := 0;
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := 0;
      V.Last_Bounds := (others => 0);

      Init_Tables (V);
      Combo.Set_Selection (V.City_Combo, C_Def, 5);   -- Paris default suggestion
      Combo.Set_Selection (V.Repeat_Combo, R_Def, 2); -- Daily
   end Initialize;

   procedure Set_Notice (V : in out View_State; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, V.Notice_Buf'Length);
   begin
      V.Notice_Len := N;
      V.Notice_Buf := [others => ' '];
      if N > 0 then
         V.Notice_Buf (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Notice;

   procedure Clear_Notice (V : in out View_State) is
   begin
      V.Notice_Len := 0;
   end Clear_Notice;

   procedure Notify_Event (V : in out View_State; Event : M.Triggered_Event) is
   begin
      if Event.Kind = M.Event_Timer_Done then
         Dialogs.Open
           (V.Alert, Dialogs.Alert,
            "Timer Finished",
            "Timer '" & M.Event_Label (Event) & "' has reached 00:00.");
         Set_Notice (V, "Timer finished: " & M.Event_Label (Event));
      elsif Event.Kind = M.Event_Alarm_Fired then
         Dialogs.Open
           (V.Alert, Dialogs.Alert,
            "Alarm Triggered",
            "Alarm '" & M.Event_Label (Event) & "' is ringing now.");
         Set_Notice (V, "Alarm triggered: " & M.Event_Label (Event));
      end if;
      if Dialogs.Is_Open (V.Alert) and then V.Last_Bounds.w > 0 and then V.Last_Bounds.h > 0 then
         Dialogs.Layout (V.Alert, V.Last_Bounds);
      end if;
   end Notify_Event;

   procedure Render
     (V       : in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Action  : out Host_Action)
   is
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Outer_Box   : constant Stacks.Box := Stacks.To_Box (Body_Bounds);
      Inner_Box   : constant Stacks.Box := Stacks.Inset (Outer_Box, Widgets.DEFAULT_PADDING, Widgets.DEFAULT_PADDING);
      Root_V      : Stacks.VStack := Stacks.Make_VStack (Inner_Box, Gap => Metrics.Space_M);
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Banner_Box  : Stacks.Box;
      Tabs_Box    : Stacks.Box;
      Tab_Page    : UI.Rect;
      Status_Rect : UI.Rect;
      Split_Dam   : constant UI.Rect := Bounds;

      City_Def    : constant Combo.Model := City_Combo_Model;
      Repeat_Def  : constant Combo.Model := Repeat_Combo_Model;
      City_Rect   : UI.Rect := (others => 0);
      Repeat_Rect : UI.Rect := (others => 0);
      Show_City   : Boolean := False;
      Show_Repeat : Boolean := False;
   begin
      Action := Action_None;
      V.Last_Bounds := Bounds;
      V.Table_Rows_Rect := (others => 0);

      UI.Fill_Rect (C, Bounds, Colors.panel);
      if Bounds.w < 200 or else Bounds.h < 160 then
         return;
      end if;

      Status_Rect :=
        (x => Bounds.x,
         y => Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT),
         w => Bounds.w,
         h => Natural'Min (STATUS_HEIGHT, Bounds.h));
      if Root_V.Bottom_Y > STATUS_HEIGHT + Widgets.DEFAULT_PADDING then
         Root_V.Bottom_Y := Bounds.y + UI.Sub_Clamp (Bounds.h, STATUS_HEIGHT + Widgets.DEFAULT_PADDING);
      end if;

      -------------------------------------------------------------------------
      --  1. Top Clock Hero Banner (Heading_Size digital clock + Trust Badge + 12h/24h)
      -------------------------------------------------------------------------
      Stacks.Take_Top (Root_V, 76, Banner_Box);
      declare
         B_Inner    : UI.Rect;
         B_H        : Stacks.HStack;
         Right_Box  : Stacks.Box;
         Left_Box   : Stacks.Box;
         DT         : constant Civil_Time.Date_Time := M.Local_Date_Time (V.Model.Local_Zone, V.Model.Now_UTC);
         Off        : constant Integer_32 := M.Zone_Offset_Seconds (V.Model.Local_Zone, V.Model.Now_UTC);
         Time_Str   : constant String := M.Format_Time (DT, V.Model.Use_24h, With_Seconds => True);
         Sub_Str    : constant String :=
           M.Format_Date_Full (DT) & "  |  " &
           (if V.Model.City_Total >= 1
            then V.Model.Cities (1).Label (1 .. V.Model.Cities (1).Label_Len)
            else Time_Zones.Name (V.Model.Local_Zone))
           & " (" & M.Format_UTC_Offset (Off) & ")";
         Qual_Str   : constant String := M.Quality_Label (V.Model.Quality);
         Qual_Dot   : constant UI.Color :=
           (if V.Model.Quality = M.Quality_NTS_Verified then Colors.good
            elsif V.Model.Quality = M.Quality_Unknown then Colors.danger
            else Colors.muted);
         Run_N      : constant M.Timer_Count := M.Running_Timer_Count (V.Model);
         Run_Str    : constant String :=
           (if Run_N = 1 then "1 timer running"
            elsif Run_N > 1 then M.Format_Unsigned (Unsigned_64 (Run_N)) & " timers running"
            else "");
         Fmt_Idx    : Natural := (if V.Model.Use_24h then 1 else 0);
         Fmt_Chg    : Boolean := False;
      begin
         Widgets.Panel (C, Stacks.To_Rect (Banner_Box), Colors, B_Inner, Widgets.DEFAULT_PADDING);
         B_H := Stacks.Make_HStack (Stacks.To_Box (B_Inner), Gap => Metrics.Space_M);

         --  Right column: interactive 12h / 24h toggle on top, clearly separated
         --  from quiet non-clickable metadata (status dots + muted text) below.
         Stacks.Take_Right (B_H, 300, Right_Box);
         declare
            R_V    : Stacks.VStack := Stacks.Make_VStack (Right_Box, Gap => Metrics.Space_S);
            Top_R  : Stacks.Box;
            Bot_R  : Stacks.Box;
            Top_H  : Stacks.HStack;
            Seg_B  : Stacks.Box;
            Bot_H  : Stacks.HStack;
            Meta_B : Stacks.Box;
            Q_W    : constant Natural := Widgets.Metadata_Width (Qual_Str, with_dot => True);
         begin
            Stacks.Take_Top (R_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Top_R);
            Top_H := Stacks.Make_HStack (Top_R, Gap => Metrics.Space_S);
            Stacks.Take_Right (Top_H, 92, Seg_B);
            Widgets.Segmented_Control
              (C, UI_St, Map, ID_FMT_FIRST, Stacks.To_Rect (Seg_B), Split_Dam, Colors,
               FMT_LABELS, Fmt_Idx, Fmt_Chg);
            if Fmt_Chg then
               V.Model.Use_24h := (Fmt_Idx = 1);
               Action := Action_Save_Prefs;
            end if;

            Stacks.Take_Top (R_V, Stacks.Layout_Coord (UI.UI_Text_Height + 4), Bot_R);
            Bot_H := Stacks.Make_HStack (Bot_R, Gap => Metrics.Space_M);
            if Run_Str'Length > 0 then
               declare
                  Run_W : constant Natural := Widgets.Metadata_Width (Run_Str, with_dot => True);
               begin
                  Stacks.Take_Right (Bot_H, Stacks.Layout_Coord (Run_W), Meta_B);
                  Widgets.Metadata_Item
                    (C, Stacks.To_Rect (Meta_B), Colors, Run_Str,
                     dot_color => Colors.good, with_dot => True, muted => False);
               end;
            end if;
            Stacks.Take_Right (Bot_H, Stacks.Layout_Coord (Q_W), Meta_B);
            Widgets.Metadata_Item
              (C, Stacks.To_Rect (Meta_B), Colors, Qual_Str,
               dot_color => Qual_Dot, with_dot => True, muted => True);
         end;

         --  Left hero clock readout using CuBit.UI Heading_Size (2x em!).
         Left_Box := Stacks.Remaining_H (B_H);
         declare
            L_Rect : constant UI.Rect := Stacks.To_Rect (Left_Box);
            Big_H  : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
         begin
            UI.Draw_Styled_Text_Transparent
              (C, L_Rect.x + 2, L_Rect.y, Time_Str, Colors.text, UI.Emphasis_Face, UI.Heading_Size);
            Widgets.Label
              (C, (x => L_Rect.x + 2, y => L_Rect.y + Big_H + 2,
                   w => (if L_Rect.w > 4 then L_Rect.w - 4 else 0),
                   h => UI.UI_Text_Height + 2),
               Colors, Sub_Str, muted => True);
         end;
      end;

      -------------------------------------------------------------------------
      --  2. Main 4-Tab Panel (World Clock | Timers | Stopwatch | Alarms)
      -------------------------------------------------------------------------
      Tabs_Box := Stacks.Remaining_V (Root_V);
      declare
         Tab_Idx : Natural := M.Tab_Kind'Pos (V.Model.Active_Tab) + 1;
         Tab_Chg : Boolean := False;
      begin
         Widgets.Tab_Panel
           (C, UI_St, Map, ID_TAB_FIRST, Stacks.To_Rect (Tabs_Box), Split_Dam, Colors,
            TAB_LABELS, Tab_Idx, Tab_Page, Tab_Chg);
         if Tab_Chg and then Tab_Idx in 1 .. TAB_LABELS'Length then
            V.Model.Active_Tab := M.Tab_Kind'Val (Tab_Idx - 1);
            V.Hovered_Row := 0;
            Clear_Notice (V);
         end if;
      end;

      if not V.Splits_Sized and then Tab_Page.w > 400 then
         declare
            S_Pos : constant Natural := (Tab_Page.w * 64) / 100;
         begin
            V.World_Split := S_Pos;
            V.Timer_Split := S_Pos;
            V.Alarm_Split := S_Pos;
            V.Splits_Sized := True;
         end;
      end if;

      declare
         Page_Inner : constant Stacks.Box :=
           Stacks.Inset (Stacks.To_Box (Tab_Page), Widgets.DEFAULT_PADDING, Widgets.DEFAULT_PADDING);
         Page_Rect  : constant UI.Rect := Stacks.To_Rect (Page_Inner);
      begin
         case V.Model.Active_Tab is
            -------------------------------------------------------------------
            --  TAB 1: WORLD CLOCK
            -------------------------------------------------------------------
            when M.Tab_World =>
               declare
                  Left_P, Right_P : UI.Rect;
                  Local_Off       : constant Integer_32 :=
                    M.Zone_Offset_Seconds (V.Model.Local_Zone, V.Model.Now_UTC);
               begin
                  Widgets.Split_Pane
                    (C, UI_St, Map, ID_WORLD_SPLIT, Page_Rect, Split_Dam, Colors,
                     vertical => True, position => V.World_Split,
                     first => Left_P, second => Right_P, minFirst => 340, minSecond => 240);

                  --  Left: Add City bar + 5-column World Clock Table.
                  declare
                     L_V    : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Left_P), Gap => Metrics.Space_S);
                     Bar_B  : Stacks.Box;
                     Tbl_B  : Stacks.Box;
                     Bar_H  : Stacks.HStack;
                     Slot   : Stacks.Box;
                     Btn_R  : UI.Widget_Result;
                     Add_W  : constant Natural := Widgets.Button_Width ("     Add City");
                     Rem_W  : constant Natural := Widgets.Button_Width ("Remove", CHORD_DEL);
                  begin
                     Stacks.Take_Top (L_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Bar_B);
                     Bar_H := Stacks.Make_HStack (Bar_B, Gap => Metrics.Space_S);

                     Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Rem_W), Slot);
                     if V.Model.City_Total > 1 and then V.Model.Selected_City in 1 .. V.Model.City_Total then
                        Widgets.Button (C, UI_St, Map, ID_WORLD_REMOVE, Stacks.To_Rect (Slot),
                                        Split_Dam, Colors, "Remove", Btn_R, hint => CHORD_DEL);
                        if Btn_R.activated then
                           M.Remove_City (V.Model, V.Model.Selected_City);
                        end if;
                     else
                        Widgets.Disabled_Button (C, Stacks.To_Rect (Slot), Colors, "Remove");
                     end if;

                     Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Add_W), Slot);
                     declare
                        AR : constant UI.Rect := Stacks.To_Rect (Slot);
                     begin
                        Widgets.Button (C, UI_St, Map, ID_WORLD_ADD, AR,
                                        Split_Dam, Colors, "     Add City", Btn_R);
                        CuBit.UI.Icons.Draw
                          (C, AR.x + 6, AR.y + (if AR.h > 16 then (AR.h - 16) / 2 else 0), CuBit.UI.Icons.Add);
                     end;
                     if Btn_R.activated then
                        declare
                           Sel   : constant Natural := Combo.Selection (V.City_Combo);
                           Added : Boolean := False;
                        begin
                           if Sel in City_Catalog'Range then
                              M.Add_City_By_Name
                                (V.Model, City_Catalog (Sel).IANA.all, City_Catalog (Sel).Short.all, Added);
                              Set_Notice (V, (if Added then "Added " & City_Catalog (Sel).Short.all
                                              else City_Catalog (Sel).Short.all & " already listed."));
                           end if;
                        end;
                     end if;

                     Slot := Stacks.Remaining_H (Bar_H);
                     City_Rect := Stacks.To_Rect (Slot);
                     Show_City := True;

                     Tbl_B := Stacks.Remaining_V (L_V);
                     declare
                        TF     : constant UI.Rect := Stacks.To_Rect (Tbl_B);
                        In_T   : constant UI.Rect := (TF.x + 1, TF.y + 1,
                                                      (if TF.w > 2 then TF.w - 2 else 0),
                                                      (if TF.h > 2 then TF.h - 2 else 0));
                        H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
                        R_Area : constant UI.Rect := (In_T.x, In_T.y + H_Rect.h, In_T.w,
                                                      (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
                        Right_F : constant Tables.Column_Flags :=
                          [1 => False, 2 => True, 3 => False, 4 => True, 5 => True, others => False];
                        function Title (Col : Tables.Column_Index) return String is
                          (case Col is
                             when 1 => "City / Zone", when 2 => "Local Time", when 3 => "Date",
                             when 4 => "Offset", when others => "Diff");
                        procedure Draw_H is new Tables.Columns_Header (Title);
                     begin
                        V.Table_Rows_Rect := R_Area;
                        UI.Fill_Rect (C, TF, Colors.field);
                        UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
                        Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);
                        Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Split_Dam, Colors,
                                V.World_Columns, Right_Aligned => Right_F);
                        for I in 1 .. V.Model.City_Total loop
                           exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
                           declare
                              City : M.World_City renames V.Model.Cities (I);
                              CDT  : constant Civil_Time.Date_Time := M.Local_Date_Time (City.Zone, V.Model.Now_UTC);
                              COff : constant Integer_32 := M.Zone_Offset_Seconds (City.Zone, V.Model.Now_UTC);
                              RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
                              Sel  : constant Boolean := (I = V.Model.Selected_City);
                              function Cell (Col : Tables.Column_Index) return String is
                                (case Col is
                                   when 1 => M.City_Label (City),
                                   when 2 => M.Format_Time (CDT, V.Model.Use_24h, With_Seconds => False),
                                   when 3 => M.Format_Date_Short (CDT),
                                   when 4 => M.Format_UTC_Offset (COff),
                                   when others => M.Format_Hour_Diff (COff, Local_Off));
                              function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                                (if Sel then Default elsif Col in 4 | 5 then Colors.muted else Default);
                              procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
                           begin
                              Draw_R (C, RBox, Colors, V.World_Columns, Sel, I = V.Hovered_Row, Right_Aligned => Right_F);
                           end;
                        end loop;
                     end;
                  end;

                  --  Right: Selected Zone Details Group Box.
                  declare
                     G_In : UI.Rect;
                     G_V  : Stacks.VStack;
                     RowB : Stacks.Box;
                     RowH : constant Stacks.Layout_Coord := Stacks.Layout_Coord (UI.UI_Text_Height + 6);
                  begin
                     Widgets.Group_Box (C, Right_P, Colors, "Zone Details", G_In, Widgets.DEFAULT_PADDING);
                     G_V := Stacks.Make_VStack (Stacks.To_Box (G_In), Gap => Metrics.Space_S);
                     if V.Model.Selected_City in 1 .. V.Model.City_Total then
                        declare
                           City : M.World_City renames V.Model.Cities (V.Model.Selected_City);
                           CDT  : constant Civil_Time.Date_Time := M.Local_Date_Time (City.Zone, V.Model.Now_UTC);
                           COff : constant Integer_32 := M.Zone_Offset_Seconds (City.Zone, V.Model.Now_UTC);
                           Well : Stacks.Box;
                           Well_R : UI.Rect;
                           Big_T  : constant String := M.Format_Time (CDT, V.Model.Use_24h, With_Seconds => True);
                           Btn_R  : UI.Widget_Result;
                        begin
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Label (C, Stacks.To_Rect (RowB), Colors, M.City_Label (City));

                           Stacks.Take_Top (G_V, 54, Well);
                           Well_R := Stacks.To_Rect (Well);
                           UI.Fill_Rect (C, Well_R, Colors.field);
                           UI.Stroke_Rect (C, Well_R, Colors.shadow, Colors.highlight);
                           UI.Draw_Styled_Text_Transparent
                             (C, Well_R.x + 12,
                              Well_R.y + (Well_R.h - UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size)) / 2,
                              Big_T, Colors.text, UI.Emphasis_Face, UI.Heading_Size);

                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "IANA Zone", Time_Zones.Name (City.Zone));
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "Date",
                                              M.Format_Date_Short (CDT) & ", " &
                                              M.Format_Unsigned (Unsigned_64 (CDT.Year)));
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "UTC Offset", M.Format_UTC_Offset (COff));
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "Relative", M.Format_Hour_Diff (COff, Local_Off));
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "Clock Sync", M.Quality_Label (V.Model.Quality));

                           if G_In.h >= CONTROL_HEIGHT then
                              declare
                                 CW : constant Natural := Widgets.Button_Width ("Copy Time", CHORD_COPY);
                                 BR : constant UI.Rect := (G_In.x, G_In.y + G_In.h - CONTROL_HEIGHT, CW, CONTROL_HEIGHT);
                              begin
                                 Widgets.Button (C, UI_St, Map, ID_WORLD_COPY, BR, Split_Dam, Colors,
                                                 "Copy Time", Btn_R, hint => CHORD_COPY);
                                 if Btn_R.activated then
                                    Action := Action_Copy_Summary;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                  end;
               end;

            -------------------------------------------------------------------
            --  TAB 2: TIMERS (matches approved mockup!)
            -------------------------------------------------------------------
            when M.Tab_Timers =>
               declare
                  Left_P, Right_P : UI.Rect;
               begin
                  Widgets.Split_Pane
                    (C, UI_St, Map, ID_TIMER_SPLIT, Page_Rect, Split_Dam, Colors,
                     vertical => True, position => V.Timer_Split,
                     first => Left_P, second => Right_P, minFirst => 380, minSecond => 250);

                  --  Left: Quick presets + Start/Pause/Reset toolbar + 5-column Timers table.
                  declare
                     L_V   : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Left_P), Gap => Metrics.Space_S);
                     Bar_B : Stacks.Box;
                     Tbl_B : Stacks.Box;
                     Bar_H : Stacks.HStack;
                     Slot  : Stacks.Box;
                     Btn_R : UI.Widget_Result;
                     Idx   : M.Timer_Count;
                  begin
                     Stacks.Take_Top (L_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Bar_B);
                     Bar_H := Stacks.Make_HStack (Bar_B, Gap => Metrics.Space_XS);

                     Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("+1m")), Slot);
                     Widgets.Button (C, UI_St, Map, ID_TIMER_P1M, Stacks.To_Rect (Slot), Split_Dam, Colors, "+1m", Btn_R);
                     if Btn_R.activated then M.Add_Timer (V.Model, "1 Min Timer", 60_000, True, Idx); end if;

                     Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("+5m")), Slot);
                     Widgets.Button (C, UI_St, Map, ID_TIMER_P5M, Stacks.To_Rect (Slot), Split_Dam, Colors, "+5m", Btn_R);
                     if Btn_R.activated then M.Add_Timer (V.Model, "5 Min Break", 5 * 60_000, True, Idx); end if;

                     Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("+10m")), Slot);
                     Widgets.Button (C, UI_St, Map, ID_TIMER_P10M, Stacks.To_Rect (Slot), Split_Dam, Colors, "+10m", Btn_R);
                     if Btn_R.activated then M.Add_Timer (V.Model, "10 Min Timer", 10 * 60_000, True, Idx); end if;

                     Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("+25m Pomodoro")), Slot);
                     Widgets.Button (C, UI_St, Map, ID_TIMER_P25M, Stacks.To_Rect (Slot), Split_Dam, Colors, "+25m Pomodoro", Btn_R);
                     if Btn_R.activated then M.Add_Timer (V.Model, "Deep Work (Pomodoro)", 25 * 60_000, True, Idx); end if;

                     Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("Reset", CHORD_RESET)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_TIMER_RESET, Stacks.To_Rect (Slot), Split_Dam, Colors,
                                     "Reset", Btn_R, hint => CHORD_RESET);
                     if Btn_R.activated then M.Reset_Timer (V.Model, V.Model.Selected_Timer); end if;

                     Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("Start / Pause", CHORD_SPACE)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_TIMER_TOGGLE, Stacks.To_Rect (Slot), Split_Dam, Colors,
                                     "Start / Pause", Btn_R, hint => CHORD_SPACE);
                     if Btn_R.activated then M.Toggle_Timer (V.Model, V.Model.Selected_Timer); end if;

                     Tbl_B := Stacks.Remaining_V (L_V);
                     declare
                        TF     : constant UI.Rect := Stacks.To_Rect (Tbl_B);
                        In_T   : constant UI.Rect := (TF.x + 1, TF.y + 1,
                                                      (if TF.w > 2 then TF.w - 2 else 0),
                                                      (if TF.h > 2 then TF.h - 2 else 0));
                        H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
                        R_Area : constant UI.Rect := (In_T.x, In_T.y + H_Rect.h, In_T.w,
                                                      (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
                        Right_F : constant Tables.Column_Flags :=
                          [1 => False, 2 => True, 3 => True, 4 => False, 5 => True, others => False];
                        function Title (Col : Tables.Column_Index) return String is
                          (case Col is
                             when 1 => "Name", when 2 => "Remaining", when 3 => "Duration",
                             when 4 => "State", when others => "Progress");
                        procedure Draw_H is new Tables.Columns_Header (Title);
                     begin
                        V.Table_Rows_Rect := R_Area;
                        UI.Fill_Rect (C, TF, Colors.field);
                        UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
                        Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);
                        Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Split_Dam, Colors,
                                V.Timer_Columns, Right_Aligned => Right_F);
                        for I in 1 .. V.Model.Timer_Total loop
                           exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
                           declare
                              Tm   : M.Timer_Item renames V.Model.Timers (I);
                              Pct  : constant Natural := M.Timer_Progress_Percent (Tm);
                              RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
                              Sel  : constant Boolean := (I = V.Model.Selected_Timer);
                              function Cell (Col : Tables.Column_Index) return String is
                                (case Col is
                                   when 1 => M.Timer_Label (Tm),
                                   when 2 => M.Format_Duration_Ms (Tm.Remaining_Ms),
                                   when 3 => M.Format_Duration_Ms (Tm.Duration_Ms),
                                   when 4 => M.Timer_State_Label (Tm.State),
                                   when others => M.Format_Unsigned (Unsigned_64 (Pct)) & "%");
                              function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                                (if Sel then Default
                                 elsif Col = 4 and then Tm.State = M.Timer_Running then Colors.accent
                                 elsif Col = 4 and then Tm.State = M.Timer_Done then Colors.good
                                 elsif Col in 3 | 5 then Colors.muted
                                 else Default);
                              procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
                           begin
                              Draw_R (C, RBox, Colors, V.Timer_Columns, Sel, I = V.Hovered_Row, Right_Aligned => Right_F);
                           end;
                        end loop;
                     end;
                  end;

                  --  Right: Active Timer Group Box with Heading_Size countdown + Level_Meter + Key_Value + Actions.
                  declare
                     G_In : UI.Rect;
                     G_V  : Stacks.VStack;
                     RowB : Stacks.Box;
                     RowH : constant Stacks.Layout_Coord := Stacks.Layout_Coord (UI.UI_Text_Height + 6);
                  begin
                     Widgets.Group_Box (C, Right_P, Colors, "Active Timer", G_In, Widgets.DEFAULT_PADDING);
                     G_V := Stacks.Make_VStack (Stacks.To_Box (G_In), Gap => Metrics.Space_S);
                     if V.Model.Selected_Timer in 1 .. V.Model.Timer_Total then
                        declare
                           Tm       : M.Timer_Item renames V.Model.Timers (V.Model.Selected_Timer);
                           Pct      : constant Natural := M.Timer_Progress_Percent (Tm);
                           Elapsed  : constant Unsigned_64 :=
                             (if Tm.Duration_Ms >= Tm.Remaining_Ms then Tm.Duration_Ms - Tm.Remaining_Ms else 0);
                           Fin_UTC  : constant Integer_64 :=
                             V.Model.Now_UTC + Integer_64 ((Tm.Remaining_Ms + 999) / 1_000);
                           Fin_DT   : constant Civil_Time.Date_Time := M.Local_Date_Time (V.Model.Local_Zone, Fin_UTC);
                           St_Txt   : constant String := M.Timer_State_Label (Tm.State);
                           St_Style : constant Widgets.Badge_Style :=
                             (if Tm.State = M.Timer_Running then Widgets.Badge_Good
                              elsif Tm.State = M.Timer_Done then Widgets.Badge_Danger
                              else Widgets.Badge_Neutral);
                           Hdr_B    : Stacks.Box;
                           Hdr_H    : Stacks.HStack;
                           Bdg_B    : Stacks.Box;
                           Disp_B   : Stacks.Box;
                           Disp_H   : Stacks.HStack;
                           Well_B   : Stacks.Box;
                           Meter_B  : Stacks.Box;
                           Well_R   : UI.Rect;
                           Big_Txt  : constant String := M.Format_Duration_Ms (Tm.Remaining_Ms);
                           Big_W    : constant Natural := UI.Styled_Text_Width (Big_Txt, UI.Emphasis_Face, UI.Heading_Size);
                           Big_H    : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
                           Btn_R    : UI.Widget_Result;
                        begin
                           Stacks.Take_Top (G_V, Stacks.Layout_Coord (Metrics.Default_Badge_Height + 4), Hdr_B);
                           Hdr_H := Stacks.Make_HStack (Hdr_B, Gap => Metrics.Space_S);
                           if Tm.State = M.Timer_Done then
                              Stacks.Take_Right (Hdr_H, Stacks.Layout_Coord (Widgets.Badge_Width (St_Txt)), Bdg_B);
                              Widgets.Badge (C, Stacks.To_Rect (Bdg_B), Colors, St_Txt, St_Style);
                           else
                              Stacks.Take_Right
                                (Hdr_H,
                                 Stacks.Layout_Coord (Widgets.Metadata_Width (St_Txt, with_dot => True)),
                                 Bdg_B);
                              Widgets.Metadata_Item
                                (C, Stacks.To_Rect (Bdg_B), Colors, St_Txt,
                                 dot_color => (if Tm.State = M.Timer_Running then Colors.good else Colors.muted),
                                 with_dot => True, muted => Tm.State /= M.Timer_Running);
                           end if;
                           Bdg_B := Stacks.Remaining_H (Hdr_H);
                           Widgets.Label (C, Stacks.To_Rect (Bdg_B), Colors, M.Timer_Label (Tm));

                           --  Sunken display well + vertical Level_Meter progress gauge!
                           Stacks.Take_Top (G_V, 68, Disp_B);
                           Disp_H := Stacks.Make_HStack (Disp_B, Gap => Metrics.Space_M);
                           Stacks.Take_Right (Disp_H, 54, Meter_B);
                           Widgets.Level_Meter
                             (C, Stacks.To_Rect (Meter_B), Colors,
                              percent => Pct,
                              tier => (if Tm.State = M.Timer_Done then UI.Activity_High
                                       elsif Tm.State = M.Timer_Running then UI.Activity_Low
                                       else UI.Activity_Idle),
                              label => M.Format_Unsigned (Unsigned_64 (Pct)) & "%");

                           Well_B := Stacks.Remaining_H (Disp_H);
                           Well_R := Stacks.To_Rect (Well_B);
                           UI.Fill_Rect (C, Well_R, Colors.field);
                           UI.Stroke_Rect (C, Well_R, Colors.shadow, Colors.highlight);
                           UI.Draw_Styled_Text_Transparent
                             (C,
                              Well_R.x + (if Well_R.w > Big_W then (Well_R.w - Big_W) / 2 else 6),
                              Well_R.y + (if Well_R.h > Big_H then (Well_R.h - Big_H) / 2 else 4),
                              Big_Txt, Colors.text, UI.Emphasis_Face, UI.Heading_Size);

                           Stacks.Skip_V (G_V, Metrics.Space_S);
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "Duration", M.Format_Duration_Ms (Tm.Duration_Ms));
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "Elapsed", M.Format_Duration_Ms (Elapsed));
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value
                             (C, Stacks.To_Rect (RowB), Colors, "Finishes At",
                              (if Tm.State = M.Timer_Running then M.Format_Time (Fin_DT, V.Model.Use_24h) else "-"),
                              mutedValue => Tm.State /= M.Timer_Running);
                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Key_Value (C, Stacks.To_Rect (RowB), Colors, "Notify", "Desktop Alert");

                           if G_In.h >= CONTROL_HEIGHT then
                              declare
                                 Act_R : constant UI.Rect := (G_In.x, G_In.y + G_In.h - CONTROL_HEIGHT, G_In.w, CONTROL_HEIGHT);
                                 Act_H : Stacks.HStack := Stacks.Make_HStack (Stacks.To_Box (Act_R), Gap => Metrics.Space_XS);
                                 BB    : Stacks.Box;
                                 Tog_L : constant String := (if Tm.State = M.Timer_Running then "Pause" else "Start");
                              begin
                                 Stacks.Take_Left (Act_H, Stacks.Layout_Coord (Widgets.Button_Width (Tog_L)), BB);
                                 Widgets.Button (C, UI_St, Map, ID_TIMER_TOGGLE_2, Stacks.To_Rect (BB), Split_Dam, Colors,
                                                 Tog_L, Btn_R);
                                 if Btn_R.activated then M.Toggle_Timer (V.Model, V.Model.Selected_Timer); end if;

                                 Stacks.Take_Left (Act_H, Stacks.Layout_Coord (Widgets.Button_Width ("Reset")), BB);
                                 Widgets.Button (C, UI_St, Map, ID_TIMER_RESET_2, Stacks.To_Rect (BB), Split_Dam, Colors,
                                                 "Reset", Btn_R);
                                 if Btn_R.activated then M.Reset_Timer (V.Model, V.Model.Selected_Timer); end if;

                                 Stacks.Take_Right (Act_H, Stacks.Layout_Coord (Widgets.Button_Width ("Delete")), BB);
                                 Widgets.Button (C, UI_St, Map, ID_TIMER_DELETE, Stacks.To_Rect (BB), Split_Dam, Colors,
                                                 "Delete", Btn_R);
                                 if Btn_R.activated then M.Remove_Timer (V.Model, V.Model.Selected_Timer); end if;
                              end;
                           end if;
                        end;
                     else
                        Stacks.Take_Top (G_V, RowH, RowB);
                        Widgets.Label (C, Stacks.To_Rect (RowB), Colors, "Click a preset above to start a timer.", muted => True);
                     end if;
                  end;
               end;

            -------------------------------------------------------------------
            --  TAB 3: STOPWATCH
            -------------------------------------------------------------------
            when M.Tab_Stopwatch =>
               declare
                  SW_V    : Stacks.VStack := Stacks.Make_VStack (Page_Inner, Gap => Metrics.Space_M);
                  Top_B   : Stacks.Box;
                  Tbl_B   : Stacks.Box;
                  Top_In  : UI.Rect;
                  Top_H   : Stacks.HStack;
                  Slot    : Stacks.Box;
                  Btn_R   : UI.Widget_Result;
                  SW_Str  : constant String := M.Format_Stopwatch_Us (V.Model.Stopwatch.Elapsed_Us);
                  Tog_L   : constant String := (if V.Model.Stopwatch.Running then "Pause" else "Start");
                  St_L    : constant String :=
                    (if V.Model.Stopwatch.Running then "Running"
                     elsif V.Model.Stopwatch.Elapsed_Us > 0 then "Paused"
                     else "Ready");
               begin
                  Stacks.Take_Top (SW_V, 76, Top_B);
                  Widgets.Panel (C, Stacks.To_Rect (Top_B), Colors, Top_In, Widgets.DEFAULT_PADDING);
                  Top_H := Stacks.Make_HStack (Stacks.To_Box (Top_In), Gap => Metrics.Space_S);

                  --  Right buttons: Start/Pause, Lap, Reset, Copy (centered vertically at CONTROL_HEIGHT).
                  declare
                     Btn_Y : constant Natural :=
                       Top_In.y + (if Top_In.h > CONTROL_HEIGHT then (Top_In.h - CONTROL_HEIGHT) / 2 else 0);
                     function Btn_Box (B : Stacks.Box) return UI.Rect is
                       ((x => B.X, y => Btn_Y, w => B.W, h => CONTROL_HEIGHT));
                  begin
                     Stacks.Take_Right (Top_H, Stacks.Layout_Coord (Widgets.Button_Width ("Copy", CHORD_COPY)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_SW_COPY, Btn_Box (Slot), Split_Dam, Colors,
                                     "Copy", Btn_R, hint => CHORD_COPY);
                     if Btn_R.activated then Action := Action_Copy_Summary; end if;

                     Stacks.Take_Right (Top_H, Stacks.Layout_Coord (Widgets.Button_Width ("Reset", CHORD_RESET)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_SW_RESET, Btn_Box (Slot), Split_Dam, Colors,
                                     "Reset", Btn_R, hint => CHORD_RESET);
                     if Btn_R.activated then M.Stopwatch_Reset (V.Model); end if;

                     Stacks.Take_Right (Top_H, Stacks.Layout_Coord (Widgets.Button_Width ("Lap", CHORD_LAP)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_SW_LAP, Btn_Box (Slot), Split_Dam, Colors,
                                     "Lap", Btn_R, hint => CHORD_LAP);
                     if Btn_R.activated then M.Stopwatch_Lap (V.Model); end if;

                     Stacks.Take_Right (Top_H, Stacks.Layout_Coord (Widgets.Button_Width (Tog_L, CHORD_SPACE)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_SW_TOGGLE, Btn_Box (Slot), Split_Dam, Colors,
                                     Tog_L, Btn_R, hint => CHORD_SPACE);
                     if Btn_R.activated then M.Stopwatch_Toggle (V.Model); end if;
                  end;

                  --  Left large stopwatch readout + status badge.
                  Slot := Stacks.Remaining_H (Top_H);
                  declare
                     SR    : constant UI.Rect := Stacks.To_Rect (Slot);
                     Big_H : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
                     Big_W : constant Natural := UI.Styled_Text_Width (SW_Str, UI.Emphasis_Face, UI.Heading_Size);
                     BW    : constant Natural := Widgets.Metadata_Width (St_L, with_dot => True);
                  begin
                     UI.Draw_Styled_Text_Transparent
                       (C, SR.x + 8, SR.y + (if SR.h > Big_H then (SR.h - Big_H) / 2 else 0),
                        SW_Str, Colors.text, UI.Emphasis_Face, UI.Heading_Size);
                     Widgets.Metadata_Item
                       (C, (x => SR.x + Big_W + 24,
                            y => SR.y + (if SR.h > Metrics.Default_Badge_Height then (SR.h - Metrics.Default_Badge_Height) / 2 else 0),
                            w => BW, h => Metrics.Default_Badge_Height),
                        Colors, St_L,
                        dot_color => (if V.Model.Stopwatch.Running then Colors.good else Colors.muted),
                        with_dot => True, muted => not V.Model.Stopwatch.Running);
                  end;

                  --  Laps table.
                  Tbl_B := Stacks.Remaining_V (SW_V);
                  declare
                     TF     : constant UI.Rect := Stacks.To_Rect (Tbl_B);
                     In_T   : constant UI.Rect := (TF.x + 1, TF.y + 1,
                                                   (if TF.w > 2 then TF.w - 2 else 0),
                                                   (if TF.h > 2 then TF.h - 2 else 0));
                     H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
                     R_Area : constant UI.Rect := (In_T.x, In_T.y + H_Rect.h, In_T.w,
                                                   (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
                     Right_F : constant Tables.Column_Flags :=
                       [1 => True, 2 => True, 3 => True, 4 => False, others => False];
                     function Title (Col : Tables.Column_Index) return String is
                       (case Col is
                          when 1 => "Lap #", when 2 => "Split", when 3 => "Total", when others => "Remark");
                     procedure Draw_H is new Tables.Columns_Header (Title);
                  begin
                     V.Table_Rows_Rect := R_Area;
                     UI.Fill_Rect (C, TF, Colors.field);
                     UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
                     Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);
                     Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Split_Dam, Colors,
                             V.Lap_Columns, Right_Aligned => Right_F);
                     if V.Model.Stopwatch.Lap_Total = 0 then
                        Widgets.Label
                          (C, (R_Area.x + 12, R_Area.y + 14,
                               (if R_Area.w > 24 then R_Area.w - 24 else 0), UI.UI_Text_Height + 4),
                           Colors, "Press Space to start stopwatch and L to record lap splits.", muted => True);
                     else
                        for I in 1 .. V.Model.Stopwatch.Lap_Total loop
                           exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
                           declare
                              Lap  : M.Lap_Record renames V.Model.Stopwatch.Laps (I);
                              RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
                              Sel  : constant Boolean := (I = V.Model.Selected_Lap);
                              Note : constant String :=
                                (if I = V.Model.Stopwatch.Fastest_Lap then "Fastest Lap"
                                 elsif I = V.Model.Stopwatch.Slowest_Lap then "Slowest Lap"
                                 else "");
                              function Cell (Col : Tables.Column_Index) return String is
                                (case Col is
                                   when 1 => "#" & M.Format_Unsigned (Unsigned_64 (Lap.Number)),
                                   when 2 => M.Format_Stopwatch_Us (Lap.Split_Us),
                                   when 3 => M.Format_Stopwatch_Us (Lap.Total_Us),
                                   when others => Note);
                              function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                                (if Sel then Default
                                 elsif Col = 4 and then I = V.Model.Stopwatch.Fastest_Lap then Colors.good
                                 elsif Col = 4 and then I = V.Model.Stopwatch.Slowest_Lap then Colors.danger
                                 elsif Col = 1 then Colors.muted
                                 else Default);
                              procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
                           begin
                              Draw_R (C, RBox, Colors, V.Lap_Columns, Sel, I = V.Hovered_Row, Right_Aligned => Right_F);
                           end;
                        end loop;
                     end if;
                  end;
               end;

            -------------------------------------------------------------------
            --  TAB 4: ALARMS
            -------------------------------------------------------------------
            when M.Tab_Alarms =>
               declare
                  Left_P, Right_P : UI.Rect;
               begin
                  Widgets.Split_Pane
                    (C, UI_St, Map, ID_ALARM_SPLIT, Page_Rect, Split_Dam, Colors,
                     vertical => True, position => V.Alarm_Split,
                     first => Left_P, second => Right_P, minFirst => 360, minSecond => 250);

                  declare
                     L_V   : Stacks.VStack := Stacks.Make_VStack (Stacks.To_Box (Left_P), Gap => Metrics.Space_S);
                     Bar_B : Stacks.Box;
                     Tbl_B : Stacks.Box;
                     Bar_H : Stacks.HStack;
                     Slot  : Stacks.Box;
                     Btn_R : UI.Widget_Result;
                     Idx   : M.Alarm_Count;
                  begin
                     Stacks.Take_Top (L_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Bar_B);
                     Bar_H := Stacks.Make_HStack (Bar_B, Gap => Metrics.Space_S);

                     Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("+ New Alarm", CHORD_NEW)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_ALARM_ADD, Stacks.To_Rect (Slot), Split_Dam, Colors,
                                     "+ New Alarm", Btn_R, hint => CHORD_NEW);
                     if Btn_R.activated then
                        M.Add_Alarm (V.Model, 8, 0, "Alarm", M.Repeat_Daily, True, Idx);
                     end if;

                     Stacks.Take_Left (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("Toggle", CHORD_SPACE)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_ALARM_TOGGLE, Stacks.To_Rect (Slot), Split_Dam, Colors,
                                     "Toggle", Btn_R, hint => CHORD_SPACE);
                     if Btn_R.activated then M.Toggle_Alarm (V.Model, V.Model.Selected_Alarm); end if;

                     Stacks.Take_Right (Bar_H, Stacks.Layout_Coord (Widgets.Button_Width ("Delete", CHORD_DEL)), Slot);
                     Widgets.Button (C, UI_St, Map, ID_ALARM_DELETE, Stacks.To_Rect (Slot), Split_Dam, Colors,
                                     "Delete", Btn_R, hint => CHORD_DEL);
                     if Btn_R.activated then M.Remove_Alarm (V.Model, V.Model.Selected_Alarm); end if;

                     Tbl_B := Stacks.Remaining_V (L_V);
                     declare
                        TF     : constant UI.Rect := Stacks.To_Rect (Tbl_B);
                        In_T   : constant UI.Rect := (TF.x + 1, TF.y + 1,
                                                      (if TF.w > 2 then TF.w - 2 else 0),
                                                      (if TF.h > 2 then TF.h - 2 else 0));
                        H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
                        R_Area : constant UI.Rect := (In_T.x, In_T.y + H_Rect.h, In_T.w,
                                                      (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
                        Right_F : constant Tables.Column_Flags := [others => False];
                        function Title (Col : Tables.Column_Index) return String is
                          (case Col is
                             when 1 => "Time", when 2 => "Label", when 3 => "Repeat", when others => "Status");
                        procedure Draw_H is new Tables.Columns_Header (Title);
                     begin
                        V.Table_Rows_Rect := R_Area;
                        UI.Fill_Rect (C, TF, Colors.field);
                        UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
                        Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);
                        Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Split_Dam, Colors,
                                V.Alarm_Columns, Right_Aligned => Right_F);
                        for I in 1 .. V.Model.Alarm_Total loop
                           exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
                           declare
                              A    : M.Alarm_Item renames V.Model.Alarms (I);
                              RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
                              Sel  : constant Boolean := (I = V.Model.Selected_Alarm);
                              function Cell (Col : Tables.Column_Index) return String is
                                (case Col is
                                   when 1 => M.Format_Hour_Min (A.Hour, A.Minute, V.Model.Use_24h),
                                   when 2 => M.Alarm_Label (A),
                                   when 3 => M.Repeat_Label (A.Repeat),
                                   when others => (if A.Enabled then "Armed" else "Off"));
                              function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                                (if Sel then Default
                                 elsif Col = 4 and then A.Enabled then Colors.accent
                                 elsif not A.Enabled then Colors.muted
                                 else Default);
                              procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
                           begin
                              Draw_R (C, RBox, Colors, V.Alarm_Columns, Sel, I = V.Hovered_Row, Right_Aligned => Right_F);
                           end;
                        end loop;
                     end;
                  end;

                  --  Right: Alarm Settings Group Box.
                  declare
                     G_In : UI.Rect;
                     G_V  : Stacks.VStack;
                     RowB : Stacks.Box;
                     RowH : constant Stacks.Layout_Coord := Stacks.Layout_Coord (UI.UI_Text_Height + 6);
                  begin
                     Widgets.Group_Box (C, Right_P, Colors, "Alarm Settings", G_In, Widgets.DEFAULT_PADDING);
                     G_V := Stacks.Make_VStack (Stacks.To_Box (G_In), Gap => Metrics.Space_S);
                     if V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total then
                        declare
                           A      : M.Alarm_Item renames V.Model.Alarms (V.Model.Selected_Alarm);
                           Well_B : Stacks.Box;
                           Well_R : UI.Rect;
                           Time_S : constant String := M.Format_Hour_Min (A.Hour, A.Minute, V.Model.Use_24h);
                           Adj_B  : Stacks.Box;
                           Adj_H  : Stacks.HStack;
                           SB     : Stacks.Box;
                           Btn_R  : UI.Widget_Result;
                        begin
                           Combo.Sync_Selection (V.Repeat_Combo, Repeat_Def, M.Repeat_Kind'Pos (A.Repeat) + 1);

                           Stacks.Take_Top (G_V, RowH, RowB);
                           Widgets.Label (C, Stacks.To_Rect (RowB), Colors, M.Alarm_Label (A));

                           Stacks.Take_Top (G_V, 54, Well_B);
                           Well_R := Stacks.To_Rect (Well_B);
                           UI.Fill_Rect (C, Well_R, Colors.field);
                           UI.Stroke_Rect (C, Well_R, Colors.shadow, Colors.highlight);
                           UI.Draw_Styled_Text_Transparent
                             (C, Well_R.x + 12,
                              Well_R.y + (Well_R.h - UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size)) / 2,
                              Time_S, Colors.text, UI.Emphasis_Face, UI.Heading_Size);

                           Stacks.Take_Top (G_V, Stacks.Layout_Coord (CONTROL_HEIGHT), Adj_B);
                           Adj_H := Stacks.Make_HStack (Adj_B, Gap => Metrics.Space_XS);
                           Stacks.Take_Left (Adj_H, 52, SB);
                           Widgets.Button (C, UI_St, Map, ID_ALARM_HR_MINUS, Stacks.To_Rect (SB), Split_Dam, Colors, "-1h", Btn_R);
                           if Btn_R.activated then A.Hour := (A.Hour + 23) mod 24; end if;
                           Stacks.Take_Left (Adj_H, 52, SB);
                           Widgets.Button (C, UI_St, Map, ID_ALARM_HR_PLUS, Stacks.To_Rect (SB), Split_Dam, Colors, "+1h", Btn_R);
                           if Btn_R.activated then A.Hour := (A.Hour + 1) mod 24; end if;
                           Stacks.Take_Left (Adj_H, 58, SB);
                           Widgets.Button (C, UI_St, Map, ID_ALARM_MIN_MINUS, Stacks.To_Rect (SB), Split_Dam, Colors, "-5m", Btn_R);
                           if Btn_R.activated then A.Minute := (A.Minute + 55) mod 60; end if;
                           Stacks.Take_Left (Adj_H, 58, SB);
                           Widgets.Button (C, UI_St, Map, ID_ALARM_MIN_PLUS, Stacks.To_Rect (SB), Split_Dam, Colors, "+5m", Btn_R);
                           if Btn_R.activated then A.Minute := (A.Minute + 5) mod 60; end if;

                           Stacks.Take_Top (G_V, Stacks.Layout_Coord (CONTROL_HEIGHT), RowB);
                           declare
                              Lbl_B, Ctl_B : Stacks.Box;
                           begin
                              Stacks.Split_Form_Row (RowB, 72, Metrics.Space_S, Lbl_B, Ctl_B);
                              Widgets.Label (C, Stacks.To_Rect (Lbl_B), Colors, "Repeat:", muted => True);
                              Repeat_Rect := Stacks.To_Rect (Ctl_B);
                              Show_Repeat := True;
                           end;

                           Stacks.Take_Top (G_V, Stacks.Layout_Coord (CONTROL_HEIGHT), RowB);
                           Widgets.Checkbox
                             (C, UI_St, Map, ID_ALARM_ENABLED, Stacks.To_Rect (RowB), Split_Dam, Colors,
                              checked => A.Enabled, result => Btn_R, label => "Alarm Armed");
                        end;
                     end if;
                  end;
               end;
         end case;
      end;

      -------------------------------------------------------------------------
      --  3. Bottom Status Line (CuBit.UI.Status_Lines)
      -------------------------------------------------------------------------
      declare
         Line      : SL.Line;
         Run_N     : constant M.Timer_Count := M.Running_Timer_Count (V.Model);
         Arm_N     : constant M.Alarm_Count := M.Armed_Alarm_Count (V.Model);
         Lead_Text : constant String :=
           (if V.Notice_Len > 0
            then V.Notice_Buf (1 .. V.Notice_Len)
            else M.Format_Unsigned (Unsigned_64 (Run_N)) &
                 (if Run_N = 1 then " timer running | " else " timers running | ") &
                 M.Format_Unsigned (Unsigned_64 (Arm_N)) &
                 (if Arm_N = 1 then " alarm armed" else " alarms armed"));
         Right_Txt : constant String := M.Quality_Label (V.Model.Quality);
      begin
         SL.Clear (Line);
         SL.Add_Text (Line, "tabs [1-4]");
         SL.Add_Hint (Line, CHORD_SPACE, "start/pause");
         SL.Add_Hint (Line, CHORD_RESET, "reset");
         SL.Add_Hint (Line, CHORD_COPY, "copy");
         SL.Draw (C, Status_Rect, Colors, Lead_Text, Line, Right_Txt);
      end;

      -------------------------------------------------------------------------
      --  4. Combo Box Popups & Modal Alert (drawn last on top)
      -------------------------------------------------------------------------
      if Show_City then
         Combo.Draw (C, Map, V.City_Combo, City_Def, ID_CITY_COMBO, City_Rect, Colors);
      end if;
      if Show_Repeat then
         Combo.Draw (C, Map, V.Repeat_Combo, Repeat_Def, ID_REPEAT_COMBO, Repeat_Rect, Colors);
      end if;
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));
      if Dialogs.Is_Open (V.Alert) then
         Dialogs.Draw (C, V.Alert, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      end if;

      pragma Unreferenced (Damage);
   end Render;

   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      K        : constant Keys.Key := Pressed.Pressed;
      Has_Ctrl : constant Boolean := Pressed.Modifiers (Keys.Ctrl);
      Idx_A    : M.Alarm_Count;
   begin
      Changed := False;
      Action := Action_None;

      if Dialogs.Is_Open (V.Alert) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Alert, Pressed, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Alert);
            end if;
            Changed := True;
            return;
         end;
      end if;

      if Has_Ctrl and then not Pressed.Modifiers (Keys.Alt) and then not Pressed.Modifiers (Keys.Shift)
        and then K = Keys.Q
      then
         Action := Action_Close;
         Changed := True;
         return;
      end if;

      declare
         Menu_Def : constant Menus.Model := Build_Menu_Model (V);
         Cmd      : Natural := 0;
         M_Hand   : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, Menu_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            if Cmd /= 0 then
               Dispatch_Menu_Command (V, Cmd, Action);
            end if;
            Changed := True;
            return;
         end if;
      end;

      if K = Keys.Escape then
         if Combo.Is_Open (V.City_Combo) or else Combo.Is_Open (V.Repeat_Combo) then
            Combo.Dismiss (V.City_Combo);
            Combo.Dismiss (V.Repeat_Combo);
            Changed := True;
            return;
         end if;
      end if;

      if Has_Ctrl and then K = Keys.C then
         Action := Action_Copy_Summary;
         Changed := True;
         return;
      end if;

      case K is
         when Keys.Digit_1 => V.Model.Active_Tab := M.Tab_World; Changed := True;
         when Keys.Digit_2 => V.Model.Active_Tab := M.Tab_Timers; Changed := True;
         when Keys.Digit_3 => V.Model.Active_Tab := M.Tab_Stopwatch; Changed := True;
         when Keys.Digit_4 => V.Model.Active_Tab := M.Tab_Alarms; Changed := True;
         when Keys.Space =>
            case V.Model.Active_Tab is
               when M.Tab_Timers    => M.Toggle_Timer (V.Model, V.Model.Selected_Timer); Changed := True;
               when M.Tab_Stopwatch => M.Stopwatch_Toggle (V.Model); Changed := True;
               when M.Tab_Alarms    => M.Toggle_Alarm (V.Model, V.Model.Selected_Alarm); Changed := True;
               when M.Tab_World     => null;
            end case;
         when Keys.R =>
            if V.Model.Active_Tab = M.Tab_Timers then
               M.Reset_Timer (V.Model, V.Model.Selected_Timer);
               Changed := True;
            elsif V.Model.Active_Tab = M.Tab_Stopwatch then
               M.Stopwatch_Reset (V.Model);
               Changed := True;
            end if;
         when Keys.L =>
            if V.Model.Active_Tab = M.Tab_Stopwatch then
               M.Stopwatch_Lap (V.Model);
               Changed := True;
            end if;
         when Keys.N =>
            if V.Model.Active_Tab = M.Tab_Alarms then
               M.Add_Alarm (V.Model, 8, 0, "Alarm", M.Repeat_Daily, True, Idx_A);
               Changed := True;
            end if;
         when Keys.Delete =>
            case V.Model.Active_Tab is
               when M.Tab_World  => M.Remove_City (V.Model, V.Model.Selected_City); Changed := True;
               when M.Tab_Timers => M.Remove_Timer (V.Model, V.Model.Selected_Timer); Changed := True;
               when M.Tab_Alarms => M.Remove_Alarm (V.Model, V.Model.Selected_Alarm); Changed := True;
               when M.Tab_Stopwatch => null;
            end case;
         when Keys.Up =>
            case V.Model.Active_Tab is
               when M.Tab_World =>
                  if V.Model.Selected_City > 1 then V.Model.Selected_City := V.Model.Selected_City - 1; Changed := True; end if;
               when M.Tab_Timers =>
                  if V.Model.Selected_Timer > 1 then V.Model.Selected_Timer := V.Model.Selected_Timer - 1; Changed := True; end if;
               when M.Tab_Stopwatch =>
                  if V.Model.Selected_Lap > 1 then V.Model.Selected_Lap := V.Model.Selected_Lap - 1; Changed := True; end if;
               when M.Tab_Alarms =>
                  if V.Model.Selected_Alarm > 1 then V.Model.Selected_Alarm := V.Model.Selected_Alarm - 1; Changed := True; end if;
            end case;
         when Keys.Down =>
            case V.Model.Active_Tab is
               when M.Tab_World =>
                  if V.Model.Selected_City < V.Model.City_Total then V.Model.Selected_City := V.Model.Selected_City + 1; Changed := True; end if;
               when M.Tab_Timers =>
                  if V.Model.Selected_Timer < V.Model.Timer_Total then V.Model.Selected_Timer := V.Model.Selected_Timer + 1; Changed := True; end if;
               when M.Tab_Stopwatch =>
                  if V.Model.Selected_Lap < V.Model.Stopwatch.Lap_Total then V.Model.Selected_Lap := V.Model.Selected_Lap + 1; Changed := True; end if;
               when M.Tab_Alarms =>
                  if V.Model.Selected_Alarm < V.Model.Alarm_Total then V.Model.Selected_Alarm := V.Model.Selected_Alarm + 1; Changed := True; end if;
            end case;
         when others =>
            null;
      end case;
   end Handle_Key;

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action)
   is
      Target    : Controls.Control_ID;
      City_Def  : constant Combo.Model := City_Combo_Model;
      Rep_Def   : constant Combo.Model := Repeat_Combo_Model;
      C_Changed : Boolean := False;
      C_Handled : Boolean := False;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if Dialogs.Is_Open (V.Alert) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Alert, Action_P, X, Y, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Alert);
            end if;
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

      Target := Controls.Hit (Map, X, Y);

      if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
         declare
            Menu_Def : constant Menus.Model := Build_Menu_Model (V);
            Cmd      : Natural := 0;
            M_Hand   : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, Menu_Def, Map, ID_MENU_BASE, Target, Action_P, Cmd, M_Hand);
            if M_Hand then
               if Cmd /= 0 then
                  Dispatch_Menu_Command (V, Cmd, Action);
               end if;
               Consumed := True;
               Changed := True;
               return;
            end if;
         end;
      end if;

      if Combo.Is_Open (V.City_Combo) or else Combo.Is_Combo_Control (ID_CITY_COMBO, Target) then
         Combo.Handle_Pointer (V.City_Combo, City_Def, Map, ID_CITY_COMBO, Target, Action_P, C_Changed, C_Handled);
         if C_Handled then
            Consumed := True;
            Changed := True;
            return;
         end if;
      end if;

      if Combo.Is_Open (V.Repeat_Combo) or else Combo.Is_Combo_Control (ID_REPEAT_COMBO, Target) then
         Combo.Handle_Pointer (V.Repeat_Combo, Rep_Def, Map, ID_REPEAT_COMBO, Target, Action_P, C_Changed, C_Handled);
         if C_Changed and then V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total then
            declare
               Sel : constant Natural := Combo.Selection (V.Repeat_Combo);
            begin
               if Sel in 1 .. 4 then
                  V.Model.Alarms (V.Model.Selected_Alarm).Repeat := M.Repeat_Kind'Val (Sel - 1);
               end if;
            end;
            Changed := True;
         end if;
         if C_Handled then
            Consumed := True;
            Changed := True;
            return;
         end if;
      end if;

      if Point_In (V.Table_Rows_Rect, X, Y) then
         declare
            Row_Idx : constant Natural := ((Y - V.Table_Rows_Rect.y) / ROW_HEIGHT) + 1;
            Max_Row : constant Natural :=
              (case V.Model.Active_Tab is
                 when M.Tab_World     => V.Model.City_Total,
                 when M.Tab_Timers    => V.Model.Timer_Total,
                 when M.Tab_Stopwatch => V.Model.Stopwatch.Lap_Total,
                 when M.Tab_Alarms    => V.Model.Alarm_Total);
         begin
            if Row_Idx <= Max_Row then
               if V.Hovered_Row /= Row_Idx then
                  V.Hovered_Row := Row_Idx;
                  Changed := True;
               end if;
               if Action_P = Controls.Pointer_Press then
                  case V.Model.Active_Tab is
                     when M.Tab_World     => V.Model.Selected_City := Row_Idx;
                     when M.Tab_Timers    => V.Model.Selected_Timer := Row_Idx;
                     when M.Tab_Stopwatch => V.Model.Selected_Lap := Row_Idx;
                     when M.Tab_Alarms    => V.Model.Selected_Alarm := Row_Idx;
                  end case;
                  Clear_Notice (V);
                  Changed := True;
               end if;
            elsif V.Hovered_Row /= 0 then
               V.Hovered_Row := 0;
               Changed := True;
            end if;
         end;
      elsif V.Hovered_Row /= 0 then
         V.Hovered_Row := 0;
         Changed := True;
      end if;
   end Handle_Pointer;

end Clock_View;
