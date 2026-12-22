------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant CuBit.UI.Boxes implementation of Clock_View
--  (World Clock, Timers, Stopwatch, Alarms) with cached CuBit Isometric CVIF
--  icons, Precision Forms, Context_Help, Tooltips, and quiet status chrome.
------------------------------------------------------------------------------
pragma Ada_2022;
with Civil_Time;
with CuBit.CVIF.Codec;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Time_Zones;

package body Clock_View is
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package Metrics renames CuBit.UI_Metrics;
   package SL      renames CuBit.UI.Status_Lines;
   package Widgets renames CuBit.UI.Widgets;

   use type Keys.Key, Controls.Pointer_Action, Dialogs.Answer,
            M.Tab_Kind, M.Sync_Quality, M.Timer_State, M.Event_Kind, M.Repeat_Kind,
            Codec.Decode_Status, Widgets.Spinner_Step;

   --  Disjoint Boxes Widget_Id / Control_ID ranges.
   ID_HERO_CLOCK      : constant B.Widget_Id := 1;
   ID_STATUS_BAR      : constant B.Widget_Id := 2;
   ID_TABLE_AREA      : constant B.Widget_Id := 3;
   ID_DETAIL_CLOCK    : constant B.Widget_Id := 4;
   ID_TIMER_PROGRESS  : constant B.Widget_Id := 5;
   ID_SW_DISPLAY      : constant B.Widget_Id := 6;
   ID_CITY_SLOT       : constant B.Widget_Id := 7;

   ID_FMT_FIRST       : constant Controls.Control_ID := 10; -- 10..11 (12h / 24h)
   ID_HELP_SYNC       : constant Controls.Control_ID := 14;
   ID_HELP_TIMERS     : constant Controls.Control_ID := 15;
   ID_HELP_ALARMS     : constant Controls.Control_ID := 16;
   ID_BTN_COPY        : constant Controls.Control_ID := 17;
   ID_DETAIL_SCROLL   : constant Controls.Control_ID := 18;

   ID_TAB_FIRST       : constant Controls.Control_ID := 20; -- 20..23 (4 mode tabs)

   ID_WORLD_SPLIT     : constant Controls.Control_ID := 30;
   ID_WORLD_ADD       : constant Controls.Control_ID := 31;
   ID_WORLD_REMOVE    : constant Controls.Control_ID := 32;

   ID_TIMER_SPLIT     : constant Controls.Control_ID := 40;
   ID_TIMER_P1M       : constant Controls.Control_ID := 41;
   ID_TIMER_P5M       : constant Controls.Control_ID := 42;
   ID_TIMER_P10M      : constant Controls.Control_ID := 43;
   ID_TIMER_P25M      : constant Controls.Control_ID := 44;
   ID_TIMER_TOGGLE    : constant Controls.Control_ID := 45;
   ID_TIMER_RESET     : constant Controls.Control_ID := 46;
   ID_TIMER_DELETE    : constant Controls.Control_ID := 47;

   ID_SW_TOGGLE       : constant Controls.Control_ID := 60;
   ID_SW_LAP          : constant Controls.Control_ID := 61;
   ID_SW_RESET        : constant Controls.Control_ID := 62;

   ID_ALARM_SPLIT     : constant Controls.Control_ID := 70;
   ID_ALARM_ADD       : constant Controls.Control_ID := 71;
   ID_ALARM_TOGGLE    : constant Controls.Control_ID := 72;
   ID_ALARM_DELETE    : constant Controls.Control_ID := 73;
   ID_ALARM_HR_SPIN   : constant Controls.Control_ID := 74; -- 74..75 (Spinner)
   ID_ALARM_MIN_SPIN  : constant Controls.Control_ID := 76; -- 76..77 (Spinner)
   ID_ALARM_ENABLED   : constant Controls.Control_ID := 78;
   ID_ALARM_REP_FIRST : constant Controls.Control_ID := 80; -- 80..83 (4 radios)

   ID_TABLE_SURFACE   : constant Controls.Control_ID := 90;
   ID_COL_BASE        : constant Tables.Column_ID_Base := 100; -- 100..115
   ID_CITY_COMBO      : constant Combo.ID_Base := 200;         -- 200..266
   ID_MENU_BASE       : constant Menus.ID_Base := 500;         -- 500..572

   MENU_HEIGHT        : constant Positive := 24;
   ROW_HEIGHT         : constant Positive := Metrics.Default_Row_Height;
   HEADER_HEIGHT      : constant Positive := Metrics.Header_Height;
   NARROW_TABLE_W     : constant Positive := 410;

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
   TAB_WORLD_TXT      : aliased constant String := "World Clock";
   TAB_TIMER_TXT      : aliased constant String := "Timers";
   TAB_SW_TXT         : aliased constant String := "Stopwatch";
   TAB_ALARM_TXT      : aliased constant String := "Alarms";

   CHORD_CLOSE        : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_SPACE        : constant Keys.Chord := Keys."+" (Keys.Space);
   CHORD_RESET        : constant Keys.Chord := Keys."+" (Keys.R);
   CHORD_LAP          : constant Keys.Chord := Keys."+" (Keys.L);
   CHORD_DEL          : constant Keys.Chord := Keys."+" (Keys.Delete);
   CHORD_COPY         : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.C);
   CHORD_NEW          : constant Keys.Chord := Keys."+" (Keys.N);

   --  Cached CVIF icon slots for Boxes.Render.
   Slot_Small_Base    : constant Natural := 1;
   Slot_Hero_Base     : constant Natural := 10;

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
      if Slot >= Slot_Small_Base
        and then Slot <= Slot_Small_Base + Small_Icon_Kind'Pos (Small_Icon_Kind'Last)
      then
         declare
            Idx : constant Small_Icon_Kind := Small_Icon_Kind'Val (Slot - Slot_Small_Base);
         begin
            return Current_View.Small_Icons (Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot <= Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last)
      then
         declare
            Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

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
         else
            Icons.Clear (V.Small_Icons (Slot));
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
         else
            Icons.Clear (V.Hero_Icons (Slot));
         end if;
      end Load_Hero;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_Small (Icon_World,     "globe");
      Load_Small (Icon_Timer,     "timer");
      Load_Small (Icon_Stopwatch, "stopwatch");
      Load_Small (Icon_Alarm,     "scheduled");
      Load_Small (Icon_Copy,      "clipboard");
      Load_Small (Icon_Trash,     "trash");

      Load_Hero  (Hero_Clock,     "clock");
      Load_Hero  (Hero_World,     "globe");
      Load_Hero  (Hero_Timer,     "timer");
      Load_Hero  (Hero_Stopwatch, "stopwatch");
      Load_Hero  (Hero_Alarm,     "scheduled");
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      if not V.Icons_Loaded then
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

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_CLOCK_TXT'Access, Mnemonic => 'C');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 7;
      Mdl.Items (1) :=
        (Parent => 1, Caption => MI_COPY_TXT'Access, Hint => CHORD_COPY,
         Mnemonic => 'C', Command => CMD_COPY_TIME, others => <>);
      Mdl.Items (2) :=
        (Parent => 1, Caption => MI_24H_TXT'Access, Mnemonic => '2',
         Command => CMD_TOGGLE_24H, Checked => V.Model.Use_24h, Separator => True, others => <>);
      Mdl.Items (3) :=
        (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE,
         Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (4) :=
        (Parent => 2, Caption => TAB_WORLD_TXT'Access, Hint => Keys."+" (Keys.Digit_1),
         Mnemonic => 'W', Command => CMD_TAB_WORLD, Checked => V.Model.Active_Tab = M.Tab_World, others => <>);
      Mdl.Items (5) :=
        (Parent => 2, Caption => TAB_TIMER_TXT'Access, Hint => Keys."+" (Keys.Digit_2),
         Mnemonic => 'T', Command => CMD_TAB_TIMERS, Checked => V.Model.Active_Tab = M.Tab_Timers, others => <>);
      Mdl.Items (6) :=
        (Parent => 2, Caption => TAB_SW_TXT'Access, Hint => Keys."+" (Keys.Digit_3),
         Mnemonic => 'S', Command => CMD_TAB_STOPWATCH, Checked => V.Model.Active_Tab = M.Tab_Stopwatch, others => <>);
      Mdl.Items (7) :=
        (Parent => 2, Caption => TAB_ALARM_TXT'Access, Hint => Keys."+" (Keys.Digit_4),
         Mnemonic => 'A', Command => CMD_TAB_ALARMS, Checked => V.Model.Active_Tab = M.Tab_Alarms, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Switch_Tab (V : in out View_State; Tab : M.Tab_Kind) is
   begin
      if V.Model.Active_Tab /= Tab then
         V.Model.Active_Tab := Tab;
         V.Hovered_Row := 0;
         V.Detail_Scroll := 0;
         Combo.Dismiss (V.City_Combo);
         Clear_Notice (V);
      end if;
   end Switch_Tab;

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
         when CMD_TAB_WORLD     => Switch_Tab (V, M.Tab_World);
         when CMD_TAB_TIMERS    => Switch_Tab (V, M.Tab_Timers);
         when CMD_TAB_STOPWATCH => Switch_Tab (V, M.Tab_Stopwatch);
         when CMD_TAB_ALARMS    => Switch_Tab (V, M.Tab_Alarms);
         when others            => null;
      end case;
   end Dispatch_Menu_Command;

   --  Curated world cities catalog for Add City combo box.
   type City_Catalog_Entry is record
      Caption : Combo.Text;
      IANA    : Combo.Text;
      Short   : Combo.Text;
   end record;

   C_LA_CAP  : aliased constant String := "Los Angeles (UTC-8)";
   C_LA_Z    : aliased constant String := "America/Los_Angeles";
   C_LA_S    : aliased constant String := "Los Angeles";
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

   function City_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := City_Catalog'Length;
      for I in City_Catalog'Range loop
         Def.Choices (I) := (Caption => City_Catalog (I).Caption, Enabled => True);
      end loop;
      return Def;
   end City_Combo_Model;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   function Two_Digit (N : Natural) return String is
      D  : constant Natural := N mod 100;
      Hi : constant Character := Character'Val (Character'Pos ('0') + D / 10);
      Lo : constant Character := Character'Val (Character'Pos ('0') + D mod 10);
   begin
      return [1 => Hi, 2 => Lo];
   end Two_Digit;

   function Format_Hour_Spinner (Hour : Natural; Use_24h : Boolean) return String is
   begin
      if Use_24h then
         return Two_Digit (Hour) & " h";
      else
         declare
            Is_PM : constant Boolean := Hour >= 12;
            H12   : constant Natural := (if Hour mod 12 = 0 then 12 else Hour mod 12);
         begin
            return M.Format_Unsigned (Unsigned_64 (H12)) & (if Is_PM then " PM" else " AM");
         end;
      end if;
   end Format_Hour_Spinner;

   procedure Init_Tables (V : in out View_State) is
   begin
      --  World Clock (wide: 5 cols, narrow: 3 cols)
      V.World_Cols_Wide.Count := 5;
      V.World_Cols_Wide.Flexible := 1;
      V.World_Cols_Wide.Cell_Padding := 6;
      V.World_Cols_Wide.Width (1 .. 5) := [160, 96, 72, 72, 62];
      V.World_Cols_Wide.Minimum (1 .. 5) := [100, 82, 64, 62, 54];

      V.World_Cols_Narrow.Count := 3;
      V.World_Cols_Narrow.Flexible := 1;
      V.World_Cols_Narrow.Cell_Padding := 6;
      V.World_Cols_Narrow.Width (1 .. 3) := [160, 92, 62];
      V.World_Cols_Narrow.Minimum (1 .. 3) := [100, 82, 54];

      --  Timers (wide: 5 cols, narrow: 3 cols)
      V.Timer_Cols_Wide.Count := 5;
      V.Timer_Cols_Wide.Flexible := 1;
      V.Timer_Cols_Wide.Cell_Padding := 6;
      V.Timer_Cols_Wide.Width (1 .. 5) := [184, 88, 78, 78, 84];
      V.Timer_Cols_Wide.Minimum (1 .. 5) := [110, 74, 68, 72, 76];

      V.Timer_Cols_Narrow.Count := 3;
      V.Timer_Cols_Narrow.Flexible := 1;
      V.Timer_Cols_Narrow.Cell_Padding := 6;
      V.Timer_Cols_Narrow.Width (1 .. 3) := [170, 78, 72];
      V.Timer_Cols_Narrow.Minimum (1 .. 3) := [110, 68, 62];

      --  Stopwatch Laps (always full width: 4 cols)
      V.Lap_Columns.Count := 4;
      V.Lap_Columns.Flexible := 4;
      V.Lap_Columns.Cell_Padding := 6;
      V.Lap_Columns.Width (1 .. 4) := [72, 126, 126, 160];
      V.Lap_Columns.Minimum (1 .. 4) := [56, 100, 100, 96];

      --  Alarms (wide: 4 cols, narrow: 3 cols)
      V.Alarm_Cols_Wide.Count := 4;
      V.Alarm_Cols_Wide.Flexible := 2;
      V.Alarm_Cols_Wide.Cell_Padding := 6;
      V.Alarm_Cols_Wide.Width (1 .. 4) := [92, 176, 92, 72];
      V.Alarm_Cols_Wide.Minimum (1 .. 4) := [78, 100, 78, 64];

      V.Alarm_Cols_Narrow.Count := 3;
      V.Alarm_Cols_Narrow.Flexible := 2;
      V.Alarm_Cols_Narrow.Cell_Padding := 6;
      V.Alarm_Cols_Narrow.Width (1 .. 3) := [88, 166, 68];
      V.Alarm_Cols_Narrow.Minimum (1 .. 3) := [76, 100, 60];
   end Init_Tables;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
      C_Def : constant Combo.Model := City_Combo_Model;
   begin
      M.Initialize (V.Model, Seed_Demo => Seed_Demo);
      V.World_Split := 540;
      V.Timer_Split := 540;
      V.Alarm_Split := 540;
      V.Splits_Sized := False;
      V.Detail_Scroll := 0;
      V.Table_Rows_Rect := (others => 0);
      V.Hovered_Row := 0;
      V.Pointer_X := 0;
      V.Pointer_Y := 0;
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := 0;
      V.Last_Bounds := (others => 0);
      V.Activate_Help_ID := Controls.NO_CONTROL;

      Tooltips.Clear (V.Tips);
      Init_Tables (V);
      Combo.Set_Selection (V.City_Combo, C_Def, 5); -- Paris default suggestion
      Load_Icons (V);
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

   procedure Draw_Empty_Table_State
     (C      : UI.Canvas;
      Area   : UI.Rect;
      Colors : UI.Theme;
      Icon   : in out Icons.Icon_Object;
      Title  : String;
      Detail : String)
   is
      Clip  : constant UI.Canvas := UI.With_Clip (C, Area);
      CY    : constant Natural := Area.y + (if Area.h > 88 then (Area.h - 88) / 2 else 12);
      IW    : constant Natural := 32;
      IX    : constant Natural := Area.x + (if Area.w > IW then (Area.w - IW) / 2 else 8);
      TW    : constant Natural := UI.UI_Text_Width (Title);
      DW    : constant Natural := UI.UI_Text_Width (Detail);
      TX    : constant Natural := Area.x + (if Area.w > TW then (Area.w - TW) / 2 else 8);
      DX    : constant Natural := Area.x + (if Area.w > DW then (Area.w - DW) / 2 else 8);
   begin
      if Area.w < 60 or else Area.h < 60 then
         return;
      end if;
      Icons.Draw_Icon (Clip, (IX, CY, IW, IW), Icon, Use_Tint => False);
      UI.Draw_Emphasis_Text_Transparent (Clip, TX, CY + IW + 8, Title, Colors.text);
      UI.Draw_UI_Text_Transparent
        (Clip, DX, CY + IW + 8 + UI.UI_Text_Height + 4, Detail, Colors.muted);
   end Draw_Empty_Table_State;

   procedure Draw_Sunken_Readout
     (C      : UI.Canvas;
      R      : UI.Rect;
      Colors : UI.Theme;
      Text   : String;
      Center : Boolean := True)
   is
      Big_W : constant Natural := UI.Styled_Text_Width (Text, UI.Emphasis_Face, UI.Heading_Size);
      Big_H : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
      TX    : constant Natural :=
        (if Center and then R.w > Big_W then R.x + (R.w - Big_W) / 2 else R.x + 12);
      TY    : constant Natural :=
        (if R.h > Big_H then R.y + (R.h - Big_H) / 2 else R.y + 4);
   begin
      if UI.Is_Empty (R) then
         return;
      end if;
      UI.Draw_Sunken_Box (C, R, Colors.field, Colors);
      UI.Draw_Styled_Text_Transparent
        (UI.With_Clip (C, R), TX, TY, Text, Colors.text, UI.Emphasis_Face, UI.Heading_Size);
   end Draw_Sunken_Readout;

   procedure Consume_Retained_Inputs
     (V      : in out View_State;
      Map    : in out Controls.Control_Map;
      Action : in out Host_Action)
   is
      Ignored : Boolean;
      Idx_T   : M.Timer_Count;
      Idx_A   : M.Alarm_Count;
   begin
      case V.Model.Active_Tab is
         when M.Tab_World =>
            Ignored := BR.Pull_Value (Map, B.Widget_Id (ID_WORLD_SPLIT), V.World_Split);
         when M.Tab_Timers =>
            Ignored := BR.Pull_Value (Map, B.Widget_Id (ID_TIMER_SPLIT), V.Timer_Split);
         when M.Tab_Alarms =>
            Ignored := BR.Pull_Value (Map, B.Widget_Id (ID_ALARM_SPLIT), V.Alarm_Split);
         when M.Tab_Stopwatch =>
            null;
      end case;
      Ignored := BR.Pull_Value (Map, B.Widget_Id (ID_DETAIL_SCROLL), V.Detail_Scroll);
      pragma Unreferenced (Ignored);

      if Modal_Open (V) then
         return;
      end if;

      --  World Clock buttons
      if BR.Was_Clicked (Map, B.Widget_Id (ID_WORLD_ADD)) then
         declare
            Sel   : constant Natural := Combo.Selection (V.City_Combo);
            Added : Boolean := False;
         begin
            if Sel in City_Catalog'Range then
               M.Add_City_By_Name
                 (V.Model, City_Catalog (Sel).IANA.all, City_Catalog (Sel).Short.all, Added);
               Set_Notice
                 (V,
                  (if Added then "Added " & City_Catalog (Sel).Short.all
                   else City_Catalog (Sel).Short.all & " is already listed."));
            end if;
         end;
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_WORLD_REMOVE)) then
         M.Remove_City (V.Model, V.Model.Selected_City);
         Clear_Notice (V);
      end if;

      --  Timer preset & action buttons
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_P1M)) then
         M.Add_Timer (V.Model, "1 Min Timer", 60_000, True, Idx_T);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_P5M)) then
         M.Add_Timer (V.Model, "5 Min Break", 5 * 60_000, True, Idx_T);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_P10M)) then
         M.Add_Timer (V.Model, "10 Min Timer", 10 * 60_000, True, Idx_T);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_P25M)) then
         M.Add_Timer (V.Model, "Deep Work (Pomodoro)", 25 * 60_000, True, Idx_T);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_TOGGLE)) then
         M.Toggle_Timer (V.Model, V.Model.Selected_Timer);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_RESET)) then
         M.Reset_Timer (V.Model, V.Model.Selected_Timer);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_TIMER_DELETE)) then
         M.Remove_Timer (V.Model, V.Model.Selected_Timer);
         Clear_Notice (V);
      end if;

      --  Stopwatch buttons
      if BR.Was_Clicked (Map, B.Widget_Id (ID_SW_TOGGLE)) then
         M.Stopwatch_Toggle (V.Model);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_SW_LAP)) then
         M.Stopwatch_Lap (V.Model);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_SW_RESET)) then
         M.Stopwatch_Reset (V.Model);
         Clear_Notice (V);
      end if;

      --  Alarm buttons, repeat radios, and armed checkbox
      if BR.Was_Clicked (Map, B.Widget_Id (ID_ALARM_ADD)) then
         M.Add_Alarm (V.Model, 8, 0, "Alarm", M.Repeat_Daily, True, Idx_A);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_ALARM_TOGGLE)) then
         M.Toggle_Alarm (V.Model, V.Model.Selected_Alarm);
         Clear_Notice (V);
      end if;
      if BR.Was_Clicked (Map, B.Widget_Id (ID_ALARM_DELETE)) then
         M.Remove_Alarm (V.Model, V.Model.Selected_Alarm);
         Clear_Notice (V);
      end if;
      if V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total then
         if BR.Was_Clicked (Map, B.Widget_Id (ID_ALARM_ENABLED)) then
            M.Toggle_Alarm (V.Model, V.Model.Selected_Alarm);
            Clear_Notice (V);
         end if;
         for R_Idx in 0 .. 3 loop
            if BR.Was_Clicked (Map, B.Widget_Id (ID_ALARM_REP_FIRST) + R_Idx) then
               V.Model.Alarms (V.Model.Selected_Alarm).Repeat := M.Repeat_Kind'Val (R_Idx);
               Clear_Notice (V);
            end if;
         end loop;
      end if;
      pragma Unreferenced (Action);
   end Consume_Retained_Inputs;

   procedure Draw_World_Table
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : State.UI_State;
      Map    : in out Controls.Control_Map;
      TF     : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T      : constant UI.Rect :=
        (TF.x + 1, TF.y + 1, UI.Sub_Clamp (TF.w, 2), UI.Sub_Clamp (TF.h, 2));
      H_Rect    : constant UI.Rect :=
        (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
      R_Area    : constant UI.Rect :=
        (In_T.x, In_T.y + H_Rect.h, In_T.w, UI.Sub_Clamp (In_T.h, H_Rect.h));
      Use_Wide  : constant Boolean := In_T.w >= NARROW_TABLE_W;
      Local_Off : constant Integer_32 :=
        M.Zone_Offset_Seconds (V.Model.Local_Zone, V.Model.Now_UTC);
      Right_F   : constant Tables.Column_Flags :=
        (if Use_Wide
         then [1 => False, 2 => True, 3 => False, 4 => True, 5 => True, others => False]
         else [1 => False, 2 => True, 3 => True, others => False]);

      function Title (Col : Tables.Column_Index) return String is
        (if Use_Wide then
           (case Col is
              when 1 => "City / Zone", when 2 => "Local Time", when 3 => "Date",
              when 4 => "Offset", when others => "Diff")
         else
           (case Col is
              when 1 => "City", when 2 => "Time", when others => "Diff"));
      procedure Draw_H is new Tables.Columns_Header (Title);
   begin
      if UI.Is_Empty (TF) then
         return;
      end if;
      V.Table_Rows_Rect := R_Area;
      UI.Fill_Rect (C, TF, Colors.field);
      UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
      Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);

      if Use_Wide then
         Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                 V.World_Cols_Wide, Right_Aligned => Right_F);
      else
         Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                 V.World_Cols_Narrow, Right_Aligned => Right_F);
      end if;

      for I in 1 .. V.Model.City_Total loop
         exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
         declare
            City : M.World_City renames V.Model.Cities (I);
            CDT  : constant Civil_Time.Date_Time := M.Local_Date_Time (City.Zone, V.Model.Now_UTC);
            COff : constant Integer_32 := M.Zone_Offset_Seconds (City.Zone, V.Model.Now_UTC);
            RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
            Sel  : constant Boolean := (I = V.Model.Selected_City);

            function Cell (Col : Tables.Column_Index) return String is
              (if Use_Wide then
                 (case Col is
                    when 1 => M.City_Label (City),
                    when 2 => M.Format_Time (CDT, V.Model.Use_24h, With_Seconds => False),
                    when 3 => M.Format_Date_Short (CDT),
                    when 4 => M.Format_UTC_Offset (COff),
                    when others => M.Format_Hour_Diff (COff, Local_Off))
               else
                 (case Col is
                    when 1 => M.City_Label (City),
                    when 2 => M.Format_Time (CDT, V.Model.Use_24h, With_Seconds => False),
                    when others => M.Format_Hour_Diff (COff, Local_Off)));

            function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
              (if Sel then Default
               elsif Use_Wide and then Col in 4 | 5 then Colors.muted
               elsif not Use_Wide and then Col = 3 then Colors.muted
               else Default);
            procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
         begin
            if Use_Wide then
               Draw_R (C, RBox, Colors, V.World_Cols_Wide, Sel, I = V.Hovered_Row,
                       Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
            else
               Draw_R (C, RBox, Colors, V.World_Cols_Narrow, Sel, I = V.Hovered_Row,
                       Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
            end if;
         end;
      end loop;
   end Draw_World_Table;

   procedure Draw_Timers_Table
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : State.UI_State;
      Map    : in out Controls.Control_Map;
      TF     : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T     : constant UI.Rect :=
        (TF.x + 1, TF.y + 1, UI.Sub_Clamp (TF.w, 2), UI.Sub_Clamp (TF.h, 2));
      H_Rect   : constant UI.Rect :=
        (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
      R_Area   : constant UI.Rect :=
        (In_T.x, In_T.y + H_Rect.h, In_T.w, UI.Sub_Clamp (In_T.h, H_Rect.h));
      Use_Wide : constant Boolean := In_T.w >= NARROW_TABLE_W;
      Right_F  : constant Tables.Column_Flags :=
        (if Use_Wide
         then [1 => False, 2 => True, 3 => True, 4 => False, 5 => True, others => False]
         else [1 => False, 2 => True, 3 => False, others => False]);

      function Title (Col : Tables.Column_Index) return String is
        (if Use_Wide then
           (case Col is
              when 1 => "Name", when 2 => "Remaining", when 3 => "Duration",
              when 4 => "State", when others => "Progress")
         else
           (case Col is
              when 1 => "Name", when 2 => "Left", when others => "State"));
      procedure Draw_H is new Tables.Columns_Header (Title);
   begin
      if UI.Is_Empty (TF) then
         return;
      end if;
      V.Table_Rows_Rect := R_Area;
      UI.Fill_Rect (C, TF, Colors.field);
      UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
      Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);

      if Use_Wide then
         Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                 V.Timer_Cols_Wide, Right_Aligned => Right_F);
      else
         Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                 V.Timer_Cols_Narrow, Right_Aligned => Right_F);
      end if;

      if V.Model.Timer_Total = 0 then
         Draw_Empty_Table_State
           (C, R_Area, Colors, V.Hero_Icons (Hero_Timer),
            "No timers yet", "Pick a preset above to start a countdown.");
         return;
      end if;

      for I in 1 .. V.Model.Timer_Total loop
         exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
         declare
            Tm   : M.Timer_Item renames V.Model.Timers (I);
            Pct  : constant Natural := M.Timer_Progress_Percent (Tm);
            RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
            Sel  : constant Boolean := (I = V.Model.Selected_Timer);

            function Cell (Col : Tables.Column_Index) return String is
              (if Use_Wide then
                 (case Col is
                    when 1 => M.Timer_Label (Tm),
                    when 2 => M.Format_Duration_Ms (Tm.Remaining_Ms),
                    when 3 => M.Format_Duration_Ms (Tm.Duration_Ms),
                    when 4 => M.Timer_State_Label (Tm.State),
                    when others => M.Format_Unsigned (Unsigned_64 (Pct)) & "%")
               else
                 (case Col is
                    when 1 => M.Timer_Label (Tm),
                    when 2 => M.Format_Duration_Ms (Tm.Remaining_Ms),
                    when others => M.Timer_State_Label (Tm.State)));

            function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
              (if Sel then Default
               elsif ((Use_Wide and then Col = 4) or else (not Use_Wide and then Col = 3))
                 and then Tm.State = M.Timer_Running
               then Colors.accent
               elsif ((Use_Wide and then Col = 4) or else (not Use_Wide and then Col = 3))
                 and then Tm.State = M.Timer_Done
               then Colors.danger
               elsif Use_Wide and then Col in 3 | 5 then Colors.muted
               else Default);
            procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
         begin
            if Use_Wide then
               Draw_R (C, RBox, Colors, V.Timer_Cols_Wide, Sel, I = V.Hovered_Row,
                       Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
            else
               Draw_R (C, RBox, Colors, V.Timer_Cols_Narrow, Sel, I = V.Hovered_Row,
                       Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
            end if;
         end;
      end loop;
   end Draw_Timers_Table;

   procedure Draw_Laps_Table
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : State.UI_State;
      Map    : in out Controls.Control_Map;
      TF     : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T    : constant UI.Rect :=
        (TF.x + 1, TF.y + 1, UI.Sub_Clamp (TF.w, 2), UI.Sub_Clamp (TF.h, 2));
      H_Rect  : constant UI.Rect :=
        (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
      R_Area  : constant UI.Rect :=
        (In_T.x, In_T.y + H_Rect.h, In_T.w, UI.Sub_Clamp (In_T.h, H_Rect.h));
      Right_F : constant Tables.Column_Flags :=
        [1 => True, 2 => True, 3 => True, 4 => False, others => False];

      function Title (Col : Tables.Column_Index) return String is
        (case Col is
           when 1 => "Lap #", when 2 => "Split", when 3 => "Total", when others => "Remark");
      procedure Draw_H is new Tables.Columns_Header (Title);
   begin
      if UI.Is_Empty (TF) then
         return;
      end if;
      V.Table_Rows_Rect := R_Area;
      UI.Fill_Rect (C, TF, Colors.field);
      UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
      Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);

      Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
              V.Lap_Columns, Right_Aligned => Right_F);

      if V.Model.Stopwatch.Lap_Total = 0 then
         Draw_Empty_Table_State
           (C, R_Area, Colors, V.Hero_Icons (Hero_Stopwatch),
            "No laps recorded", "Press Space to start and L to record a split.");
         return;
      end if;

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
            Draw_R (C, RBox, Colors, V.Lap_Columns, Sel, I = V.Hovered_Row,
                    Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
         end;
      end loop;
   end Draw_Laps_Table;

   procedure Draw_Alarms_Table
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : State.UI_State;
      Map    : in out Controls.Control_Map;
      TF     : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T     : constant UI.Rect :=
        (TF.x + 1, TF.y + 1, UI.Sub_Clamp (TF.w, 2), UI.Sub_Clamp (TF.h, 2));
      H_Rect   : constant UI.Rect :=
        (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
      R_Area   : constant UI.Rect :=
        (In_T.x, In_T.y + H_Rect.h, In_T.w, UI.Sub_Clamp (In_T.h, H_Rect.h));
      Use_Wide : constant Boolean := In_T.w >= NARROW_TABLE_W;
      Right_F  : constant Tables.Column_Flags := [others => False];

      function Title (Col : Tables.Column_Index) return String is
        (if Use_Wide then
           (case Col is
              when 1 => "Time", when 2 => "Label", when 3 => "Repeat", when others => "Status")
         else
           (case Col is
              when 1 => "Time", when 2 => "Label", when others => "Status"));
      procedure Draw_H is new Tables.Columns_Header (Title);
   begin
      if UI.Is_Empty (TF) then
         return;
      end if;
      V.Table_Rows_Rect := R_Area;
      UI.Fill_Rect (C, TF, Colors.field);
      UI.Stroke_Rect (C, TF, Colors.shadow, Colors.highlight);
      Controls.Add_Surface (Map, ID_TABLE_SURFACE, R_Area);

      if Use_Wide then
         Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                 V.Alarm_Cols_Wide, Right_Aligned => Right_F);
      else
         Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                 V.Alarm_Cols_Narrow, Right_Aligned => Right_F);
      end if;

      if V.Model.Alarm_Total = 0 then
         Draw_Empty_Table_State
           (C, R_Area, Colors, V.Hero_Icons (Hero_Alarm),
            "No alarms scheduled", "Click New Alarm or press N to add one.");
         return;
      end if;

      for I in 1 .. V.Model.Alarm_Total loop
         exit when (I - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
         declare
            A    : M.Alarm_Item renames V.Model.Alarms (I);
            RBox : constant UI.Rect := (R_Area.x, R_Area.y + (I - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
            Sel  : constant Boolean := (I = V.Model.Selected_Alarm);

            function Cell (Col : Tables.Column_Index) return String is
              (if Use_Wide then
                 (case Col is
                    when 1 => M.Format_Hour_Min (A.Hour, A.Minute, V.Model.Use_24h),
                    when 2 => M.Alarm_Label (A),
                    when 3 => M.Repeat_Label (A.Repeat),
                    when others => (if A.Enabled then "Armed" else "Off"))
               else
                 (case Col is
                    when 1 => M.Format_Hour_Min (A.Hour, A.Minute, V.Model.Use_24h),
                    when 2 => M.Alarm_Label (A),
                    when others => (if A.Enabled then "Armed" else "Off")));

            function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
              (if Sel then Default
               elsif ((Use_Wide and then Col = 4) or else (not Use_Wide and then Col = 3))
                 and then A.Enabled
               then Colors.accent
               elsif not A.Enabled then Colors.muted
               else Default);
            procedure Draw_R is new Tables.Draw_Columns_Row (Cell, Ink);
         begin
            if Use_Wide then
               Draw_R (C, RBox, Colors, V.Alarm_Cols_Wide, Sel, I = V.Hovered_Row,
                       Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
            else
               Draw_R (C, RBox, Colors, V.Alarm_Cols_Narrow, Sel, I = V.Hovered_Row,
                       Right_Aligned => Right_F, Tips => V.Tips'Unchecked_Access);
            end if;
         end;
      end loop;
   end Draw_Alarms_Table;

   procedure Render
     (V       : aliased in out View_State;
      C       : UI.Canvas;
      UI_St   : in out State.UI_State;
      Map     : in out Controls.Control_Map;
      Bounds  : UI.Rect;
      Damage  : UI.Rect;
      Colors  : UI.Theme;
      Action  : out Host_Action)
   is
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Shell_Rect  : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w, UI.Sub_Clamp (Bounds.h, Menu_Rect.h));
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      City_Def    : constant Combo.Model := City_Combo_Model;
      City_W      : constant B.Extent :=
        B.Extent (Natural'Min (220, Combo.Preferred_Width (City_Def, Min_Width => 160)));
      Shell_Pad   : constant B.Extent := (if Bounds.w < 760 then Metrics.Space_S else Metrics.Space_M);
      Inner_W     : constant Natural := UI.Sub_Clamp (Shell_Rect.w, 2 * Natural (Shell_Pad));
      Min_Left    : constant B.Extent := 340;
      Min_Right   : constant B.Extent := 310;
      Hero_H      : constant B.Extent :=
        B.Extent (UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size) + UI.UI_Text_Height + 6);
      Modal_Now   : Boolean;

      function Clamped_Split (Pos : Natural) return Natural is
         Max_Left : constant Natural :=
           Natural'Max (Natural (Min_Left), UI.Sub_Clamp (Inner_W, Natural (Min_Right) + 7));
      begin
         if Pos = 0 then
            return Natural'Min (Max_Left, (Inner_W * 59) / 100);
         end if;
         return Natural'Max (Natural (Min_Left), Natural'Min (Max_Left, Pos));
      end Clamped_Split;
   begin
      Action := Action_None;
      V.Last_Bounds := Bounds;
      V.Table_Rows_Rect := (others => 0);

      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      --  Consume retained split/scroll drags and button clicks before clearing Map.
      Consume_Retained_Inputs (V, Map, Action);
      Controls.Clear (Map);
      Tooltips.Clear (V.Tips);
      UI.Fill_Rect (C, Bounds, Colors.face);

      if Bounds.w < 320 or else Bounds.h < 220 then
         return;
      end if;

      if not V.Splits_Sized and then Inner_W > Natural (Min_Left + Min_Right) then
         declare
            S_Pos : constant Natural := (Inner_W * 59) / 100;
         begin
            V.World_Split := S_Pos;
            V.Timer_Split := S_Pos;
            V.Alarm_Split := S_Pos;
            V.Splits_Sized := True;
         end;
      end if;

      -------------------------------------------------------------------------
      --  Build Canonical CuBit.UI.Boxes Layout Tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Shell_Pad, Spacing => Metrics.Space_S);

         --  1. Top Wall-Clock Hero Banner (Isometric clock + Digital Time + 12h/24h + Sync)
         B.Begin_Panel (V.Layout, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
            B.Begin_Row
              (V.Layout, Spacing => Metrics.Space_M, Align => B.Align_Center,
               Width_Growth => B.Fill);
               B.Add_Icon (V.Layout, Hero_Slot (Hero_Clock), Edge => 32);
               B.Add_Block
                 (V.Layout, ID_HERO_CLOCK,
                  B.Expand_Hint (Minimum => 180),
                  B.Fixed_Hint (Hero_H));

               B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_End);
                  B.Begin_Row (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center);
                     B.Add_Segmented
                       (V.Layout, "12h|24h",
                        Selected_Index => (if V.Model.Use_24h then 1 else 0),
                        First_Id       => B.Widget_Id (ID_FMT_FIRST));
                     B.Add_Context_Help
                       (V.Layout, B.Widget_Id (ID_HELP_SYNC),
                        Title => "Wall-Clock Sync",
                        Text  => "How CuBit keeps system time accurate." & ASCII.LF
                                 & "NTS Verified uses cryptographic Network Time Security so clocks "
                                 & "cannot be spoofed on the network. SNTP syncs over standard NTP; "
                                 & "RTC Only tracks the local hardware clock until network sync completes.");
                  B.End_Box (V.Layout);

                  if V.Model.Quality = M.Quality_Unknown then
                     B.Add_Badge (V.Layout, "Unsynced", B.Badge_Danger);
                  else
                     B.Add_Label (V.Layout, M.Quality_Label (V.Model.Quality), B.Muted_Text);
                  end if;
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         --  2. Mode Navigation Toolbar with CuBit Isometric Icons + Copy Action
         B.Begin_Toolbar
           (V.Layout, Spacing => Metrics.Space_S,
            Pad_X => Metrics.Space_S, Pad_Y => Metrics.Space_XS + 2);
            B.Begin_Flow_Row
              (V.Layout, Spacing => Metrics.Space_XS, Row_Spacing => Metrics.Space_XS,
               Align => B.Align_Center, Width_Growth => B.Fill);
               BR.Add_Icon_Button
                 (V.Layout, "World Clock", B.Widget_Id (ID_TAB_FIRST),
                  Icon_Slot => Small_Slot (Icon_World),
                  Icon_Size => 16,
                  Selected  => V.Model.Active_Tab = M.Tab_World);
               BR.Add_Icon_Button
                 (V.Layout, "Timers", B.Widget_Id (ID_TAB_FIRST) + 1,
                  Icon_Slot => Small_Slot (Icon_Timer),
                  Icon_Size => 16,
                  Selected  => V.Model.Active_Tab = M.Tab_Timers);
               BR.Add_Icon_Button
                 (V.Layout, "Stopwatch", B.Widget_Id (ID_TAB_FIRST) + 2,
                  Icon_Slot => Small_Slot (Icon_Stopwatch),
                  Icon_Size => 16,
                  Selected  => V.Model.Active_Tab = M.Tab_Stopwatch);
               BR.Add_Icon_Button
                 (V.Layout, "Alarms", B.Widget_Id (ID_TAB_FIRST) + 3,
                  Icon_Slot => Small_Slot (Icon_Alarm),
                  Icon_Size => 16,
                  Selected  => V.Model.Active_Tab = M.Tab_Alarms);
            B.End_Box (V.Layout);

            BR.Add_Icon_Button
              (V.Layout, "Copy", B.Widget_Id (ID_BTN_COPY),
               Icon_Slot => Small_Slot (Icon_Copy),
               Icon_Size => 16,
               Shortcut  => CHORD_COPY);
         B.End_Box (V.Layout);

         --  3. Active Tab Workspace
         case V.Model.Active_Tab is
            -------------------------------------------------------------------
            --  TAB 1: WORLD CLOCK
            -------------------------------------------------------------------
            when M.Tab_World =>
               B.Begin_Split
                 (V.Layout, B.Widget_Id (ID_WORLD_SPLIT),
                  Position     => Clamped_Split (V.World_Split),
                  Vertical     => True,
                  Min_First    => Min_Left,
                  Min_Second   => Min_Right,
                  Divider_Size => 7);

                  B.Begin_Section
                    (V.Layout, "World Clocks",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                     Height_Growth => B.Fill);
                     B.Begin_Flow_Row
                       (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                        Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Block
                          (V.Layout, ID_CITY_SLOT,
                           B.Fixed_Hint (City_W),
                           B.Fixed_Hint (Metrics.Default_Input_Height));
                        BR.Add_Button
                          (V.Layout, "Add City", B.Widget_Id (ID_WORLD_ADD),
                           Tone => B.Button_Accent);
                        BR.Add_Button
                          (V.Layout, "Remove", B.Widget_Id (ID_WORLD_REMOVE),
                           Tone     => B.Button_Danger,
                           Enabled  => V.Model.City_Total > 1
                                       and then V.Model.Selected_City in 1 .. V.Model.City_Total,
                           Shortcut => CHORD_DEL);
                     B.End_Box (V.Layout);

                     B.Add_Block
                       (V.Layout, ID_TABLE_AREA,
                        B.Expand_Hint (Minimum => 180),
                        B.Expand_Hint (Minimum => 100),
                        Scrolls => True);
                  B.End_Box (V.Layout);

                  B.Begin_Section
                    (V.Layout, "Zone Details",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                     Height_Growth => B.Fill);
                     B.Begin_Scroll
                       (V.Layout, B.Widget_Id (ID_DETAIL_SCROLL),
                        Scroll_Y      => V.Detail_Scroll,
                        Min_Height    => 100,
                        Padding       => 0,
                        Spacing       => Metrics.Space_S,
                        Width_Growth  => B.Fill,
                        Height_Growth => B.Fill);
                        if V.Model.Selected_City in 1 .. V.Model.City_Total then
                           declare
                              City      : M.World_City renames V.Model.Cities (V.Model.Selected_City);
                              CDT       : constant Civil_Time.Date_Time :=
                                M.Local_Date_Time (City.Zone, V.Model.Now_UTC);
                              COff      : constant Integer_32 :=
                                M.Zone_Offset_Seconds (City.Zone, V.Model.Now_UTC);
                              Local_Off : constant Integer_32 :=
                                M.Zone_Offset_Seconds (V.Model.Local_Zone, V.Model.Now_UTC);
                           begin
                              B.Begin_Row
                                (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                                 Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Hero_Slot (Hero_World), Edge => 32);
                                 B.Begin_Column
                                   (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                                    B.Add_Wrapping_Label (V.Layout, M.City_Label (City), B.Heading_Text);
                                    B.Add_Label
                                      (V.Layout, M.Format_Hour_Diff (COff, Local_Off), B.Muted_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              B.Add_Block
                                (V.Layout, ID_DETAIL_CLOCK,
                                 B.Expand_Hint (Minimum => 140),
                                 B.Fixed_Hint (52));

                              B.Add_Separator (V.Layout);

                              B.Begin_Form
                                (V.Layout, Row_Spacing => Metrics.Space_XS,
                                 Label_Gap => Metrics.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Zone", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label
                                      (V.Layout, Time_Zones.Name (City.Zone), B.Code_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Date", Label_Style => B.Muted_Text);
                                    B.Add_Wrapping_Label
                                      (V.Layout,
                                       M.Format_Date_Short (CDT) & ", "
                                       & M.Format_Unsigned (Unsigned_64 (CDT.Year)),
                                       B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Offset", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, M.Format_UTC_Offset (COff), B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Relative", Label_Style => B.Muted_Text);
                                    B.Add_Label
                                      (V.Layout, M.Format_Hour_Diff (COff, Local_Off), B.Body_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);
                           end;
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

            -------------------------------------------------------------------
            --  TAB 2: TIMERS
            -------------------------------------------------------------------
            when M.Tab_Timers =>
               B.Begin_Split
                 (V.Layout, B.Widget_Id (ID_TIMER_SPLIT),
                  Position     => Clamped_Split (V.Timer_Split),
                  Vertical     => True,
                  Min_First    => Min_Left,
                  Min_Second   => Min_Right,
                  Divider_Size => 7);

                  B.Begin_Section
                    (V.Layout, "Timers",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                     Height_Growth => B.Fill);
                     B.Begin_Flow_Row
                       (V.Layout, Spacing => Metrics.Space_XS, Row_Spacing => Metrics.Space_XS,
                        Align => B.Align_Center, Width_Growth => B.Fill);
                        BR.Add_Button (V.Layout, "+1m", B.Widget_Id (ID_TIMER_P1M));
                        BR.Add_Button (V.Layout, "+5m", B.Widget_Id (ID_TIMER_P5M));
                        BR.Add_Button (V.Layout, "+10m", B.Widget_Id (ID_TIMER_P10M));
                        BR.Add_Button (V.Layout, "+25m", B.Widget_Id (ID_TIMER_P25M));
                        B.Add_Context_Help
                          (V.Layout, B.Widget_Id (ID_HELP_TIMERS),
                           Title => "Concurrent Timers",
                           Text  => "Run multiple countdown timers at once." & ASCII.LF
                                    & "Timers advance from the monotonic kernel clock so wall-clock "
                                    & "adjustments never skew a countdown. Finished timers raise a "
                                    & "desktop alert and emit a CCL clock event.");
                     B.End_Box (V.Layout);

                     B.Add_Block
                       (V.Layout, ID_TABLE_AREA,
                        B.Expand_Hint (Minimum => 180),
                        B.Expand_Hint (Minimum => 100),
                        Scrolls => True);
                  B.End_Box (V.Layout);

                  B.Begin_Section
                    (V.Layout, "Active Timer",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                     Height_Growth => B.Fill);
                     if V.Model.Selected_Timer in 1 .. V.Model.Timer_Total then
                        declare
                           Tm      : M.Timer_Item renames V.Model.Timers (V.Model.Selected_Timer);
                           Pct     : constant Natural := M.Timer_Progress_Percent (Tm);
                           Elapsed : constant Unsigned_64 :=
                             (if Tm.Duration_Ms >= Tm.Remaining_Ms
                              then Tm.Duration_Ms - Tm.Remaining_Ms else 0);
                           Fin_UTC : constant Integer_64 :=
                             V.Model.Now_UTC + Integer_64 ((Tm.Remaining_Ms + 999) / 1_000);
                           Fin_DT  : constant Civil_Time.Date_Time :=
                             M.Local_Date_Time (V.Model.Local_Zone, Fin_UTC);
                           Tog_L   : constant String :=
                             (if Tm.State = M.Timer_Running then "Pause" else "Start");
                        begin
                           B.Begin_Scroll
                             (V.Layout, B.Widget_Id (ID_DETAIL_SCROLL),
                              Scroll_Y      => V.Detail_Scroll,
                              Min_Height    => 100,
                              Padding       => 0,
                              Spacing       => Metrics.Space_S,
                              Width_Growth  => B.Fill,
                              Height_Growth => B.Fill);
                              B.Begin_Row
                                (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                                 Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Hero_Slot (Hero_Timer), Edge => 32);
                                 B.Begin_Column
                                   (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                                    B.Add_Wrapping_Label (V.Layout, M.Timer_Label (Tm), B.Heading_Text);
                                    if Tm.State = M.Timer_Done then
                                       B.Add_Badge (V.Layout, "Expired", B.Badge_Danger);
                                    elsif Tm.State = M.Timer_Paused then
                                       B.Add_Badge (V.Layout, "Paused", B.Badge_Neutral);
                                    else
                                       B.Add_Label
                                         (V.Layout, M.Timer_State_Label (Tm.State), B.Muted_Text);
                                    end if;
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              B.Add_Block
                                (V.Layout, ID_DETAIL_CLOCK,
                                 B.Expand_Hint (Minimum => 140),
                                 B.Fixed_Hint (46));

                              B.Add_Block
                                (V.Layout, ID_TIMER_PROGRESS,
                                 B.Expand_Hint (Minimum => 140),
                                 B.Fixed_Hint (16));

                              B.Add_Separator (V.Layout);

                              B.Begin_Form
                                (V.Layout, Row_Spacing => Metrics.Space_XS,
                                 Label_Gap => Metrics.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Duration", Label_Style => B.Muted_Text);
                                    B.Add_Label
                                      (V.Layout, M.Format_Duration_Ms (Tm.Duration_Ms), B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Elapsed", Label_Style => B.Muted_Text);
                                    B.Add_Label
                                      (V.Layout, M.Format_Duration_Ms (Elapsed), B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Progress", Label_Style => B.Muted_Text);
                                    B.Add_Label
                                      (V.Layout, M.Format_Unsigned (Unsigned_64 (Pct)) & "%",
                                       B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Finishes", Label_Style => B.Muted_Text);
                                    B.Add_Label
                                      (V.Layout,
                                       (if Tm.State = M.Timer_Running
                                        then M.Format_Time (Fin_DT, V.Model.Use_24h)
                                        else "-"),
                                       (if Tm.State = M.Timer_Running
                                        then B.Body_Text else B.Muted_Text));
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);

                           B.Add_Separator (V.Layout);
                           B.Begin_Action_Bar
                             (V.Layout, Spacing => Metrics.Space_XS, Trailing => False);
                              BR.Add_Button
                                (V.Layout, Tog_L, B.Widget_Id (ID_TIMER_TOGGLE),
                                 Tone     => (if Tm.State = M.Timer_Running
                                              then B.Button_Normal else B.Button_Accent),
                                 Shortcut => CHORD_SPACE);
                              BR.Add_Button
                                (V.Layout, "Reset", B.Widget_Id (ID_TIMER_RESET),
                                 Shortcut => CHORD_RESET);
                              BR.Add_Icon_Button
                                (V.Layout, "Delete", B.Widget_Id (ID_TIMER_DELETE),
                                 Icon_Slot => Small_Slot (Icon_Trash),
                                 Icon_Size => 16,
                                 Tone => B.Button_Danger);
                           B.End_Box (V.Layout);
                        end;
                     else
                        B.Begin_Scroll
                          (V.Layout, B.Widget_Id (ID_DETAIL_SCROLL),
                           Scroll_Y      => V.Detail_Scroll,
                           Min_Height    => 100,
                           Padding       => Metrics.Space_S,
                           Spacing       => Metrics.Space_S,
                           Width_Growth  => B.Fill,
                           Height_Growth => B.Fill);
                           B.Add_Icon (V.Layout, Hero_Slot (Hero_Timer), Edge => 32);
                           B.Add_Wrapping_Label
                             (V.Layout, "Choose a preset on the left to start a new timer.",
                              B.Muted_Text);
                        B.End_Box (V.Layout);
                     end if;
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

            -------------------------------------------------------------------
            --  TAB 3: STOPWATCH
            -------------------------------------------------------------------
            when M.Tab_Stopwatch =>
               declare
                  Tog_L     : constant String :=
                    (if V.Model.Stopwatch.Running then "Pause" else "Start");
                  Is_Paused : constant Boolean :=
                    not V.Model.Stopwatch.Running and then V.Model.Stopwatch.Elapsed_Us > 0;
                  Can_Lap   : constant Boolean :=
                    V.Model.Stopwatch.Running or else V.Model.Stopwatch.Elapsed_Us > 0;
                  Can_Reset : constant Boolean :=
                    V.Model.Stopwatch.Elapsed_Us > 0 or else V.Model.Stopwatch.Lap_Total > 0;
               begin
                  B.Begin_Column
                    (V.Layout, Spacing => Metrics.Space_S,
                     Width_Growth => B.Fill, Height_Growth => B.Fill);

                     B.Begin_Section
                       (V.Layout, "Stopwatch",
                        Padding => Metrics.Space_S, Spacing => Metrics.Space_S);
                        B.Begin_Row
                          (V.Layout, Spacing => Metrics.Space_M, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Icon (V.Layout, Hero_Slot (Hero_Stopwatch), Edge => 32);
                           B.Add_Block
                             (V.Layout, ID_SW_DISPLAY,
                              B.Expand_Hint (Minimum => 180),
                              B.Fixed_Hint (48));
                           if Is_Paused then
                              B.Add_Badge (V.Layout, "Paused", B.Badge_Neutral);
                           elsif V.Model.Stopwatch.Running then
                              B.Add_Label (V.Layout, "Running", B.Muted_Text);
                           else
                              B.Add_Label (V.Layout, "Ready", B.Muted_Text);
                           end if;
                        B.End_Box (V.Layout);

                        B.Begin_Flow_Row
                          (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                           Align => B.Align_Center, Width_Growth => B.Fill);
                           BR.Add_Button
                             (V.Layout, Tog_L, B.Widget_Id (ID_SW_TOGGLE),
                              Tone     => (if V.Model.Stopwatch.Running
                                           then B.Button_Normal else B.Button_Accent),
                              Shortcut => CHORD_SPACE);
                           BR.Add_Button
                             (V.Layout, "Lap", B.Widget_Id (ID_SW_LAP),
                              Enabled  => Can_Lap,
                              Shortcut => CHORD_LAP);
                           BR.Add_Button
                             (V.Layout, "Reset", B.Widget_Id (ID_SW_RESET),
                              Enabled  => Can_Reset,
                              Shortcut => CHORD_RESET);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     B.Begin_Section
                       (V.Layout, "Recorded Laps",
                        Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                        Height_Growth => B.Fill);
                        B.Add_Block
                          (V.Layout, ID_TABLE_AREA,
                           B.Expand_Hint (Minimum => 180),
                           B.Expand_Hint (Minimum => 100),
                           Scrolls => True);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               end;

            -------------------------------------------------------------------
            --  TAB 4: ALARMS
            -------------------------------------------------------------------
            when M.Tab_Alarms =>
               B.Begin_Split
                 (V.Layout, B.Widget_Id (ID_ALARM_SPLIT),
                  Position     => Clamped_Split (V.Alarm_Split),
                  Vertical     => True,
                  Min_First    => Min_Left,
                  Min_Second   => Min_Right,
                  Divider_Size => 7);

                  B.Begin_Section
                    (V.Layout, "Alarms",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                     Height_Growth => B.Fill);
                     B.Begin_Flow_Row
                       (V.Layout, Spacing => Metrics.Space_XS, Row_Spacing => Metrics.Space_XS,
                        Align => B.Align_Center, Width_Growth => B.Fill);
                        BR.Add_Button
                          (V.Layout, "New Alarm", B.Widget_Id (ID_ALARM_ADD),
                           Tone     => B.Button_Accent,
                           Shortcut => CHORD_NEW);
                        BR.Add_Button
                          (V.Layout, "Toggle", B.Widget_Id (ID_ALARM_TOGGLE),
                           Enabled  => V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total,
                           Shortcut => CHORD_SPACE);
                        BR.Add_Icon_Button
                          (V.Layout, "Delete", B.Widget_Id (ID_ALARM_DELETE),
                           Icon_Slot => Small_Slot (Icon_Trash),
                           Icon_Size => 16,
                           Tone      => B.Button_Danger,
                           Enabled   => V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total,
                           Shortcut  => CHORD_DEL);
                        B.Add_Context_Help
                          (V.Layout, B.Widget_Id (ID_HELP_ALARMS),
                           Title => "Recurring Alarms",
                           Text  => "Alarms follow your local system time zone." & ASCII.LF
                                    & "When an armed alarm matches the current weekday and minute, "
                                    & "Clock raises a desktop alert and emits a CCL event on "
                                    & "com.cubit-os.clock.events. One-time alarms disarm automatically.");
                     B.End_Box (V.Layout);

                     B.Add_Block
                       (V.Layout, ID_TABLE_AREA,
                        B.Expand_Hint (Minimum => 180),
                        B.Expand_Hint (Minimum => 100),
                        Scrolls => True);
                  B.End_Box (V.Layout);

                  B.Begin_Section
                    (V.Layout, "Alarm Settings",
                     Padding => Metrics.Space_S, Spacing => Metrics.Space_S,
                     Height_Growth => B.Fill);
                     B.Begin_Scroll
                       (V.Layout, B.Widget_Id (ID_DETAIL_SCROLL),
                        Scroll_Y      => V.Detail_Scroll,
                        Min_Height    => 100,
                        Padding       => 0,
                        Spacing       => Metrics.Space_S,
                        Width_Growth  => B.Fill,
                        Height_Growth => B.Fill);
                        if V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total then
                           declare
                              A : M.Alarm_Item renames V.Model.Alarms (V.Model.Selected_Alarm);
                           begin
                              B.Begin_Row
                                (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                                 Width_Growth => B.Fill);
                                 B.Add_Icon (V.Layout, Hero_Slot (Hero_Alarm), Edge => 32);
                                 B.Begin_Column
                                   (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                                    B.Add_Wrapping_Label (V.Layout, M.Alarm_Label (A), B.Heading_Text);
                                    B.Add_Label
                                      (V.Layout,
                                       (if A.Enabled then "Armed" else "Off"),
                                       B.Muted_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              B.Add_Block
                                (V.Layout, ID_DETAIL_CLOCK,
                                 B.Expand_Hint (Minimum => 140),
                                 B.Fixed_Hint (52));

                              B.Add_Separator (V.Layout);

                              B.Begin_Form
                                (V.Layout, Row_Spacing => Metrics.Space_S,
                                 Label_Gap => Metrics.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Hour", Label_Style => B.Muted_Text);
                                    B.Add_Spinner
                                      (V.Layout,
                                       Format_Hour_Spinner (A.Hour, V.Model.Use_24h),
                                       B.Widget_Id (ID_ALARM_HR_SPIN),
                                       Width           => 128,
                                       Accessible_Name => "Alarm hour");
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "Minute", Label_Style => B.Muted_Text);
                                    B.Add_Spinner
                                      (V.Layout,
                                       ":" & Two_Digit (A.Minute),
                                       B.Widget_Id (ID_ALARM_MIN_SPIN),
                                       Width           => 128,
                                       Accessible_Name => "Alarm minute");
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "Repeat", Label_Style => B.Muted_Text);
                                    B.Begin_Flow_Row
                                      (V.Layout, Spacing => Metrics.Space_S,
                                       Row_Spacing => Metrics.Space_XS);
                                       B.Add_Radio
                                         (V.Layout, "Once", A.Repeat = M.Repeat_Once,
                                          B.Widget_Id (ID_ALARM_REP_FIRST));
                                       B.Add_Radio
                                         (V.Layout, "Daily", A.Repeat = M.Repeat_Daily,
                                          B.Widget_Id (ID_ALARM_REP_FIRST) + 1);
                                       B.Add_Radio
                                         (V.Layout, "Weekdays", A.Repeat = M.Repeat_Weekdays,
                                          B.Widget_Id (ID_ALARM_REP_FIRST) + 2);
                                       B.Add_Radio
                                         (V.Layout, "Weekends", A.Repeat = M.Repeat_Weekends,
                                          B.Widget_Id (ID_ALARM_REP_FIRST) + 3);
                                    B.End_Box (V.Layout);
                                 B.End_Box (V.Layout);

                                 B.Begin_Form_Row (V.Layout, "State", Label_Style => B.Muted_Text);
                                    B.Add_Checkbox
                                      (V.Layout, "Armed", A.Enabled,
                                       B.Widget_Id (ID_ALARM_ENABLED));
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);
                           end;
                        else
                           B.Add_Icon (V.Layout, Hero_Slot (Hero_Alarm), Edge => 32);
                           B.Add_Wrapping_Label
                             (V.Layout, "Click New Alarm or press N to schedule an alarm.",
                              B.Muted_Text);
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
         end case;

         --  4. Quiet Bottom Status Bar
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Shell_Rect);
      BR.Clamp_Scroll (V.Layout, B.Widget_Id (ID_DETAIL_SCROLL), V.Detail_Scroll);

      -------------------------------------------------------------------------
      --  Paint Arranged Boxes Tree & Immediate-Mode Widget Feedback
      -------------------------------------------------------------------------
      Modal_Now := Modal_Open (V);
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
         Idle_St : State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Now then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      if not Modal_Now then
         --  12h / 24h segmented control
         if BR.Activated (V.Layout, B.Widget_Id (ID_FMT_FIRST)) then
            V.Model.Use_24h := (BR.Value_Of (V.Layout, B.Widget_Id (ID_FMT_FIRST)) = 1);
            Action := Action_Save_Prefs;
            State.Request_Followup_Render (UI_St);
         end if;

         --  Mode navigation icon buttons
         for T_Idx in 0 .. 3 loop
            if BR.Activated (V.Layout, B.Widget_Id (ID_TAB_FIRST) + T_Idx) then
               Switch_Tab (V, M.Tab_Kind'Val (T_Idx));
               State.Request_Followup_Render (UI_St);
            end if;
         end loop;

         --  Copy toolbar button
         if BR.Activated (V.Layout, B.Widget_Id (ID_BTN_COPY)) then
            Action := Action_Copy_Summary;
            State.Request_Followup_Render (UI_St);
         end if;

         --  Delete icon buttons (Timers & Alarms)
         if BR.Activated (V.Layout, B.Widget_Id (ID_TIMER_DELETE)) then
            M.Remove_Timer (V.Model, V.Model.Selected_Timer);
            Clear_Notice (V);
            State.Request_Followup_Render (UI_St);
         end if;
         if BR.Activated (V.Layout, B.Widget_Id (ID_ALARM_DELETE)) then
            M.Remove_Alarm (V.Model, V.Model.Selected_Alarm);
            Clear_Notice (V);
            State.Request_Followup_Render (UI_St);
         end if;

         --  Alarm hour / minute spinners
         if V.Model.Active_Tab = M.Tab_Alarms
           and then V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total
         then
            declare
               A      : M.Alarm_Item renames V.Model.Alarms (V.Model.Selected_Alarm);
               H_Step : constant Widgets.Spinner_Step :=
                 BR.Spinner_Step_Of (V.Layout, B.Widget_Id (ID_ALARM_HR_SPIN));
               M_Step : constant Widgets.Spinner_Step :=
                 BR.Spinner_Step_Of (V.Layout, B.Widget_Id (ID_ALARM_MIN_SPIN));
            begin
               if H_Step = Widgets.Step_Up then
                  A.Hour := (A.Hour + 1) mod 24;
                  State.Request_Followup_Render (UI_St);
               elsif H_Step = Widgets.Step_Down then
                  A.Hour := (A.Hour + 23) mod 24;
                  State.Request_Followup_Render (UI_St);
               end if;
               if M_Step = Widgets.Step_Up then
                  A.Minute := (A.Minute + 5) mod 60;
                  State.Request_Followup_Render (UI_St);
               elsif M_Step = Widgets.Step_Down then
                  A.Minute := (A.Minute + 55) mod 60;
                  State.Request_Followup_Render (UI_St);
               end if;
            end;
         end if;
      end if;

      -------------------------------------------------------------------------
      --  Paint Custom Canvas Blocks (Hero Clock, Detail Clocks, Progress, Tables)
      -------------------------------------------------------------------------
      --  Hero digital clock block
      declare
         HR       : constant UI.Rect := B.Bounds (V.Layout, ID_HERO_CLOCK);
         DT       : constant Civil_Time.Date_Time :=
           M.Local_Date_Time (V.Model.Local_Zone, V.Model.Now_UTC);
         Off      : constant Integer_32 :=
           M.Zone_Offset_Seconds (V.Model.Local_Zone, V.Model.Now_UTC);
         Time_Str : constant String := M.Format_Time (DT, V.Model.Use_24h, With_Seconds => True);
         Sub_Str  : constant String :=
           M.Format_Date_Full (DT) & "  ·  "
           & (if V.Model.City_Total >= 1
              then M.City_Label (V.Model.Cities (1))
              else Time_Zones.Name (V.Model.Local_Zone))
           & " (" & M.Format_UTC_Offset (Off) & ")";
         Big_H    : constant Natural := UI.Styled_Line_Height (UI.Emphasis_Face, UI.Heading_Size);
      begin
         if not UI.Is_Empty (HR) then
            UI.Draw_Styled_Text_Transparent
              (UI.With_Clip (C, HR), HR.x, HR.y, Time_Str, Colors.text,
               UI.Emphasis_Face, UI.Heading_Size);
            UI.Draw_UI_Text_Transparent
              (UI.With_Clip (C, HR), HR.x, HR.y + Big_H + 2,
               UI.Fit_UI_Text (Sub_Str, HR.w), Colors.muted);
         end if;
      end;

      --  Active tab custom blocks & tables
      declare
         Table_R : constant UI.Rect := B.Bounds (V.Layout, ID_TABLE_AREA);
         Idle_St : State.UI_State;
         Tbl_UI  : constant State.UI_State := (if Modal_Now then Idle_St else UI_St);
      begin
         case V.Model.Active_Tab is
            when M.Tab_World =>
               Draw_World_Table (V, C, Tbl_UI, Map, Table_R, Bounds, Colors);
               if V.Model.Selected_City in 1 .. V.Model.City_Total then
                  declare
                     City : M.World_City renames V.Model.Cities (V.Model.Selected_City);
                     CDT  : constant Civil_Time.Date_Time :=
                       M.Local_Date_Time (City.Zone, V.Model.Now_UTC);
                     DR   : constant UI.Rect := B.Bounds (V.Layout, ID_DETAIL_CLOCK);
                  begin
                     Draw_Sunken_Readout
                       (BR.Clipped_Canvas (C, V.Layout, ID_DETAIL_CLOCK), DR, Colors,
                        M.Format_Time (CDT, V.Model.Use_24h, With_Seconds => True),
                        Center => True);
                  end;
               end if;

            when M.Tab_Timers =>
               Draw_Timers_Table (V, C, Tbl_UI, Map, Table_R, Bounds, Colors);
               if V.Model.Selected_Timer in 1 .. V.Model.Timer_Total then
                  declare
                     Tm : M.Timer_Item renames V.Model.Timers (V.Model.Selected_Timer);
                     DR : constant UI.Rect := B.Bounds (V.Layout, ID_DETAIL_CLOCK);
                     PR : constant UI.Rect := B.Bounds (V.Layout, ID_TIMER_PROGRESS);
                  begin
                     Draw_Sunken_Readout
                       (BR.Clipped_Canvas (C, V.Layout, ID_DETAIL_CLOCK), DR, Colors,
                        M.Format_Duration_Ms (Tm.Remaining_Ms),
                        Center => True);
                     if not UI.Is_Empty (PR) then
                        UI.Draw_Progress_Bar
                          (BR.Clipped_Canvas (C, V.Layout, ID_TIMER_PROGRESS),
                           PR, Colors, 0, 100, M.Timer_Progress_Percent (Tm));
                     end if;
                  end;
               end if;

            when M.Tab_Stopwatch =>
               Draw_Laps_Table (V, C, Tbl_UI, Map, Table_R, Bounds, Colors);
               Draw_Sunken_Readout
                 (C, B.Bounds (V.Layout, ID_SW_DISPLAY), Colors,
                  M.Format_Stopwatch_Us (V.Model.Stopwatch.Elapsed_Us),
                  Center => False);

            when M.Tab_Alarms =>
               Draw_Alarms_Table (V, C, Tbl_UI, Map, Table_R, Bounds, Colors);
               if V.Model.Selected_Alarm in 1 .. V.Model.Alarm_Total then
                  declare
                     A  : M.Alarm_Item renames V.Model.Alarms (V.Model.Selected_Alarm);
                     DR : constant UI.Rect := B.Bounds (V.Layout, ID_DETAIL_CLOCK);
                  begin
                     Draw_Sunken_Readout
                       (BR.Clipped_Canvas (C, V.Layout, ID_DETAIL_CLOCK), DR, Colors,
                        M.Format_Hour_Min (A.Hour, A.Minute, V.Model.Use_24h),
                        Center => True);
                  end;
               end if;
         end case;
      end;

      -------------------------------------------------------------------------
      --  Quiet Bottom Status Bar (transient notice only; keycaps + item count)
      -------------------------------------------------------------------------
      declare
         Line      : SL.Line;
         Lead_Text : constant String :=
           (if V.Notice_Len > 0 then V.Notice_Buf (1 .. V.Notice_Len) else "");
         Run_N     : constant M.Timer_Count := M.Running_Timer_Count (V.Model);
         Arm_N     : constant M.Alarm_Count := M.Armed_Alarm_Count (V.Model);
         Right_Txt : constant String :=
           (case V.Model.Active_Tab is
              when M.Tab_World =>
                M.Format_Unsigned (Unsigned_64 (V.Model.City_Total))
                & (if V.Model.City_Total = 1 then " zone" else " zones"),
              when M.Tab_Timers =>
                (if Run_N > 0
                 then M.Format_Unsigned (Unsigned_64 (Run_N)) & " running · "
                 else "")
                & M.Format_Unsigned (Unsigned_64 (V.Model.Timer_Total))
                & (if V.Model.Timer_Total = 1 then " timer" else " timers"),
              when M.Tab_Stopwatch =>
                M.Format_Unsigned (Unsigned_64 (V.Model.Stopwatch.Lap_Total))
                & (if V.Model.Stopwatch.Lap_Total = 1 then " lap" else " laps"),
              when M.Tab_Alarms =>
                M.Format_Unsigned (Unsigned_64 (Arm_N)) & " armed · "
                & M.Format_Unsigned (Unsigned_64 (V.Model.Alarm_Total))
                & (if V.Model.Alarm_Total = 1 then " alarm" else " alarms"));
      begin
         SL.Clear (Line);
         case V.Model.Active_Tab is
            when M.Tab_World =>
               SL.Add_Hint (Line, CHORD_DEL, "Remove");
               SL.Add_Hint (Line, CHORD_COPY, "Copy");
            when M.Tab_Timers =>
               SL.Add_Hint (Line, CHORD_SPACE, "Start/Pause");
               SL.Add_Hint (Line, CHORD_RESET, "Reset");
               SL.Add_Hint (Line, CHORD_COPY, "Copy");
            when M.Tab_Stopwatch =>
               SL.Add_Hint (Line, CHORD_SPACE, "Start/Pause");
               SL.Add_Hint (Line, CHORD_LAP, "Lap");
               SL.Add_Hint (Line, CHORD_RESET, "Reset");
            when M.Tab_Alarms =>
               SL.Add_Hint (Line, CHORD_NEW, "New");
               SL.Add_Hint (Line, CHORD_SPACE, "Toggle");
               SL.Add_Hint (Line, CHORD_DEL, "Delete");
         end case;
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_Text, Line, Right_Txt);
      end;

      -------------------------------------------------------------------------
      --  Combo Box Popup, Menu Bar, Modals & Tooltips (layered on top)
      -------------------------------------------------------------------------
      if V.Model.Active_Tab = M.Tab_World then
         declare
            City_R : constant UI.Rect := B.Bounds (V.Layout, ID_CITY_SLOT);
         begin
            if not UI.Is_Empty (City_R) then
               Combo.Draw
                 (C, Map, V.City_Combo, City_Def, ID_CITY_COMBO, City_R, Colors,
                  Tips => V.Tips'Unchecked_Access);
            end if;
         end;
      end if;

      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  Clear Map before open modals so background controls never overlap modals in Audit_Layout.
      if Dialogs.Is_Open (V.Alert) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Alert, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      elsif Dialogs.Is_Open (V.Help_Dialog) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Help_Dialog, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      else
         Tooltips.Draw (C, V.Tip, V.Tips, Bounds, Colors);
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
      Tip_Dmg  : UI.Rect;
   begin
      Changed := False;
      Action := Action_None;
      Tooltips.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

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

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Help_Dialog, Pressed, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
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
         if Combo.Is_Open (V.City_Combo) then
            Combo.Dismiss (V.City_Combo);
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
         when Keys.Digit_1 => Switch_Tab (V, M.Tab_World); Changed := True;
         when Keys.Digit_2 => Switch_Tab (V, M.Tab_Timers); Changed := True;
         when Keys.Digit_3 => Switch_Tab (V, M.Tab_Stopwatch); Changed := True;
         when Keys.Digit_4 => Switch_Tab (V, M.Tab_Alarms); Changed := True;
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
                  if V.Model.Selected_City > 1 then
                     V.Model.Selected_City := V.Model.Selected_City - 1;
                     V.Detail_Scroll := 0;
                     Changed := True;
                  end if;
               when M.Tab_Timers =>
                  if V.Model.Selected_Timer > 1 then
                     V.Model.Selected_Timer := V.Model.Selected_Timer - 1;
                     V.Detail_Scroll := 0;
                     Changed := True;
                  end if;
               when M.Tab_Stopwatch =>
                  if V.Model.Selected_Lap > 1 then
                     V.Model.Selected_Lap := V.Model.Selected_Lap - 1;
                     Changed := True;
                  end if;
               when M.Tab_Alarms =>
                  if V.Model.Selected_Alarm > 1 then
                     V.Model.Selected_Alarm := V.Model.Selected_Alarm - 1;
                     V.Detail_Scroll := 0;
                     Changed := True;
                  end if;
            end case;
         when Keys.Down =>
            case V.Model.Active_Tab is
               when M.Tab_World =>
                  if V.Model.Selected_City < V.Model.City_Total then
                     V.Model.Selected_City := V.Model.Selected_City + 1;
                     V.Detail_Scroll := 0;
                     Changed := True;
                  end if;
               when M.Tab_Timers =>
                  if V.Model.Selected_Timer < V.Model.Timer_Total then
                     V.Model.Selected_Timer := V.Model.Selected_Timer + 1;
                     V.Detail_Scroll := 0;
                     Changed := True;
                  end if;
               when M.Tab_Stopwatch =>
                  if V.Model.Selected_Lap < V.Model.Stopwatch.Lap_Total then
                     V.Model.Selected_Lap := V.Model.Selected_Lap + 1;
                     Changed := True;
                  end if;
               when M.Tab_Alarms =>
                  if V.Model.Selected_Alarm < V.Model.Alarm_Total then
                     V.Model.Selected_Alarm := V.Model.Selected_Alarm + 1;
                     V.Detail_Scroll := 0;
                     Changed := True;
                  end if;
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
      C_Changed : Boolean := False;
      C_Handled : Boolean := False;
      Tip_Dmg   : UI.Rect;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if Action_P in Controls.Pointer_Press | Controls.Pointer_Release then
         Tooltips.Dismiss (V.Tip, Tip_Dmg);
         pragma Unreferenced (Tip_Dmg);
      end if;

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

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Help_Dialog, Action_P, X, Y, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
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

      if V.Model.Active_Tab = M.Tab_World
        and then (Combo.Is_Open (V.City_Combo) or else Combo.Is_Combo_Control (ID_CITY_COMBO, Target))
      then
         Combo.Handle_Pointer (V.City_Combo, City_Def, Map, ID_CITY_COMBO, Target, Action_P, C_Changed, C_Handled);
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
                  V.Detail_Scroll := 0;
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

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean)
   is
      Handled : Boolean := False;
      Tip_Dmg : UI.Rect;
   begin
      Changed := False;
      Tooltips.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

      if Modal_Open (V) then
         return;
      end if;

      if V.Model.Active_Tab = M.Tab_World and then Combo.Is_Open (V.City_Combo) then
         Combo.Handle_Wheel (V.City_Combo, City_Combo_Model, Delta_Y, Handled);
         Changed := Handled;
         return;
      end if;

      if B.Scroll_Target (V.Layout, X, Y) = B.Widget_Id (ID_DETAIL_SCROLL) then
         declare
            VP, SB               : UI.Rect;
            Content_H, Max_S, Cl : Natural;
            Needs_B              : Boolean;
            Px_Step              : constant Integer := (-Delta_Y) * 3 * Metrics.Default_Row_Height;
            Next                 : Integer;
         begin
            B.Scroll_Info
              (V.Layout, B.Widget_Id (ID_DETAIL_SCROLL), VP, SB, Content_H, Max_S, Cl, Needs_B);
            if Needs_B and then Max_S > 0 then
               Next := Integer (V.Detail_Scroll) + Px_Step;
               if Next < 0 then
                  Next := 0;
               elsif Next > Integer (Max_S) then
                  Next := Integer (Max_S);
               end if;
               if Natural (Next) /= V.Detail_Scroll then
                  V.Detail_Scroll := Natural (Next);
                  Changed := True;
               end if;
            end if;
         end;
      end if;
   end Handle_Wheel;

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      if Modal_Open (V) then
         Damage := (others => 0);
         return;
      end if;
      Tooltips.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (Tooltips.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      Tooltips.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect) is
   begin
      Tooltips.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;

end Clock_View;
