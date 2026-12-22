------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant implementation of Weather_View built on
--  CuBit.UI.Boxes with cached CuBit Isometric symbols, CVIF vector weather
--  artwork & live wind compass, aligned Precision Forms, theme-aware 24h
--  charts, decoded NOAA AWC METAR/TAF briefing, 7-day forecast table,
--  contextual help, and auto-sized Add Location modal.
------------------------------------------------------------------------------
pragma Ada_2022;
with Charts_Palette;
with Charts_Value_Axis;
with CuBit.CVIF.Codec;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI_Metrics;

package body Weather_View is
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Keys    renames CuBit.Keys;
   package MD      renames CuBit.UI.Message_Dialogs;
   package SL      renames CuBit.UI.Status_Lines;
   package TT      renames CuBit.UI.Tooltips;
   package Metrics renames CuBit.UI_Metrics;
   use type UI.Rect, Keys.Key, Controls.Pointer_Action, State.Widget_ID,
            Codec.Decode_Status, M.Condition_Kind,
            M.Unit_System, M.Chart_Mode, M.Flight_Category, M.Data_Freshness;

   --  Disjoint Control_IDs (ID 11 = Refresh, ID 30..33 = Chart segments kept
   --  stable for existing hosted regression checks).
   ID_BTN_ADD       : constant Controls.Control_ID := 10;
   ID_BTN_REFRESH   : constant Controls.Control_ID := 11;
   ID_HELP_SOURCES  : constant Controls.Control_ID := 12;
   ID_HELP_AVIATION : constant Controls.Control_ID := 13;
   ID_MAIN_SCROLL   : constant Controls.Control_ID := 14;
   ID_SEG_UNITS     : constant Controls.Control_ID := 20; -- 20 .. 21
   ID_SEG_CHART     : constant Controls.Control_ID := 30; -- 30 .. 33
   ID_DAY_SURF      : constant Controls.Control_ID := 40;
   ID_MODAL_EDIT    : constant Controls.Control_ID := 50;
   ID_MODAL_OK      : constant Controls.Control_ID := 51;
   ID_MODAL_CANCEL  : constant Controls.Control_ID := 52;

   --  Non-interactive layout block IDs.
   ID_COMBO_SLOT    : constant B.Widget_Id := 60;
   ID_HERO_BLOCK    : constant B.Widget_Id := 61;
   ID_PLOT_BLOCK    : constant B.Widget_Id := 62;
   ID_COMPASS_BLOCK : constant B.Widget_Id := 63;
   ID_DAILY_BLOCK   : constant B.Widget_Id := 64;
   ID_STATUS_BAR    : constant B.Widget_Id := 65;

   ID_COL_BASE      : constant Tables.Column_ID_Base := 100; -- 100 .. 115
   ID_CITY_COMBO    : constant Combo.ID_Base := 200;         -- 200 .. 266
   ID_MENU_BASE     : constant Menus.ID_Base := 500;         -- 500 .. 572

   MENU_HEIGHT     : constant Positive := 24;
   CMD_ADD_CITY    : constant Natural := 1;
   CMD_REFRESH     : constant Natural := 2;
   CMD_TOGGLE_UNIT : constant Natural := 3;
   CMD_CLOSE       : constant Natural := 4;
   CMD_CHART_TEMP  : constant Natural := 10;
   CMD_CHART_PREC  : constant Natural := 11;
   CMD_CHART_WIND  : constant Natural := 12;
   CMD_CHART_AV    : constant Natural := 13;

   M_WEATHER_TXT   : aliased constant String := "Weather";
   M_VIEW_TXT      : aliased constant String := "View";
   MI_ADD_TXT      : aliased constant String := "Add City / ZIP...";
   MI_REF_TXT      : aliased constant String := "Refresh Now";
   MI_UNIT_TXT     : aliased constant String := "Switch Units (F / C)";
   MI_CLOSE_TXT    : aliased constant String := "Close";

   CHART_TEMP_TXT  : aliased constant String := "Temperature";
   CHART_PREC_TXT  : aliased constant String := "Precip %";
   CHART_WIND_TXT  : aliased constant String := "Wind";
   CHART_AV_TXT    : aliased constant String := "Aviation";

   Deg_UTF8        : constant String := Character'Val (16#C2#) & Character'Val (16#B0#);
   Mid_Dot_UTF8    : constant String := " " & Character'Val (16#C2#) & Character'Val (16#B7#) & " ";

   UNIT_OPTIONS    : constant String := Deg_UTF8 & "F|" & Deg_UTF8 & "C";
   CHART_OPTIONS   : constant String := "Temperature|Precip %|Wind|Aviation";

   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_NEW_CITY  : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.N);
   CHORD_REFRESH   : constant Keys.Chord := Keys."+" (Keys.R);
   CHORD_UNITS     : constant Keys.Chord := Keys."+" (Keys.U);
   CHORD_AV        : constant Keys.Chord := Keys."+" (Keys.A);
   CHORD_ENTER     : constant Keys.Chord := Keys."+" (Keys.Enter);
   CHORD_ESC       : constant Keys.Chord := Keys."+" (Keys.Escape);

   CONTROL_HEIGHT  : constant Positive := Metrics.Default_Button_Height;
   HEADER_HEIGHT   : constant Positive := Metrics.Header_Height;
   ROW_HEIGHT      : constant Positive := Metrics.Default_Row_Height;

   --  Cached CuBit Isometric symbol slot mapping for CuBit.UI.Boxes.Render.
   Slot_Base : constant Natural := 1;

   function Sym_Slot (K : Symbol_Kind) return Natural is
     (Slot_Base + Symbol_Kind'Pos (K));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Base
        and then Slot <= Slot_Base + Symbol_Kind'Pos (Symbol_Kind'Last)
      then
         declare
            K : constant Symbol_Kind := Symbol_Kind'Val (Slot - Slot_Base);
         begin
            if CuBit.UI.Icons.Is_Loaded (Current_View.Symbols (K)) then
               return Current_View.Symbols (K)'Unchecked_Access;
            end if;
         end;
      end if;
      return null;
   end Lookup_Icon;

   procedure Load_Symbols (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_One (Kind : Symbol_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            CuBit.UI.Icons.Load_From_Pack_Name
              (V.Symbols (Kind), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               CuBit.UI.Icons.Clear (V.Symbols (Kind));
            end if;
         end if;
      end Load_One;
   begin
      if V.Symbols_Loaded then
         return;
      end if;
      V.Symbols_Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_One (Sym_Refresh,     "sync");
      Load_One (Sym_Add_City,    "map-pin");
      Load_One (Sym_Temp,        "temperature");
      Load_One (Sym_Humidity,    "humidity");
      Load_One (Sym_Pressure,    "pressure");
      Load_One (Sym_Wind,        "wind");
      Load_One (Sym_Air_Quality, "air-quality");
      Load_One (Sym_Daylight,    "daylight");
      Load_One (Sym_Warning,     "warning");
   end Load_Symbols;

   --  Static aliased storage for dynamic city ComboBox captions (zero heap).
   City_Cap_01 : aliased String := [1 .. 24 => ' '];
   City_Cap_02 : aliased String := [1 .. 24 => ' '];
   City_Cap_03 : aliased String := [1 .. 24 => ' '];
   City_Cap_04 : aliased String := [1 .. 24 => ' '];
   City_Cap_05 : aliased String := [1 .. 24 => ' '];
   City_Cap_06 : aliased String := [1 .. 24 => ' '];
   City_Cap_07 : aliased String := [1 .. 24 => ' '];
   City_Cap_08 : aliased String := [1 .. 24 => ' '];
   City_Cap_09 : aliased String := [1 .. 24 => ' '];
   City_Cap_10 : aliased String := [1 .. 24 => ' '];
   City_Cap_11 : aliased String := [1 .. 24 => ' '];
   City_Cap_12 : aliased String := [1 .. 24 => ' '];

   procedure Set_City_Caption (I : M.City_Index; Name : String) is
      N : constant Natural := Natural'Min (24, Name'Length);
      procedure Copy_Into (Dst : in out String) is
      begin
         Dst := [others => ' '];
         if N > 0 then
            Dst (Dst'First .. Dst'First + N - 1) := Name (Name'First .. Name'First + N - 1);
         end if;
      end Copy_Into;
   begin
      case I is
         when  1 => Copy_Into (City_Cap_01);
         when  2 => Copy_Into (City_Cap_02);
         when  3 => Copy_Into (City_Cap_03);
         when  4 => Copy_Into (City_Cap_04);
         when  5 => Copy_Into (City_Cap_05);
         when  6 => Copy_Into (City_Cap_06);
         when  7 => Copy_Into (City_Cap_07);
         when  8 => Copy_Into (City_Cap_08);
         when  9 => Copy_Into (City_Cap_09);
         when 10 => Copy_Into (City_Cap_10);
         when 11 => Copy_Into (City_Cap_11);
         when 12 => Copy_Into (City_Cap_12);
      end case;
   end Set_City_Caption;

   function City_Caption_Text (I : M.City_Index) return Combo.Text is
   begin
      case I is
         when  1 => return City_Cap_01'Access;
         when  2 => return City_Cap_02'Access;
         when  3 => return City_Cap_03'Access;
         when  4 => return City_Cap_04'Access;
         when  5 => return City_Cap_05'Access;
         when  6 => return City_Cap_06'Access;
         when  7 => return City_Cap_07'Access;
         when  8 => return City_Cap_08'Access;
         when  9 => return City_Cap_09'Access;
         when 10 => return City_Cap_10'Access;
         when 11 => return City_Cap_11'Access;
         when 12 => return City_Cap_12'Access;
      end case;
   end City_Caption_Text;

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

   function Intersect_Rect (A, B_R : UI.Rect) return UI.Rect is
      X0 : constant Natural := Natural'Max (A.x, B_R.x);
      Y0 : constant Natural := Natural'Max (A.y, B_R.y);
      X1 : constant Natural := Natural'Min (A.x + A.w, B_R.x + B_R.w);
      Y1 : constant Natural := Natural'Min (A.y + A.h, B_R.y + B_R.h);
   begin
      if X1 <= X0 or else Y1 <= Y0 then
         return (0, 0, 0, 0);
      end if;
      return (X0, Y0, X1 - X0, Y1 - Y0);
   end Intersect_Rect;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Mdl : Menus.Model;
   begin
      Mdl.Menu_Count := 2;
      Mdl.Menus (1) := (Caption => M_WEATHER_TXT'Access, Mnemonic => 'W');
      Mdl.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Mdl.Item_Count := 8;
      Mdl.Items (1) := (Parent => 1, Caption => MI_ADD_TXT'Access, Hint => CHORD_NEW_CITY, Mnemonic => 'A', Command => CMD_ADD_CITY, others => <>);
      Mdl.Items (2) := (Parent => 1, Caption => MI_REF_TXT'Access, Hint => CHORD_REFRESH, Mnemonic => 'R', Command => CMD_REFRESH, others => <>);
      Mdl.Items (3) := (Parent => 1, Caption => MI_UNIT_TXT'Access, Hint => CHORD_UNITS, Mnemonic => 'U', Command => CMD_TOGGLE_UNIT, Separator => True, others => <>);
      Mdl.Items (4) := (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE, Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Mdl.Items (5) := (Parent => 2, Caption => CHART_TEMP_TXT'Access, Hint => Keys."+" (Keys.Digit_1), Mnemonic => 'T', Command => CMD_CHART_TEMP, Checked => V.Model.Chart = M.Chart_Temperature, others => <>);
      Mdl.Items (6) := (Parent => 2, Caption => CHART_PREC_TXT'Access, Hint => Keys."+" (Keys.Digit_2), Mnemonic => 'P', Command => CMD_CHART_PREC, Checked => V.Model.Chart = M.Chart_Precip, others => <>);
      Mdl.Items (7) := (Parent => 2, Caption => CHART_WIND_TXT'Access, Hint => Keys."+" (Keys.Digit_3), Mnemonic => 'W', Command => CMD_CHART_WIND, Checked => V.Model.Chart = M.Chart_Wind, others => <>);
      Mdl.Items (8) := (Parent => 2, Caption => CHART_AV_TXT'Access, Hint => CHORD_AV, Mnemonic => 'A', Command => CMD_CHART_AV, Checked => V.Model.Chart = M.Chart_Aviation, others => <>);
      return Mdl;
   end Build_Menu_Model;

   procedure Open_Add_Modal (V : in out View_State; UI_St : in out State.UI_State) is
      Acc : Boolean := False;
   begin
      V.Add_Modal := True;
      V.Add_Err_Len := 0;
      City_Edits.Initialize (V.Add_Edit, "", Acc);
      pragma Unreferenced (Acc);
      UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
   end Open_Add_Modal;

   procedure Commit_Add_Modal
     (V      : in out View_State;
      UI_St  : in out State.UI_State;
      Action : out Host_Action)
   is
      Added : Boolean;
      Idx   : M.City_Index;
   begin
      Action := Action_None;
      M.Add_City_By_Query (V.Model, City_Edits.Content (V.Add_Edit), Added, Idx);
      if Added then
         V.Add_Modal := False;
         UI_St.keyboardItem := State.NO_ITEM;
         Sync_Combo (V);
         Action := Action_City_Changed;
      else
         V.Add_Error (1 .. 36) := "Enter a ZIP code, city, or ICAO code";
         V.Add_Err_Len := 36;
      end if;
   end Commit_Add_Modal;

   procedure Dispatch_Menu_Command
     (V      : in out View_State;
      UI_St  : in out State.UI_State;
      Cmd    : Natural;
      Action : out Host_Action)
   is
   begin
      Action := Action_None;
      case Cmd is
         when CMD_ADD_CITY =>
            Open_Add_Modal (V, UI_St);
            Action := Action_State_Changed;
         when CMD_REFRESH =>
            V.Model.Cities (V.Model.Active_City).Freshness := M.Fresh_Updating;
            Action := Action_Refresh_Requested;
         when CMD_TOGGLE_UNIT =>
            M.Toggle_Units (V.Model);
            Action := Action_Units_Changed;
         when CMD_CLOSE =>
            Action := Action_Close;
         when CMD_CHART_TEMP =>
            M.Set_Chart (V.Model, M.Chart_Temperature);
            Action := Action_State_Changed;
         when CMD_CHART_PREC =>
            M.Set_Chart (V.Model, M.Chart_Precip);
            Action := Action_State_Changed;
         when CMD_CHART_WIND =>
            M.Set_Chart (V.Model, M.Chart_Wind);
            Action := Action_State_Changed;
         when CMD_CHART_AV =>
            M.Set_Chart (V.Model, M.Chart_Aviation);
            Action := Action_State_Changed;
         when others =>
            null;
      end case;
   end Dispatch_Menu_Command;

   function Build_City_Combo_Model (S : M.Weather_State) return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := S.Count;
      for I in 1 .. S.Count loop
         Set_City_Caption (I, S.Cities (I).Name (1 .. S.Cities (I).Name_Len));
         Def.Choices (I) := (Caption => City_Caption_Text (I), Enabled => True);
      end loop;
      return Def;
   end Build_City_Combo_Model;

   procedure Sync_Combo (V : in out View_State) is
      Def : constant Combo.Model := Build_City_Combo_Model (V.Model);
   begin
      Combo.Sync_Selection (V.City_Combo, Def, V.Model.Active_City);
   end Sync_Combo;

   procedure Initialize (V : in out View_State; Seed_Demo : Boolean := False) is
      Accepted : Boolean := False;
      Def      : Combo.Model;
   begin
      M.Init_Default (V.Model, Seed_Demo => Seed_Demo);
      V.Icons := (others => <>);
      Load_Symbols (V);
      TT.Clear (V.Tips);
      MD.Close (V.Help_Dialog);
      V.Activate_Help := Controls.NO_CONTROL;
      V.Scroll_Y := 0;
      V.Scroll_Max := 0;
      V.Scroll_Viewport := (others => 0);

      City_Edits.Initialize (V.Add_Edit, "", Accepted);
      pragma Unreferenced (Accepted);
      V.Add_Modal := False;
      V.Add_Error := [others => ' '];
      V.Add_Err_Len := 0;
      V.Plot_Rect := (others => 0);
      V.Table_Rows := (others => 0);
      V.Hovered_Day := 0;
      V.Last_Bounds := (0, 0, 1040, 680);

      Def := Build_City_Combo_Model (V.Model);
      Combo.Set_Selection (V.City_Combo, Def, V.Model.Active_City);

      --  7-Day Forecast columns: Day, Condition, Low, Range, High, Precip, Wind.
      --  Minimums guarantee zero cell/header truncation down to 720px narrow windows.
      V.Day_Columns.Count := 7;
      V.Day_Columns.Flexible := 4;
      V.Day_Columns.Cell_Padding := 5;
      V.Day_Columns.Width (1 .. 7) := [162, 144, 50, 200, 50, 88, 102];
      V.Day_Columns.Minimum (1 .. 7) := [160, 142, 48, 60, 48, 86, 98];
   end Initialize;

   ---------------------------------------------------------------------------
   --  Custom Visual Blocks (Hero Condition, 24h Chart, Wind Compass, 7-Day)
   ---------------------------------------------------------------------------
   procedure Draw_Hero_Visual
     (V      : in out View_State;
      C      : UI.Canvas;
      Area   : UI.Rect;
      Colors : UI.Theme)
   is
      City : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
   begin
      if UI.Is_Empty (Area) or else Area.w < 160 or else Area.h < 60 then
         return;
      end if;

      Weather_Icons.Draw_Hero_Condition (C, V.Icons, Area.x + 2, Area.y + 2, City.Cond);

      declare
         Temp_S  : constant String := M.Format_Temp (City.Temp_C10, V.Model.Units);
         Temp_W  : constant Natural := UI.Styled_Text_Width (Temp_S, UI.Emphasis_Face, UI.Heading_Size);
         TX      : constant Natural := Area.x + 74;
         TX2     : constant Natural := TX + Temp_W + 14;
         Cond_S  : constant String := M.Condition_Label (City.Cond);
         Sub_S   : constant String :=
           "Feels " & M.Format_Temp (City.Feels_C10, V.Model.Units)
           & Mid_Dot_UTF8
           & "H " & M.Format_Temp (City.Daily (1).High_C10, V.Model.Units, Include_Unit => False)
           & " / L " & M.Format_Temp (City.Daily (1).Low_C10, V.Model.Units, Include_Unit => False);
         Avail_W : constant Natural :=
           (if Area.x + Area.w > TX2 + 2 then Area.x + Area.w - TX2 - 2 else 0);
      begin
         UI.Draw_Styled_Text_Transparent
           (C, TX, Area.y + 13, Temp_S, Colors.text, UI.Emphasis_Face, UI.Heading_Size);
         if Avail_W >= UI.UI_Text_Width (Sub_S) and then Avail_W >= UI.Emphasis_Text_Width (Cond_S) then
            UI.Draw_Emphasis_Text_Transparent (C, TX2, Area.y + 13, Cond_S, Colors.text);
            UI.Draw_UI_Text_Transparent (C, TX2, Area.y + 34, Sub_S, Colors.muted);
         elsif Avail_W > 0 then
            UI.Draw_Emphasis_Text_Transparent (C, TX2, Area.y + 6, Cond_S, Colors.text);
            UI.Draw_UI_Text_Transparent
              (C, TX2, Area.y + 27,
               "Feels " & M.Format_Temp (City.Feels_C10, V.Model.Units), Colors.muted);
            UI.Draw_UI_Text_Transparent
              (C, TX2, Area.y + 46,
               "H " & M.Format_Temp (City.Daily (1).High_C10, V.Model.Units, Include_Unit => False)
               & " / L " & M.Format_Temp (City.Daily (1).Low_C10, V.Model.Units, Include_Unit => False),
               Colors.muted);
         end if;
      end;
   end Draw_Hero_Visual;

   procedure Draw_Thick_Line
     (C : UI.Canvas; X0, Y0, X1, Y1 : Integer; Ink : UI.Color)
   is
      DX  : constant Integer := abs (X1 - X0);
      DY  : constant Integer := abs (Y1 - Y0);
      SX  : constant Integer := (if X0 < X1 then 1 else -1);
      SY  : constant Integer := (if Y0 < Y1 then 1 else -1);
      Err : Integer := DX - DY;
      X   : Integer := X0;
      Y   : Integer := Y0;
      E2  : Integer;
   begin
      loop
         if X >= 1 and then Y >= 1 then
            UI.Fill_Rect (C, (Natural (X) - 1, Natural (Y) - 1, 2, 2), Ink);
         end if;
         exit when X = X1 and then Y = Y1;
         E2 := Err * 2;
         if E2 > -DY then
            Err := Err - DY;
            X := X + SX;
         end if;
         if E2 < DX then
            Err := Err + DX;
            Y := Y + SY;
         end if;
      end loop;
   end Draw_Thick_Line;

   procedure Draw_Dot
     (C : UI.Canvas; CX, CY : Natural; Ink, Center_Ink : UI.Color; Highlight : Boolean := False)
   is
   begin
      if CX < 4 or else CY < 4 then
         return;
      end if;
      if Highlight then
         UI.Fill_Rect (C, (CX - 4, CY - 4, 9, 9), Ink);
         UI.Fill_Rect (C, (CX - 2, CY - 2, 5, 5), Center_Ink);
      else
         UI.Fill_Rect (C, (CX - 3, CY - 2, 7, 5), Ink);
         UI.Fill_Rect (C, (CX - 2, CY - 3, 5, 7), Ink);
      end if;
   end Draw_Dot;

   function Temp_Band_Color (C10 : Integer) return UI.Color is
      C_Ice  : constant UI.Color := 16#3B82F6#;
      C_Cold : constant UI.Color := 16#38BDF8#;
      C_Mild : constant UI.Color := 16#22B583#;
      C_Warm : constant UI.Color := 16#F59E0B#;
      C_Hot  : constant UI.Color := 16#EA580C#;
   begin
      if C10 <= -50 then
         return C_Ice;
      elsif C10 <= 20 then
         return UI.Blend (C_Cold, C_Ice, Unsigned_8 (((C10 + 50) * 255) / 70));
      elsif C10 <= 120 then
         return UI.Blend (C_Mild, C_Cold, Unsigned_8 (((C10 - 20) * 255) / 100));
      elsif C10 <= 210 then
         return UI.Blend (C_Warm, C_Mild, Unsigned_8 (((C10 - 120) * 255) / 90));
      elsif C10 <= 300 then
         return UI.Blend (C_Hot, C_Warm, Unsigned_8 (((C10 - 210) * 255) / 90));
      else
         return C_Hot;
      end if;
   end Temp_Band_Color;

   procedure Draw_Temp_Range_Bar
     (C        : UI.Canvas;
      Cell_R   : UI.Rect;
      Low_C10  : Integer;
      High_C10 : Integer;
      Week_Min : Integer;
      Week_Max : Integer;
      Selected : Boolean;
      Colors   : UI.Theme)
   is
      Pad_X   : constant Natural := 8;
      Track_H : constant Natural := 10;
      Span    : constant Integer := Integer'Max (10, Week_Max - Week_Min);
   begin
      if Cell_R.w <= Pad_X * 2 + 16 or else Cell_R.h < Track_H + 4 then
         return;
      end if;
      declare
         TX       : constant Natural := Cell_R.x + Pad_X;
         TY       : constant Natural := Cell_R.y + (Cell_R.h - Track_H) / 2;
         TW       : constant Natural := Cell_R.w - Pad_X * 2;
         Track_BG : constant UI.Color :=
           (if Selected
            then UI.Blend (Colors.darkShadow, Colors.selection, 110)
            else UI.Blend (Colors.panel, Colors.field, 140));
         In_W     : constant Natural := (if TW > 2 then TW - 2 else 1);
         L_Off    : constant Natural :=
           Natural'Min (In_W - 1, Natural (Integer'Max (0, ((Low_C10 - Week_Min) * Integer (In_W)) / Span)));
         R_Off    : constant Natural :=
           Natural'Min (In_W, Natural'Max (L_Off + 6, Natural (Integer'Max (0, ((High_C10 - Week_Min) * Integer (In_W)) / Span))));
         Bar_W    : constant Natural := (if R_Off > L_Off then R_Off - L_Off else 6);
      begin
         UI.Draw_Sunken_Box (C, (TX, TY, TW, Track_H), Track_BG, Colors);
         for DX in 0 .. Bar_W - 1 loop
            declare
               T_At   : constant Integer :=
                 Low_C10 + ((High_C10 - Low_C10) * Integer (DX)) / Integer'Max (1, Integer (Bar_W - 1));
               Base_C : constant UI.Color := Temp_Band_Color (T_At);
               Hi_C   : constant UI.Color := UI.Blend (16#FFFFFF#, Base_C, 90);
               Lo_C   : constant UI.Color := UI.Blend (16#000000#, Base_C, 45);
               PX     : constant Natural := TX + 1 + L_Off + DX;
            begin
               if PX < TX + TW - 1 then
                  UI.Fill_Rect (C, (PX, TY + 1, 1, 2), Hi_C);
                  UI.Fill_Rect (C, (PX, TY + 3, 1, Track_H - 5), Base_C);
                  UI.Fill_Rect (C, (PX, TY + Track_H - 2, 1, 1), Lo_C);
               end if;
            end;
         end loop;
      end;
   end Draw_Temp_Range_Bar;

   procedure Draw_Precip_Bar
     (C        : UI.Canvas;
      Cell_R   : UI.Rect;
      Pct      : Natural;
      Selected : Boolean;
      Colors   : UI.Theme)
   is
      Bar_W : constant Natural := 36;
      Bar_H : constant Natural := 8;
      Dark  : constant Boolean := UI.Is_Dark_Theme (Colors);
   begin
      if Cell_R.w < Bar_W + 44 or else Cell_R.h < Bar_H + 4 then
         return;
      end if;
      declare
         BX       : constant Natural := Cell_R.x + 6;
         BY       : constant Natural := Cell_R.y + (Cell_R.h - Bar_H) / 2;
         Track_BG : constant UI.Color :=
           (if Selected
            then UI.Blend (Colors.darkShadow, Colors.selection, 110)
            else UI.Blend (Colors.panel, Colors.field, 140));
         Fill_W   : constant Natural := ((Natural'Min (100, Pct) * (Bar_W - 2)) + 50) / 100;
         Fill_C   : constant UI.Color :=
           (if Selected then 16#93C5FD#
            elsif Pct >= 50 then (if Dark then Charts_Palette.Dark_Series (1) else Charts_Palette.Light_Series (1))
            elsif Pct >= 20 then (if Dark then Charts_Palette.Dark_Ramp (6) else Charts_Palette.Light_Ramp (5))
            else (if Dark then Charts_Palette.Dark_Ramp (4) else Charts_Palette.Light_Ramp (3)));
      begin
         UI.Draw_Sunken_Box (C, (BX, BY, Bar_W, Bar_H), Track_BG, Colors);
         if Fill_W > 0 then
            UI.Fill_Rect (C, (BX + 1, BY + 1, Fill_W, Bar_H - 2), Fill_C);
         end if;
      end;
   end Draw_Precip_Bar;

   procedure Draw_Hourly_Chart
     (V      : in out View_State;
      C      : UI.Canvas;
      Area   : UI.Rect;
      Colors : UI.Theme)
   is
      City       : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
      Dark       : constant Boolean := UI.Is_Dark_Theme (Colors);
      Plot_Pad_L : constant Natural := 50;
      Plot_Pad_R : constant Natural := 20;
      Plot_Pad_T : constant Natural := 16;
      Plot_Pad_B : constant Natural := 30;

      Surface_BG : constant UI.Color := Colors.field;
      Grid_Color : constant UI.Color := UI.Blend (Colors.edge, Surface_BG, (if Dark then 90 else 65));
      Line_Color : constant UI.Color :=
        (case V.Model.Chart is
            when M.Chart_Temperature =>
               (if Dark then Charts_Palette.Dark_Series (1) else Charts_Palette.Light_Series (1)),
            when M.Chart_Precip =>
               (if Dark then Charts_Palette.Dark_Series (3) else Charts_Palette.Light_Series (3)),
            when M.Chart_Wind =>
               (if Dark then Charts_Palette.Dark_Series (2) else Charts_Palette.Light_Series (2)),
            when M.Chart_Aviation =>
               (if Dark then Charts_Palette.Dark_Series (1) else Charts_Palette.Light_Series (1)));
      Tint_Top   : constant UI.Color := Charts_Palette.Mix (Line_Color, Surface_BG, (if Dark then 28 else 24));
      Precip_Bar : constant UI.Color :=
        (if Dark then Charts_Palette.Dark_Ramp (2) else Charts_Palette.Light_Ramp (1));
      Precip_Cap : constant UI.Color :=
        (if Dark then Charts_Palette.Dark_Ramp (5) else Charts_Palette.Light_Ramp (3));

      Vals   : array (M.Hour_Index) of Integer := [others => 0];
      Min_V  : Integer := Integer'Last;
      Max_V  : Integer := Integer'First;
      Y_Low  : Integer := 0;
      Y_High : Integer := 100;
      Ticks  : constant Positive := 4;
   begin
      if UI.Is_Empty (Area) then
         V.Plot_Rect := (others => 0);
         return;
      end if;
      UI.Draw_Sunken_Box (C, Area, Surface_BG, Colors);
      V.Plot_Rect := Intersect_Rect (Area, V.Scroll_Viewport);

      if Area.w <= Plot_Pad_L + Plot_Pad_R + 40 or else Area.h <= Plot_Pad_T + Plot_Pad_B + 32 then
         return;
      end if;

      declare
         PX : constant Natural := Area.x + Plot_Pad_L;
         PY : constant Natural := Area.y + Plot_Pad_T;
         PW : constant Natural := Area.w - Plot_Pad_L - Plot_Pad_R;
         PH : constant Natural := Area.h - Plot_Pad_T - Plot_Pad_B;
         XS : array (M.Hour_Index) of Natural;
         YS : array (M.Hour_Index) of Natural;

         function Value_To_Y (Val : Integer) return Natural is
            Span    : constant Integer := Integer'Max (1, Y_High - Y_Low);
            Clamped : constant Integer := Integer'Max (Y_Low, Integer'Min (Y_High, Val));
            Off     : constant Natural := Natural (((Clamped - Y_Low) * Integer (PH)) / Span);
         begin
            return PY + PH - Off;
         end Value_To_Y;
      begin
         for I in M.Hour_Index loop
            case V.Model.Chart is
               when M.Chart_Temperature =>
                  if V.Model.Units = M.Units_Imperial then
                     Vals (I) := M.C10_To_F_Rounded (City.Hourly (I).Temp_C10);
                  else
                     Vals (I) := M.C10_To_C_Rounded (City.Hourly (I).Temp_C10);
                  end if;
               when M.Chart_Precip =>
                  Vals (I) := Integer (City.Hourly (I).Precip_Pct);
               when M.Chart_Wind =>
                  if V.Model.Units = M.Units_Imperial then
                     Vals (I) := Integer (M.Kph10_To_Mph_Rounded (City.Hourly (I).Wind_Kph10));
                  else
                     Vals (I) := Integer (M.Kph10_To_Kph_Rounded (City.Hourly (I).Wind_Kph10));
                  end if;
               when M.Chart_Aviation =>
                  Vals (I) := 0;
            end case;
            if Vals (I) < Min_V then
               Min_V := Vals (I);
            end if;
            if Vals (I) > Max_V then
               Max_V := Vals (I);
            end if;
         end loop;

         case V.Model.Chart is
            when M.Chart_Temperature =>
               declare
                  Step : constant Integer := (if V.Model.Units = M.Units_Imperial then 10 else 5);
               begin
                  Y_Low := ((Min_V - Step) / Step) * Step;
                  if Min_V < 0 and then (Min_V mod Step) /= 0 then
                     Y_Low := Y_Low - Step;
                  end if;
                  Y_High := ((Max_V + Step) / Step) * Step;
                  if Y_High - Y_Low < Step * 3 then
                     Y_High := Y_Low + Step * 3;
                  end if;
               end;
            when M.Chart_Precip =>
               Y_Low := 0;
               Y_High := 100;
            when M.Chart_Wind =>
               Y_Low := 0;
               declare
                  Top_U : constant Charts_Value_Axis.Value :=
                    Charts_Value_Axis.Axis_Top
                      (Charts_Value_Axis.Clamp (Unsigned_64 (Integer'Max (10, Max_V))), Ticks);
               begin
                  Y_High := Integer (Top_U);
               end;
            when M.Chart_Aviation =>
               Y_Low := 0;
               Y_High := 100;
         end case;

         for T in 0 .. Ticks loop
            declare
               Tick_V : constant Integer := Y_Low + ((Y_High - Y_Low) * T) / Ticks;
               TY     : constant Natural := Value_To_Y (Tick_V);
               Lbl    : constant String :=
                 (case V.Model.Chart is
                     when M.Chart_Temperature => Int_Img (Tick_V) & Deg_UTF8,
                     when M.Chart_Precip      => Int_Img (Tick_V) & "%",
                     when M.Chart_Wind        => Int_Img (Tick_V),
                     when M.Chart_Aviation    => "");
               LW : constant Natural := UI.UI_Text_Width (Lbl);
               LX : constant Natural :=
                 (if Area.x + Plot_Pad_L > LW + 8 then Area.x + Plot_Pad_L - LW - 8 else Area.x + 4);
            begin
               UI.Fill_Rect (C, (PX, TY, PW, 1), Grid_Color);
               UI.Draw_UI_Text_Transparent
                 (C, LX, (if TY > UI.UI_Text_Height / 2 then TY - UI.UI_Text_Height / 2 else Area.y + 2),
                  Lbl, Colors.muted);
            end;
         end loop;

         for I in M.Hour_Index loop
            XS (I) := PX + ((I - 1) * (PW - 1)) / (M.Max_Hourly - 1);
            YS (I) := Value_To_Y (Vals (I));
         end loop;

         declare
            Bar_W : constant Natural := Natural'Max (8, PW / (M.Max_Hourly + 6));
         begin
            for I in M.Hour_Index loop
               declare
                  Pct   : constant Natural := City.Hourly (I).Precip_Pct;
                  Bar_H : constant Natural :=
                    (if V.Model.Chart = M.Chart_Precip then (Pct * PH) / 100
                     elsif V.Model.Chart = M.Chart_Temperature then (Pct * (PH / 2)) / 100
                     else 0);
                  BX : constant Natural := (if XS (I) > Bar_W / 2 then XS (I) - Bar_W / 2 else PX);
               begin
                  if Bar_H > 1 then
                     UI.Fill_Rect (C, (BX, PY + PH - Bar_H, Bar_W, Bar_H), Precip_Bar);
                     UI.Fill_Rect (C, (BX, PY + PH - Bar_H, Bar_W, 2), Precip_Cap);
                  end if;
               end;
            end loop;
         end;

         for I in 1 .. M.Max_Hourly - 1 loop
            declare
               X0 : constant Natural := XS (I);
               X1 : constant Natural := XS (I + 1);
               Y0 : constant Integer := Integer (YS (I));
               Y1 : constant Integer := Integer (YS (I + 1));
               DX : constant Integer := Integer'Max (1, Integer (X1 - X0));
            begin
               for CX in X0 .. X1 loop
                  declare
                     CY      : constant Natural := Natural (Y0 + ((Y1 - Y0) * Integer (CX - X0)) / DX);
                     Span_H  : constant Natural := (if PY + PH > CY then (PY + PH) - CY else 0);
                     Upper_H : constant Natural := Span_H / 2;
                  begin
                     if Upper_H > 0 then
                        UI.Fill_Rect (C, (CX, CY, 1, Upper_H), Tint_Top);
                     end if;
                  end;
               end loop;
            end;
         end loop;

         for I in 1 .. M.Max_Hourly - 1 loop
            Draw_Thick_Line (C, Integer (XS (I)), Integer (YS (I)),
                             Integer (XS (I + 1)), Integer (YS (I + 1)), Line_Color);
         end loop;
         for I in M.Hour_Index loop
            Draw_Dot (C, XS (I), YS (I), Line_Color, Surface_BG, Highlight => (I = V.Model.Hovered_Hour));
         end loop;

         for I in M.Hour_Index loop
            if (I - 1) mod 3 = 0 then
               declare
                  Lbl : constant String :=
                    City.Hourly (I).Hour_Label (1 .. City.Hourly (I).Hour_Len);
                  LW  : constant Natural := UI.UI_Text_Width (Lbl);
                  LX  : Natural := (if I = 1 then PX
                                    elsif XS (I) > PX + LW / 2 then XS (I) - LW / 2
                                    else PX);
               begin
                  if LX + LW > PX + PW then
                     LX := PX + PW - LW;
                  end if;
                  UI.Fill_Rect (C, (XS (I), PY + PH, 1, 4), Colors.edge);
                  UI.Draw_UI_Text_Transparent (C, LX, PY + PH + 6, Lbl, Colors.muted);
               end;
            end if;
         end loop;

         if V.Model.Hovered_Hour in M.Hour_Index then
            declare
               HI : constant M.Hour_Index := V.Model.Hovered_Hour;
            begin
               UI.Fill_Rect (C, (XS (HI), PY, 1, PH), UI.Blend (Line_Color, Surface_BG, 110));
               Draw_Dot (C, XS (HI), YS (HI), Line_Color, Surface_BG, Highlight => True);
            end;
         end if;
      end;
   end Draw_Hourly_Chart;

   procedure Draw_Daily_Table
     (V        : in out View_State;
      C        : UI.Canvas;
      UI_St    : in out State.UI_State;
      Map      : in out Controls.Control_Map;
      Area     : UI.Rect;
      Damage   : UI.Rect;
      Colors   : UI.Theme;
      Register : Boolean)
   is
      City     : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
      Dark     : constant Boolean := UI.Is_Dark_Theme (Colors);
      Right_F  : constant Tables.Column_Flags := [3 | 5 | 6 => True, others => False];
      Week_Min : Integer := Integer'Last;
      Week_Max : Integer := Integer'First;
   begin
      V.Table_Rows := (others => 0);
      if UI.Is_Empty (Area) or else Area.w < 120 or else Area.h < HEADER_HEIGHT + ROW_HEIGHT then
         return;
      end if;

      for R in M.Day_Index loop
         if City.Daily (R).Low_C10 < Week_Min then
            Week_Min := City.Daily (R).Low_C10;
         end if;
         if City.Daily (R).High_C10 > Week_Max then
            Week_Max := City.Daily (R).High_C10;
         end if;
      end loop;

      declare
         In_T   : constant UI.Rect :=
           (Area.x + 1, Area.y + 1,
            (if Area.w > 2 then Area.w - 2 else 0),
            (if Area.h > 2 then Area.h - 2 else 0));
         H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
         R_Area : constant UI.Rect :=
           (In_T.x, In_T.y + H_Rect.h, In_T.w,
            (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
         Vis_H  : constant UI.Rect := Intersect_Rect (H_Rect, V.Scroll_Viewport);
         Vis_R  : constant UI.Rect := Intersect_Rect (R_Area, V.Scroll_Viewport);
         Dummy  : Controls.Control_Map;

         function Title (Col : Tables.Column_Index) return String is
           (case Col is
               when 1 => "Day",
               when 2 => "Condition",
               when 3 => "Low",
               when 4 => "Range",
               when 5 => "High",
               when 6 => "Precip",
               when others => "Wind");
         procedure Draw_H is new Tables.Columns_Header (Title);
      begin
         V.Table_Rows := Vis_R;
         UI.Fill_Rect (C, Area, Colors.field);
         UI.Stroke_Rect (C, Area, Colors.shadow, Colors.highlight);

         if Register and then not UI.Is_Empty (Vis_R) then
            Controls.Add_Surface (Map, ID_DAY_SURF, Vis_R);
         end if;

         --  Only register column header drag handles if the full header sits inside viewport.
         if Register and then Vis_H = H_Rect then
            Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                    V.Day_Columns, Right_Aligned => Right_F);
         else
            Draw_H (C, UI_St, Dummy, ID_COL_BASE, H_Rect, Damage, Colors,
                    V.Day_Columns, Right_Aligned => Right_F);
         end if;

         for R in M.Day_Index loop
            exit when (R - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
            declare
               D    : M.Daily_Forecast renames City.Daily (R);
               RBox : constant UI.Rect := (R_Area.x, R_Area.y + (R - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
               Sel  : constant Boolean := (R = V.Model.Selected_Day);

               function Cell (Col : Tables.Column_Index) return String is
                 (case Col is
                     when 1 => D.Day_Label (1 .. D.Day_Len),
                     when 2 => M.Condition_Label (D.Cond),
                     when 3 => M.Format_Temp (D.Low_C10, V.Model.Units),
                     when 4 => "",
                     when 5 => M.Format_Temp (D.High_C10, V.Model.Units),
                     when 6 => Int_Img (D.Precip_Pct) & "%",
                     when others => M.Format_Wind (D.Wind_Kph10, D.Wind_Deg, V.Model.Units));

               function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
                 (if Sel then Default
                  elsif Col = 3 or else Col = 7 then Colors.muted
                  elsif Col = 6 and then D.Precip_Pct >= 50 then
                     (if Dark then Charts_Palette.Dark_Series (1) else Charts_Palette.Light_Series (1))
                  elsif Col = 6 and then D.Precip_Pct >= 20 then Colors.accent
                  elsif Col = 6 then Colors.muted
                  else Default);

               procedure Draw_Accessory
                 (Col      : Tables.Column_Index;
                  Cell_C   : UI.Canvas;
                  Cell_Box : UI.Rect;
                  Selected : Boolean)
               is
               begin
                  if Col = 2 then
                     Weather_Icons.Draw_Mini_Condition
                       (Cell_C, V.Icons, Cell_Box.x + V.Day_Columns.Cell_Padding,
                        Cell_Box.y + (if Cell_Box.h > Weather_Icons.Mini_Edge
                                      then (Cell_Box.h - Weather_Icons.Mini_Edge) / 2 else 0),
                        D.Cond);
                  elsif Col = 4 then
                     Draw_Temp_Range_Bar
                       (Cell_C, Cell_Box,
                        D.Low_C10, D.High_C10, Week_Min, Week_Max, Selected, Colors);
                  elsif Col = 6 then
                     Draw_Precip_Bar (Cell_C, Cell_Box, D.Precip_Pct, Selected, Colors);
                  end if;
               end Draw_Accessory;

               Indents : constant Tables.Column_Widths :=
                 [2 => Weather_Icons.Mini_Edge + 6, others => 0];
               procedure Draw_R is new Tables.Draw_Columns_Row_Rich (Cell, Ink, Draw_Accessory);
            begin
               Draw_R (C, RBox, Colors, V.Day_Columns, Sel, R = V.Hovered_Day,
                       Right_Aligned => Right_F, Column_Indents => Indents);
            end;
         end loop;
      end;
   end Draw_Daily_Table;

   ---------------------------------------------------------------------------
   --  Main Render (CuBit.UI.Boxes + Boxes.Render)
   ---------------------------------------------------------------------------
   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      City        : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
      Av          : M.Aviation_Report renames City.Aviation;
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Narrow      : constant Boolean := Bounds.w < 780;
      Modal_Open  : constant Boolean := V.Add_Modal or else MD.Is_Open (V.Help_Dialog);
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      City_Def    : constant Combo.Model := Build_City_Combo_Model (V.Model);
      Unit_Idx    : constant Natural := (if V.Model.Units = M.Units_Imperial then 0 else 1);
      Seg_Idx     : constant Natural := M.Chart_Mode'Pos (V.Model.Chart);
      Title_S     : constant String :=
        (if V.Model.Chart = M.Chart_Aviation
         then "Aviation Weather (METAR / TAF)"
         else "Next 24 Hours");
      Fresh_Label : constant String :=
        (case City.Freshness is
            when M.Fresh_Live     => "Live " & Int_Img (City.Age_Minutes) & "m",
            when M.Fresh_Cached   => "Cached " & Int_Img (City.Age_Minutes) & "m",
            when M.Fresh_Updating => "Updating...",
            when M.Fresh_Error    => "Offline");
      Hint_S      : constant String :=
        (if V.Model.Chart /= M.Chart_Aviation and then V.Model.Hovered_Hour in M.Hour_Index
         then City.Hourly (V.Model.Hovered_Hour).Hour_Label
                (1 .. City.Hourly (V.Model.Hovered_Hour).Hour_Len)
              & Mid_Dot_UTF8 & M.Format_Temp (City.Hourly (V.Model.Hovered_Hour).Temp_C10, V.Model.Units)
              & Mid_Dot_UTF8 & "Precip " & Int_Img (City.Hourly (V.Model.Hovered_Hour).Precip_Pct) & "%"
              & Mid_Dot_UTF8 & M.Format_Wind_Speed (City.Hourly (V.Model.Hovered_Hour).Wind_Kph10, V.Model.Units)
         else (case V.Model.Chart is
                  when M.Chart_Temperature => "Hover any hour to inspect",
                  when M.Chart_Precip      => "Hourly rain chance (%)",
                  when M.Chart_Wind        =>
                     "Sustained wind (" & (if V.Model.Units = M.Units_Imperial then "mph" else "km/h") & ")",
                  when M.Chart_Aviation    => "NOAA AWC" & Mid_Dot_UTF8 & Av.ICAO));
      Hint_Style  : constant B.Text_Style :=
        (if V.Model.Chart /= M.Chart_Aviation and then V.Model.Hovered_Hour in M.Hour_Index
         then B.Body_Text else B.Muted_Text);
      Chart_H     : constant Natural := (if Bounds.h >= 680 then 134 else 128);
      Table_H     : constant Natural := HEADER_HEIGHT + M.Max_Daily * ROW_HEIGHT + 4;
   begin
      Action := Action_None;
      V.Last_Bounds := Bounds;
      if not V.Symbols_Loaded then
         Load_Symbols (V);
      end if;

      TT.Clear (V.Tips);
      UI.Fill_Rect (C, Bounds, Colors.face);
      if Bounds.w < 240 or else Bounds.h < 180 then
         return;
      end if;

      ------------------------------------------------------------------------
      --  Build declarative CuBit.UI.Boxes tree for Body_Bounds
      ------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         --  1. Top Toolbar
         B.Begin_Toolbar (V.Layout, Spacing => Metrics.Space_S);
            B.Add_Block
              (V.Layout, ID_COMBO_SLOT,
               B.Expand_Hint (Minimum => 136, Preferred => 188),
               B.Fixed_Hint (CONTROL_HEIGHT));
            BR.Add_Icon_Button
              (V.Layout, "Add City", ID_BTN_ADD,
               Icon_Slot => Sym_Slot (Sym_Add_City),
               Icon_Size => 16);
            BR.Add_Icon_Button
              (V.Layout, "Refresh", ID_BTN_REFRESH,
               Icon_Slot => Sym_Slot (Sym_Refresh),
               Icon_Size => 16,
               Shortcut  => CHORD_REFRESH);
            B.Add_Glue (V.Layout);
            B.Add_Segmented (V.Layout, UNIT_OPTIONS, Unit_Idx, ID_SEG_UNITS);
            if City.Freshness = M.Fresh_Error then
               B.Add_Badge (V.Layout, "Offline", B.Badge_Danger);
            else
               B.Add_Label (V.Layout, Fresh_Label, B.Muted_Text);
            end if;
            B.Add_Context_Help
              (V.Layout, ID_HELP_SOURCES,
               Title => "Weather & Location",
               Text  => "Live forecasts from Open-Meteo and NOAA AWC aviation feeds." & ASCII.LF
                        & "Your selected location stays synchronized with Settings > Region & Time "
                        & "and publishes a 7-day forecast to Calendar. Only coordinates and station "
                        & "codes are requested over TLS.");
         B.End_Box (V.Layout);

         --  2. Main Scrollable Content
         B.Begin_Scroll
           (V.Layout, ID_MAIN_SCROLL,
            Scroll_Y   => V.Scroll_Y,
            Min_Height => 120,
            Padding    => 0,
            Spacing    => Metrics.Space_S);

            --  2a. Upper Hero: Current Conditions + Atmosphere & Sun
            if Narrow then
               B.Begin_Column (V.Layout, Spacing => Metrics.Space_S, Width_Growth => B.Fill);
            else
               B.Begin_Row (V.Layout, Spacing => Metrics.Space_M, Align => B.Align_Start, Width_Growth => B.Fill);
            end if;

               B.Begin_Section
                 (V.Layout, "Current Conditions",
                  Padding       => Metrics.Space_M,
                  Spacing       => Metrics.Space_S,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);
                  B.Add_Block
                    (V.Layout, ID_HERO_BLOCK,
                     B.Expand_Hint (Minimum => 240, Preferred => 360),
                     B.Fixed_Hint (64));
                  B.Add_Separator (V.Layout);
                  B.Begin_Flow_Row (V.Layout, Spacing => Metrics.Space_XL, Row_Spacing => Metrics.Space_XS);
                     if City.UV_Index >= 8 then
                        B.Add_Badge (V.Layout, M.UV_Label (City.UV_Index), B.Badge_Danger);
                     else
                        B.Add_Label (V.Layout, M.UV_Label (City.UV_Index), B.Muted_Text);
                     end if;
                     B.Add_Label (V.Layout, "Precip " & Int_Img (City.Precip_Pct) & "%", B.Muted_Text);
                     if City.AQI >= 101 then
                        B.Add_Badge (V.Layout, "Poor AQI " & Int_Img (City.AQI), B.Badge_Danger);
                     else
                        B.Add_Label (V.Layout, M.AQI_Label (City.AQI), B.Muted_Text);
                     end if;
                     if City.Cond = M.Cond_Thunderstorm then
                        B.Add_Badge (V.Layout, "Storm Alert", B.Badge_Danger);
                     end if;
                     if Av.Flight_Cat in M.Cat_IFR | M.Cat_LIFR then
                        B.Add_Badge (V.Layout, Av.ICAO & " " & M.Flight_Cat_Label (Av.Flight_Cat), B.Badge_Danger);
                     else
                        B.Add_Label (V.Layout, Av.ICAO & " " & M.Flight_Cat_Label (Av.Flight_Cat), B.Muted_Text);
                     end if;
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               B.Begin_Section
                 (V.Layout, "Atmosphere & Sun",
                  Padding       => Metrics.Space_M,
                  Spacing       => Metrics.Space_S,
                  Width_Growth  => B.Fill,
                  Height_Growth => B.Fill);
                  B.Begin_Row (V.Layout, Spacing => Metrics.Space_L, Align => B.Align_Start, Width_Growth => B.Fill);
                     B.Begin_Form (V.Layout, Row_Spacing => Metrics.Space_S, Label_Gap => Metrics.Space_M);
                        B.Begin_Form_Row (V.Layout, "Wind", Label_Style => B.Muted_Text, Spacing => Metrics.Space_S);
                           B.Add_Icon (V.Layout, Sym_Slot (Sym_Wind), Edge => 16);
                           B.Add_Label (V.Layout, M.Format_Wind (City.Wind_Kph10, City.Wind_Deg, V.Model.Units), B.Body_Text);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "Dew Point", Label_Style => B.Muted_Text, Spacing => Metrics.Space_S);
                           B.Add_Icon (V.Layout, Sym_Slot (Sym_Temp), Edge => 16);
                           B.Add_Label (V.Layout, M.Format_Temp (City.Dew_C10, V.Model.Units), B.Body_Text);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "Visibility", Label_Style => B.Muted_Text, Spacing => Metrics.Space_S);
                           B.Add_Icon (V.Layout, Sym_Slot (Sym_Air_Quality), Edge => 16);
                           B.Add_Label (V.Layout, M.Format_Visibility (City.Vis_Km10, V.Model.Units), B.Body_Text);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);

                     B.Begin_Form (V.Layout, Row_Spacing => Metrics.Space_S, Label_Gap => Metrics.Space_M);
                        B.Begin_Form_Row (V.Layout, "Humidity", Label_Style => B.Muted_Text, Spacing => Metrics.Space_S);
                           B.Add_Icon (V.Layout, Sym_Slot (Sym_Humidity), Edge => 16);
                           B.Add_Label (V.Layout, Int_Img (City.Humidity_Pct) & "%", B.Body_Text);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "Pressure", Label_Style => B.Muted_Text, Spacing => Metrics.Space_S);
                           B.Add_Icon (V.Layout, Sym_Slot (Sym_Pressure), Edge => 16);
                           B.Add_Label (V.Layout, Int_Img (City.Pressure_Hpa) & " hPa", B.Body_Text);
                        B.End_Box (V.Layout);
                        B.Begin_Form_Row (V.Layout, "Sun", Label_Style => B.Muted_Text, Spacing => Metrics.Space_S);
                           B.Add_Icon (V.Layout, Sym_Slot (Sym_Daylight), Edge => 16);
                           B.Add_Label (V.Layout, City.Sunrise & "-" & City.Sunset, B.Body_Text);
                        B.End_Box (V.Layout);
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);
            B.End_Box (V.Layout);

            --  2b. Middle Section: Next 24 Hours Chart or Aviation METAR/TAF
            B.Begin_Section
              (V.Layout, Title_S,
               Padding      => Metrics.Space_M,
               Spacing      => Metrics.Space_S,
               Width_Growth => B.Fill);
               B.Begin_Flow_Row (V.Layout, Spacing => Metrics.Space_M, Row_Spacing => Metrics.Space_XS);
                  B.Add_Segmented (V.Layout, CHART_OPTIONS, Seg_Idx, ID_SEG_CHART);
                  B.Add_Context_Help
                    (V.Layout, ID_HELP_AVIATION,
                     Title => "Hourly & Aviation",
                     Text  => "Switch between 24-hour curves and NOAA AWC aviation briefings." & ASCII.LF
                              & "Hover any hour to inspect temperature, precipitation probability, and wind. "
                              & "Aviation mode decodes METAR ceiling, visibility, density altitude, wind compass, and TAF.");
                  B.Add_Label (V.Layout, Hint_S, Hint_Style);
               B.End_Box (V.Layout);

               if V.Model.Chart = M.Chart_Aviation then
                  declare
                     Wind_Str : constant String :=
                       Int_Img (Av.Wind_Deg) & Deg_UTF8 & " @ " & Int_Img (Av.Wind_Kt) & " kt"
                       & (if Av.Gust_Kt > 0 then " (G" & Int_Img (Av.Gust_Kt) & ")" else "");
                     Vis_Str  : constant String :=
                       Int_Img (Av.Vis_SM10 / 10) & "." & Int_Img (Av.Vis_SM10 mod 10) & " SM";
                     TD_Str   : constant String :=
                       Int_Img (Av.Temp_C) & Deg_UTF8 & "C / " & Int_Img (Av.Dewpoint_C) & Deg_UTF8 & "C"
                       & Mid_Dot_UTF8 & "DA " & Int_Img (Av.Density_Alt_Ft) & " ft";
                     Cat_Tag  : constant String := Av.ICAO & " " & M.Flight_Cat_Label (Av.Flight_Cat);
                  begin
                     B.Begin_Panel (V.Layout, Sunken => True, Padding => Metrics.Space_M, Spacing => Metrics.Space_S);
                        B.Begin_Row (V.Layout, Spacing => Metrics.Space_L, Align => B.Align_Start, Width_Growth => B.Fill);
                           B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Align => B.Align_Center);
                              B.Add_Block
                                (V.Layout, ID_COMPASS_BLOCK,
                                 B.Fixed_Hint (72), B.Fixed_Hint (66));
                              if Av.Flight_Cat in M.Cat_IFR | M.Cat_LIFR then
                                 B.Add_Badge (V.Layout, Cat_Tag, B.Badge_Danger);
                              else
                                 B.Add_Label (V.Layout, Cat_Tag, B.Heading_Text);
                              end if;
                           B.End_Box (V.Layout);

                           if Narrow then
                              B.Begin_Column (V.Layout, Spacing => Metrics.Space_XS, Width_Growth => B.Fill);
                           else
                              B.Begin_Row (V.Layout, Spacing => Metrics.Space_L, Align => B.Align_Start, Width_Growth => B.Fill);
                           end if;
                              B.Begin_Form (V.Layout, Row_Spacing => Metrics.Space_XS, Label_Gap => Metrics.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Station", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, Av.ICAO & " (" & Av.Observed_UTC (1 .. Av.Obs_Len) & ")", B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Ceiling", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, M.Format_Ceiling (Av), B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Wind", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, Wind_Str, B.Body_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);

                              B.Begin_Form (V.Layout, Row_Spacing => Metrics.Space_XS, Label_Gap => Metrics.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Altimeter", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, M.Format_Altimeter (Av.Altimeter_In100), B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Visibility", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, Vis_Str, B.Body_Text);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Temp / DA", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, TD_Str, B.Body_Text);
                                 B.End_Box (V.Layout);
                              B.End_Box (V.Layout);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Add_Separator (V.Layout);
                        B.Add_Wrapping_Label
                          (V.Layout, "METAR: " & Av.Raw_METAR (1 .. Av.Raw_METAR_Len), B.Code_Text);
                        if Av.Raw_TAF_Len > 0 then
                           B.Add_Wrapping_Label
                             (V.Layout, "TAF:   " & Av.Raw_TAF (1 .. Av.Raw_TAF_Len), B.Code_Text);
                        end if;
                     B.End_Box (V.Layout);
                  end;
               else
                  B.Add_Block
                    (V.Layout, ID_PLOT_BLOCK,
                     B.Expand_Hint (Minimum => 280),
                     B.Fixed_Hint (Chart_H));
               end if;
            B.End_Box (V.Layout);

            --  2c. Bottom Section: 7-Day Forecast Table
            B.Begin_Section
              (V.Layout, "7-Day Forecast",
               Padding      => Metrics.Space_M,
               Spacing      => Metrics.Space_XS,
               Width_Growth => B.Fill);
               B.Add_Block
                 (V.Layout, ID_DAILY_BLOCK,
                  B.Expand_Hint (Minimum => 560),
                  B.Fixed_Hint (Table_H));
            B.End_Box (V.Layout);

         B.End_Box (V.Layout);

         --  3. Quiet Status Bar
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Body_Bounds);

      --  Record clamped scroll geometry for wheel & custom block clipping.
      declare
         Bar_R     : UI.Rect;
         Content_H : Natural;
         Clamped_S : Natural;
         Needs_Bar : Boolean;
      begin
         B.Scroll_Info
           (V.Layout, ID_MAIN_SCROLL,
            V.Scroll_Viewport, Bar_R, Content_H, V.Scroll_Max, Clamped_S, Needs_Bar);
         V.Scroll_Y := Clamped_S;
      end;

      --  Draw the Boxes layout tree (idle UI_State if a modal covers the window).
      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => V.Activate_Help,
            others => <>);
         Idle_St : State.UI_State;
         Dummy_M : Controls.Control_Map;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Open then
            BR.Draw (C, Idle_St, Dummy_M, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Damage, Retained_Input => False, Extras => Extras);
            V.Scroll_Y := Natural'Min (V.Scroll_Max, BR.Scroll_Value_Of (V.Layout, ID_MAIN_SCROLL));
         end if;
         Current_View := null;
         V.Activate_Help := Controls.NO_CONTROL;
      end;

      --  Dispatch immediate-mode Boxes widget activations (only when no modal is open).
      if not Modal_Open then
         if BR.Activated (V.Layout, ID_BTN_ADD) then
            Open_Add_Modal (V, UI_St);
            Action := Action_State_Changed;
         elsif BR.Activated (V.Layout, ID_BTN_REFRESH) then
            V.Model.Cities (V.Model.Active_City).Freshness := M.Fresh_Updating;
            Action := Action_Refresh_Requested;
         elsif BR.Activated (V.Layout, ID_SEG_UNITS) then
            declare
               New_U : constant Natural := BR.Value_Of (V.Layout, ID_SEG_UNITS);
            begin
               M.Set_Units (V.Model, (if New_U = 0 then M.Units_Imperial else M.Units_Metric));
               Action := Action_Units_Changed;
            end;
         elsif BR.Activated (V.Layout, ID_SEG_CHART) then
            declare
               New_C : constant Natural := BR.Value_Of (V.Layout, ID_SEG_CHART);
            begin
               if New_C <= M.Chart_Mode'Pos (M.Chart_Mode'Last) then
                  M.Set_Chart (V.Model, M.Chart_Mode'Val (New_C));
                  Action := Action_State_Changed;
               end if;
            end;
         end if;
      end if;

      --  Draw custom visual blocks clipped cleanly to the scroll viewport.
      Draw_Hero_Visual
        (V, BR.Clipped_Canvas (C, V.Layout, ID_HERO_BLOCK),
         B.Bounds (V.Layout, ID_HERO_BLOCK), Colors);

      if V.Model.Chart = M.Chart_Aviation then
         declare
            Comp_R : constant UI.Rect := B.Bounds (V.Layout, ID_COMPASS_BLOCK);
         begin
            V.Plot_Rect := (others => 0);
            if not UI.Is_Empty (Comp_R) then
               Weather_Icons.Draw_Wind_Compass
                 (BR.Clipped_Canvas (C, V.Layout, ID_COMPASS_BLOCK),
                  V.Icons, Comp_R.x + (if Comp_R.w > 64 then (Comp_R.w - 64) / 2 else 0),
                  Comp_R.y + 1, Av.Wind_Deg, Av.Flight_Cat);
            end if;
         end;
      else
         Draw_Hourly_Chart
           (V, BR.Clipped_Canvas (C, V.Layout, ID_PLOT_BLOCK),
            B.Bounds (V.Layout, ID_PLOT_BLOCK), Colors);
      end if;

      Draw_Daily_Table
        (V, BR.Clipped_Canvas (C, V.Layout, ID_DAILY_BLOCK),
         UI_St, Map, B.Bounds (V.Layout, ID_DAILY_BLOCK), Damage, Colors,
         Register => not Modal_Open);

      --  Quiet bottom status bar with raised 3D shortcut keycaps.
      declare
         Line    : SL.Line;
         Lead_S  : constant String :=
           (case City.Freshness is
               when M.Fresh_Updating => "Refreshing live forecast...",
               when M.Fresh_Error    => "Offline" & Mid_Dot_UTF8 & "showing cached forecast",
               when others           => "");
         Right_S : constant String :=
           Av.ICAO & Mid_Dot_UTF8 & M.Format_Coords (City.Lat_E2, City.Lon_E2);
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_REFRESH,  "Refresh");
         SL.Add_Hint (Line, CHORD_UNITS,    "Units");
         SL.Add_Hint (Line, CHORD_AV,       "Aviation");
         SL.Add_Hint (Line, CHORD_NEW_CITY, "Add city");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_S, Line, Right_S);
      end;

      --  Top-layer toolbar ComboBox & Menu Bar.
      declare
         Combo_R : constant UI.Rect := B.Bounds (V.Layout, ID_COMBO_SLOT);
         Dummy_M : Controls.Control_Map;
      begin
         if Modal_Open then
            Combo.Draw (C, Dummy_M, V.City_Combo, City_Def, ID_CITY_COMBO, Combo_R, Colors, Focused => False);
            Menus.Draw (C, Dummy_M, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
                        Popup_Width => Menus.Required_Width (Menu_Def));
         else
            Combo.Draw
              (C, Map, V.City_Combo, City_Def, ID_CITY_COMBO, Combo_R, Colors,
               Focused => (UI_St.keyboardItem = State.Widget_ID (ID_CITY_COMBO)));
            Menus.Draw
              (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
               Popup_Width => Menus.Required_Width (Menu_Def));
         end if;
      end;

      --  Auto-sized Add City Modal (clears Map so background controls never overlap).
      if V.Add_Modal then
         declare
            Modal_Box : UI.Rect;
         begin
            Controls.Clear (Map);
            B.Clear (V.Modal_Layout);
            B.Begin_Modal
              (V.Modal_Layout, "Add Location",
               Padding   => Metrics.Space_L,
               Spacing   => Metrics.Space_M,
               Min_Width => 380);
               B.Add_Wrapping_Label
                 (V.Modal_Layout,
                  "Enter a US ZIP code, city name, or 4-letter ICAO code (for example 80202, Seattle, or KORD).",
                  B.Muted_Text);
               B.Add_Text_Field
                 (V.Modal_Layout, City_Edits.Content (V.Add_Edit), ID_MODAL_EDIT,
                  Min_Width       => 260,
                  Pref_Width      => 340,
                  Fill            => True,
                  Accessible_Name => "Location query");
               if V.Add_Err_Len > 0 then
                  B.Add_Badge (V.Modal_Layout, V.Add_Error (1 .. V.Add_Err_Len), B.Badge_Danger);
               end if;
               B.Begin_Action_Bar (V.Modal_Layout, Spacing => Metrics.Space_S);
                  BR.Add_Button (V.Modal_Layout, "Cancel", ID_MODAL_CANCEL, Shortcut => CHORD_ESC);
                  BR.Add_Button
                    (V.Modal_Layout, "Add", ID_MODAL_OK,
                     Tone     => B.Button_Accent,
                     Shortcut => CHORD_ENTER);
               B.End_Box (V.Modal_Layout);
            B.End_Box (V.Modal_Layout);

            B.Arrange_Modal (V.Modal_Layout, Bounds, Modal_Box);
            pragma Unreferenced (Modal_Box);

            UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
            UI_St.textCursor := City_Edits.Cursor (V.Add_Edit) - 1;
            UI_St.textSelectionStart := City_Edits.Selection_First (V.Add_Edit) - 1;
            UI_St.textSelectionEnd := City_Edits.Selection_Last (V.Add_Edit) - 1;

            BR.Draw (C, UI_St, Map, V.Modal_Layout, Colors, Damage, Retained_Input => False);

            if BR.Activated (V.Modal_Layout, ID_MODAL_CANCEL) then
               V.Add_Modal := False;
               UI_St.keyboardItem := State.NO_ITEM;
               Action := Action_State_Changed;
            elsif BR.Activated (V.Modal_Layout, ID_MODAL_OK) then
               Commit_Add_Modal (V, UI_St, Action);
            end if;
         end;
      elsif MD.Is_Open (V.Help_Dialog) then
         Controls.Clear (Map);
         MD.Draw (C, V.Help_Dialog, Bounds, Colors, UI_St.pointer.x, UI_St.pointer.y);
      else
         TT.Draw (C, V.Tip, V.Tips, Bounds, Colors);
      end if;
   end Render;

   ---------------------------------------------------------------------------
   --  Keyboard, Text, Pointer, Wheel & Tooltip Handling
   ---------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      K       : constant Keys.Key := Pressed.Pressed;
      Tip_Dmg : UI.Rect;
   begin
      Changed := False;
      Action := Action_None;
      TT.Dismiss (V.Tip, Tip_Dmg);
      pragma Warnings (Off, Tip_Dmg);

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (V.Help_Dialog, Pressed, Ans);
            pragma Unreferenced (Ans);
            Changed := True;
            return;
         end;
      end if;

      if V.Add_Modal then
         if K = Keys.Escape then
            V.Add_Modal := False;
            UI_St.keyboardItem := State.NO_ITEM;
            Changed := True;
            return;
         elsif K = Keys.Enter then
            Commit_Add_Modal (V, UI_St, Action);
            Changed := True;
            return;
         else
            declare
               Has_Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
               Ed        : Boolean := False;
            begin
               case K is
                  when Keys.Backspace => City_Edits.Backspace (V.Add_Edit, Ed); Changed := Ed;
                  when Keys.Delete    => City_Edits.Delete_Forward (V.Add_Edit, Ed); Changed := Ed;
                  when Keys.Left      => City_Edits.Move (V.Add_Edit, City_Edits.Move_Left, Has_Shift); Changed := True;
                  when Keys.Right     => City_Edits.Move (V.Add_Edit, City_Edits.Move_Right, Has_Shift); Changed := True;
                  when others         => null;
               end case;
            end;
            return;
         end if;
      end if;

      if Combo.Is_Open (V.City_Combo) then
         declare
            Def          : constant Combo.Model := Build_City_Combo_Model (V.Model);
            C_Chg, C_Hnd : Boolean := False;
            CK           : Combo.Key := Combo.Cancel;
         begin
            case K is
               when Keys.Up     => CK := Combo.Up;
               when Keys.Down   => CK := Combo.Down;
               when Keys.Enter  => CK := Combo.Commit;
               when Keys.Escape => CK := Combo.Cancel;
               when others      => return;
            end case;
            Combo.Handle_Key (V.City_Combo, Def, CK, C_Chg, C_Hnd);
            if C_Chg and then Combo.Selection (V.City_Combo) in 1 .. V.Model.Count then
               M.Select_City (V.Model, Combo.Selection (V.City_Combo));
               Action := Action_City_Changed;
            end if;
            if C_Hnd then
               Changed := True;
               return;
            end if;
         end;
      end if;

      if Pressed.Modifiers (Keys.Ctrl) and then not Pressed.Modifiers (Keys.Alt)
        and then not Pressed.Modifiers (Keys.Shift)
      then
         if K = Keys.Q then
            Action := Action_Close;
            Changed := True;
            return;
         elsif K = Keys.N then
            Dispatch_Menu_Command (V, UI_St, CMD_ADD_CITY, Action);
            Changed := True;
            return;
         end if;
      end if;

      declare
         Menu_Def : constant Menus.Model := Build_Menu_Model (V);
         Cmd      : Natural := 0;
         M_Hand   : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, Menu_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            if Cmd /= 0 then
               Dispatch_Menu_Command (V, UI_St, Cmd, Action);
            end if;
            Changed := True;
            return;
         end if;
      end;

      case K is
         when Keys.R =>
            V.Model.Cities (V.Model.Active_City).Freshness := M.Fresh_Updating;
            Action := Action_Refresh_Requested;
            Changed := True;
         when Keys.U =>
            M.Toggle_Units (V.Model);
            Action := Action_Units_Changed;
            Changed := True;
         when Keys.A =>
            M.Set_Chart (V.Model, (if V.Model.Chart = M.Chart_Aviation then M.Chart_Temperature else M.Chart_Aviation));
            Action := Action_State_Changed;
            Changed := True;
         when Keys.Left_Bracket =>
            M.Prev_City (V.Model);
            Sync_Combo (V);
            Action := Action_City_Changed;
            Changed := True;
         when Keys.Right_Bracket =>
            M.Next_City (V.Model);
            Sync_Combo (V);
            Action := Action_City_Changed;
            Changed := True;
         when Keys.Equals =>
            Open_Add_Modal (V, UI_St);
            Changed := True;
         when Keys.Up =>
            if V.Model.Selected_Day > 1 then
               V.Model.Selected_Day := V.Model.Selected_Day - 1;
               Changed := True;
            end if;
         when Keys.Down =>
            if V.Model.Selected_Day < M.Max_Daily then
               V.Model.Selected_Day := V.Model.Selected_Day + 1;
               Changed := True;
            end if;
         when Keys.Digit_1 =>
            M.Set_Chart (V.Model, M.Chart_Temperature);
            Changed := True;
         when Keys.Digit_2 =>
            M.Set_Chart (V.Model, M.Chart_Precip);
            Changed := True;
         when Keys.Digit_3 =>
            M.Set_Chart (V.Model, M.Chart_Wind);
            Changed := True;
         when Keys.Digit_4 =>
            M.Set_Chart (V.Model, M.Chart_Aviation);
            Changed := True;
         when others =>
            null;
      end case;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      Inserted : Boolean := False;
   begin
      Changed := False;
      Action := Action_None;
      if MD.Is_Open (V.Help_Dialog) then
         MD.Handle_Text (V.Help_Dialog, Text);
         Changed := True;
         return;
      end if;
      if V.Add_Modal and then Text'Length > 0 then
         City_Edits.Insert (V.Add_Edit, Text, Inserted);
         Changed := Inserted;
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
      Target                   : constant Controls.Control_ID := Controls.Hit (Map, X, Y);
      Def                      : constant Combo.Model := Build_City_Combo_Model (V.Model);
      Combo_Chg, Combo_Handled : Boolean := False;
      Tip_Dmg                  : UI.Rect;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;

      if Action_P = Controls.Pointer_Press then
         TT.Dismiss (V.Tip, Tip_Dmg);
      end if;
      pragma Warnings (Off, Tip_Dmg);

      if MD.Is_Open (V.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Pointer (V.Help_Dialog, Action_P, X, Y, Ans);
            pragma Unreferenced (Ans);
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

      if not V.Add_Modal and then
        (Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target))
      then
         declare
            Menu_Def : constant Menus.Model := Build_Menu_Model (V);
            Cmd      : Natural := 0;
            M_Hand   : Boolean := False;
         begin
            Menus.Handle_Pointer (V.Menu_State, Menu_Def, Map, ID_MENU_BASE, Target, Action_P, Cmd, M_Hand);
            if M_Hand then
               if Cmd /= 0 then
                  Dispatch_Menu_Command (V, UI_St, Cmd, Action);
               end if;
               Consumed := True;
               Changed := True;
               return;
            end if;
         end;
      end if;

      if not V.Add_Modal and then
        (Combo.Is_Open (V.City_Combo) or else Combo.Is_Combo_Control (ID_CITY_COMBO, Target))
      then
         Combo.Handle_Pointer
           (V.City_Combo, Def, Map, ID_CITY_COMBO, Target, Action_P, Combo_Chg, Combo_Handled);
         if Combo_Chg and then Combo.Selection (V.City_Combo) in 1 .. V.Model.Count then
            M.Select_City (V.Model, Combo.Selection (V.City_Combo));
            Action := Action_City_Changed;
         end if;
         if Combo_Handled then
            Consumed := True;
            Changed := True;
            return;
         end if;
      end if;

      --  Hourly chart hover / click inspection.
      if not V.Add_Modal and then V.Model.Chart /= M.Chart_Aviation
        and then Point_In (V.Plot_Rect, X, Y)
      then
         declare
            Plot_L : constant Natural := V.Plot_Rect.x + 50;
            Plot_W : constant Natural := (if V.Plot_Rect.w > 70 then V.Plot_Rect.w - 70 else 1);
            Rel_X  : constant Natural := (if X > Plot_L then X - Plot_L else 0);
            Idx    : constant Natural :=
              Natural'Min (M.Max_Hourly, 1 + (Rel_X * (M.Max_Hourly - 1) + Plot_W / 2) / Plot_W);
         begin
            if Idx /= V.Model.Hovered_Hour then
               V.Model.Hovered_Hour := Idx;
               Changed := True;
            end if;
         end;
      elsif V.Model.Hovered_Hour /= 0 and then Action_P = Controls.Pointer_Move then
         V.Model.Hovered_Hour := 0;
         Changed := True;
      end if;

      --  7-Day Forecast table hover & row click.
      if not V.Add_Modal and then Point_In (V.Table_Rows, X, Y) then
         declare
            Daily_Box : constant UI.Rect := B.Bounds (V.Layout, ID_DAILY_BLOCK);
            Rows_Top  : constant Natural := Daily_Box.y + 1 + HEADER_HEIGHT;
         begin
            if Y >= Rows_Top then
               declare
                  Row_Hit : constant Natural := 1 + (Y - Rows_Top) / ROW_HEIGHT;
               begin
                  if Row_Hit in M.Day_Index then
                     if Action_P = Controls.Pointer_Press then
                        V.Model.Selected_Day := Row_Hit;
                        Changed := True;
                     elsif Row_Hit /= V.Hovered_Day then
                        V.Hovered_Day := Row_Hit;
                        Changed := True;
                     end if;
                  end if;
               end;
            end if;
         end;
      elsif V.Hovered_Day /= 0 and then Action_P = Controls.Pointer_Move then
         V.Hovered_Day := 0;
         Changed := True;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      Delta_Y : Integer;
      Changed : out Boolean)
   is
      Step   : constant Integer := 3 * ROW_HEIGHT;
      Next_Y : Integer;
      Old_Y  : constant Natural := V.Scroll_Y;
      Dmg    : UI.Rect;
   begin
      Changed := False;
      if V.Add_Modal or else MD.Is_Open (V.Help_Dialog) or else V.Scroll_Max = 0 then
         return;
      end if;
      TT.Dismiss (V.Tip, Dmg);
      pragma Warnings (Off, Dmg);
      Next_Y := Integer (V.Scroll_Y) - Delta_Y * Step;
      if Next_Y < 0 then
         V.Scroll_Y := 0;
      elsif Next_Y > Integer (V.Scroll_Max) then
         V.Scroll_Y := V.Scroll_Max;
      else
         V.Scroll_Y := Natural (Next_Y);
      end if;
      Changed := (V.Scroll_Y /= Old_Y);
   end Handle_Wheel;

   procedure Pointer_Tooltip
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      if V.Add_Modal or else MD.Is_Open (V.Help_Dialog) then
         Damage := (others => 0);
         return;
      end if;
      TT.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Tooltip;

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
end Weather_View;
