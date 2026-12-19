------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Weather_View: CuBit Alloy 3D-beveled workstation weather
--  app with CVIF vector icons, 24h temperature/precip/wind charts, decoded
--  NOAA AWC aviation METAR/TAF briefing + live wind compass, and 7-day table.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Charts_Palette;
with Charts_Value_Axis;
with CuBit.UI.Icons;
with CuBit.UI.Layout.Stacks;
with CuBit.UI.Status_Lines;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Weather_View is
   package Keys    renames CuBit.Keys;
   package Widgets renames CuBit.UI.Widgets;
   package Stacks  renames CuBit.UI.Layout.Stacks;
   package SL      renames CuBit.UI.Status_Lines;
   package Metrics renames CuBit.UI_Metrics;
   use type Keys.Key, Controls.Pointer_Action, State.Widget_ID,
            M.Unit_System, M.Chart_Mode, M.Flight_Category, M.Data_Freshness;

   --  Disjoint Control_IDs.
   ID_BTN_ADD      : constant Controls.Control_ID := 10;
   ID_BTN_REFRESH  : constant Controls.Control_ID := 11;
   ID_SEG_UNITS    : constant Controls.Control_ID := 20; -- 20 .. 21
   ID_SEG_CHART    : constant Controls.Control_ID := 30; -- 30 .. 33
   ID_DAY_SURF     : constant Controls.Control_ID := 40;
   ID_MODAL_EDIT   : constant Controls.Control_ID := 50;
   ID_MODAL_OK     : constant Controls.Control_ID := 51;
   ID_MODAL_CANCEL : constant Controls.Control_ID := 52;
   ID_COL_BASE     : constant Tables.Column_ID_Base := 100; -- 100 .. 115
   ID_CITY_COMBO   : constant Combo.ID_Base := 200;         -- 200 .. 266
   ID_MENU_BASE    : constant Menus.ID_Base := 500;         -- 500 .. 572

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
   CHORD_CLOSE     : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_NEW_CITY  : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.N);

   Deg_UTF8 : constant String := Character'Val (16#C2#) & Character'Val (16#B0#);

   UNIT_IMP_TXT : aliased constant String := Deg_UTF8 & "F / mph";
   UNIT_MET_TXT : aliased constant String := Deg_UTF8 & "C / km/h";
   UNIT_LABELS  : constant Widgets.Tab_Title_List (1 .. 2) :=
     [UNIT_IMP_TXT'Access, UNIT_MET_TXT'Access];

   CHART_TEMP_TXT : aliased constant String := "Temperature";
   CHART_PREC_TXT : aliased constant String := "Precip %";
   CHART_WIND_TXT : aliased constant String := "Wind";
   CHART_AV_TXT   : aliased constant String := "Aviation";
   CHART_LABELS   : constant Widgets.Tab_Title_List (1 .. 4) :=
     [CHART_TEMP_TXT'Access, CHART_PREC_TXT'Access, CHART_WIND_TXT'Access, CHART_AV_TXT'Access];

   CHORD_REFRESH : constant Keys.Chord := Keys."+" (Keys.R);
   CHORD_UNITS   : constant Keys.Chord := Keys."+" (Keys.U);
   CHORD_AV      : constant Keys.Chord := Keys."+" (Keys.A);
   CHORD_ENTER   : constant Keys.Chord := Keys."+" (Keys.Enter);
   CHORD_ESC     : constant Keys.Chord := Keys."+" (Keys.Escape);

   CONTROL_HEIGHT : constant Positive := Metrics.Default_Button_Height;
   HEADER_HEIGHT  : constant Positive := Metrics.Header_Height;
   ROW_HEIGHT     : constant Positive := Metrics.Default_Row_Height;
   STATUS_HEIGHT  : constant Positive := Metrics.Header_Height;

   --  Static aliased storage for dynamic city ComboBox captions (zero heap,
   --  nominal subtype String so 'Access matches Combo_Boxes.Text cleanly).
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

   procedure Dispatch_Menu_Command
     (V      : in out View_State;
      UI_St  : in out State.UI_State;
      Cmd    : Natural;
      Action : out Host_Action)
   is
      Acc : Boolean := False;
   begin
      Action := Action_None;
      case Cmd is
         when CMD_ADD_CITY =>
            V.Add_Modal := True;
            V.Add_Err_Len := 0;
            City_Edits.Initialize (V.Add_Edit, "", Acc);
            pragma Unreferenced (Acc);
            UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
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

   procedure Initialize (V : out View_State; Seed_Demo : Boolean := False) is
      Accepted : Boolean := False;
      Def      : Combo.Model;
   begin
      M.Init_Default (V.Model, Seed_Demo => Seed_Demo);
      V.Icons := (others => <>);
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

      --  7-Day Forecast columns: Day, Condition, Low, Week Range, High, Precip, Wind.
      V.Day_Columns.Count := 7;
      V.Day_Columns.Flexible := 4;
      V.Day_Columns.Cell_Padding := 6;
      V.Day_Columns.Width (1 .. 7) := [160, 168, 60, 184, 60, 110, 130];
      V.Day_Columns.Minimum (1 .. 7) := [110, 110, 50, 96, 50, 82, 92];
   end Initialize;

   ---------------------------------------------------------------------------
   --  Integer line & dot rasterizers for the 24-hour chart (zero floats)
   ---------------------------------------------------------------------------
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
     (C : UI.Canvas; CX, CY : Natural; Ink : UI.Color; Highlight : Boolean := False)
   is
   begin
      if CX < 4 or else CY < 4 then
         return;
      end if;
      if Highlight then
         UI.Fill_Rect (C, (CX - 4, CY - 4, 9, 9), Ink);
         UI.Fill_Rect (C, (CX - 2, CY - 2, 5, 5), 16#FFFFFF#);
      else
         UI.Fill_Rect (C, (CX - 3, CY - 2, 7, 5), Ink);
         UI.Fill_Rect (C, (CX - 2, CY - 3, 5, 7), Ink);
      end if;
   end Draw_Dot;

   function Temp_Band_Color (C10 : Integer) return UI.Color is
      --  Smooth temperature palette (tenths of C):
      --  <= -5C icy indigo-blue, 0C frost cyan-blue, 10C cool cobalt/teal,
      --  18C mild emerald-gold, 26C+ warm amber-orange.
      C_Ice   : constant UI.Color := 16#3B82F6#; -- <= -5 C (23 F)
      C_Cold  : constant UI.Color := 16#38BDF8#; --  2 C (36 F)
      C_Mild  : constant UI.Color := 16#22B583#; -- 12 C (54 F)
      C_Warm  : constant UI.Color := 16#F59E0B#; -- 21 C (70 F)
      C_Hot   : constant UI.Color := 16#EA580C#; -- 30 C (86 F)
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
      Pad_X   : constant Natural := 10;
      Track_H : constant Natural := 10;
      Span    : constant Integer := Integer'Max (10, Week_Max - Week_Min);
   begin
      if Cell_R.w <= Pad_X * 2 + 16 or else Cell_R.h < Track_H + 4 then
         return;
      end if;
      declare
         TX : constant Natural := Cell_R.x + Pad_X;
         TY : constant Natural := Cell_R.y + (Cell_R.h - Track_H) / 2;
         TW : constant Natural := Cell_R.w - Pad_X * 2;
         Track_BG : constant UI.Color :=
           (if Selected
            then UI.Blend (Colors.darkShadow, Colors.selection, 110)
            else UI.Blend (Colors.panel, Colors.field, 140));
         In_W : constant Natural := (if TW > 2 then TW - 2 else 1);
         L_Off : constant Natural :=
           Natural'Min (In_W - 1, Natural (Integer'Max (0, ((Low_C10 - Week_Min) * Integer (In_W)) / Span)));
         R_Off : constant Natural :=
           Natural'Min (In_W, Natural'Max (L_Off + 6, Natural (Integer'Max (0, ((High_C10 - Week_Min) * Integer (In_W)) / Span))));
         Bar_W : constant Natural := (if R_Off > L_Off then R_Off - L_Off else 6);
      begin
         UI.Draw_Sunken_Box (C, (TX, TY, TW, Track_H), Track_BG, Colors);
         for DX in 0 .. Bar_W - 1 loop
            declare
               T_At : constant Integer :=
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
      Bar_W : constant Natural := 44;
      Bar_H : constant Natural := 8;
   begin
      if Cell_R.w < Bar_W + 46 or else Cell_R.h < Bar_H + 4 then
         return;
      end if;
      declare
         BX : constant Natural := Cell_R.x + 8;
         BY : constant Natural := Cell_R.y + (Cell_R.h - Bar_H) / 2;
         Track_BG : constant UI.Color :=
           (if Selected
            then UI.Blend (Colors.darkShadow, Colors.selection, 110)
            else UI.Blend (Colors.panel, Colors.field, 140));
         Fill_W : constant Natural := ((Natural'Min (100, Pct) * (Bar_W - 2)) + 50) / 100;
         Fill_C : constant UI.Color :=
           (if Selected then 16#93C5FD#
            elsif Pct >= 50 then Charts_Palette.Light_Series (1)
            elsif Pct >= 20 then Charts_Palette.Light_Ramp (5)
            else Charts_Palette.Light_Ramp (3));
      begin
         UI.Draw_Sunken_Box (C, (BX, BY, Bar_W, Bar_H), Track_BG, Colors);
         if Fill_W > 0 then
            UI.Fill_Rect (C, (BX + 1, BY + 1, Fill_W, Bar_H - 2), Fill_C);
         end if;
      end;
   end Draw_Precip_Bar;

   function Flight_Badge_Style (Cat : M.Flight_Category) return Widgets.Badge_Style is
   begin
      case Cat is
         when M.Cat_VFR              => return Widgets.Badge_Good;
         when M.Cat_MVFR             => return Widgets.Badge_Neutral;
         when M.Cat_IFR | M.Cat_LIFR => return Widgets.Badge_Danger;
      end case;
   end Flight_Badge_Style;

   ---------------------------------------------------------------------------
   --  24-Hour Curve Renderer (Temperature / Precip % / Wind)
   ---------------------------------------------------------------------------
   procedure Draw_Hourly_Chart
     (V      : in out View_State;
      C      : UI.Canvas;
      Area   : UI.Rect;
      Colors : UI.Theme)
   is
      City       : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
      Plot_Pad_L : constant Natural := 54;
      Plot_Pad_R : constant Natural := 22;
      Plot_Pad_T : constant Natural := 18;
      Plot_Pad_B : constant Natural := 32;

      Surface_BG : constant UI.Color := Colors.field;
      Grid_Color : constant UI.Color := UI.Blend (Colors.edge, Surface_BG, 65);
      Line_Color : constant UI.Color :=
        (case V.Model.Chart is
            when M.Chart_Temperature => Charts_Palette.Light_Series (1),
            when M.Chart_Precip      => Charts_Palette.Light_Series (3),
            when M.Chart_Wind        => Charts_Palette.Light_Series (2),
            when M.Chart_Aviation    => Charts_Palette.Light_Series (1));
      Tint_Top   : constant UI.Color := Charts_Palette.Mix (Line_Color, Surface_BG, 24);
      Precip_Bar : constant UI.Color := Charts_Palette.Light_Ramp (1);
      Precip_Cap : constant UI.Color := Charts_Palette.Light_Ramp (3);

      Vals   : array (M.Hour_Index) of Integer := [others => 0];
      Min_V  : Integer := Integer'Last;
      Max_V  : Integer := Integer'First;
      Y_Low  : Integer := 0;
      Y_High : Integer := 100;
      Ticks  : constant Positive := 4;
   begin
      UI.Draw_Sunken_Box (C, Area, Surface_BG, Colors);
      V.Plot_Rect := Area;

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
                 (if Area.x + Plot_Pad_L > LW + 10 then Area.x + Plot_Pad_L - LW - 10 else Area.x + 4);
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
            Draw_Dot (C, XS (I), YS (I), Line_Color, Highlight => (I = V.Model.Hovered_Hour));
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
                  UI.Draw_UI_Text_Transparent (C, LX, PY + PH + 8, Lbl, Colors.muted);
               end;
            end if;
         end loop;

         if V.Model.Hovered_Hour in M.Hour_Index then
            declare
               HI   : constant M.Hour_Index := V.Model.Hovered_Hour;
            begin
               UI.Fill_Rect (C, (XS (HI), PY, 1, PH), UI.Blend (Line_Color, Surface_BG, 110));
               Draw_Dot (C, XS (HI), YS (HI), Line_Color, Highlight => True);
            end;
         end if;
      end;
   end Draw_Hourly_Chart;

   ---------------------------------------------------------------------------
   --  Aviation Weather (METAR / TAF + Live CVIF Wind Compass) Briefing View
   ---------------------------------------------------------------------------
   procedure Draw_Aviation_Briefing
     (V      : in out View_State;
      C      : UI.Canvas;
      Area   : UI.Rect;
      Colors : UI.Theme)
   is
      City       : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
      Av         : M.Aviation_Report renames City.Aviation;
      Inner      : constant UI.Rect :=
        (Area.x + 12, Area.y + 7,
         (if Area.w > 24 then Area.w - 24 else 0),
         (if Area.h > 14 then Area.h - 14 else 0));
      Comp_Col_W : constant Natural := 104;
      Detail_X   : constant Natural := Inner.x + Comp_Col_W + 12;
      Detail_W   : constant Natural := (if Inner.w > Comp_Col_W + 12 then Inner.w - Comp_Col_W - 12 else 0);
      Col_W      : constant Natural := (if Detail_W > 16 then (Detail_W - 16) / 2 else 0);
      Row_H      : constant Natural := 20;
      Strip_Y    : constant Natural := Inner.y + 90;
   begin
      UI.Draw_Sunken_Box (C, Area, Colors.field, Colors);
      V.Plot_Rect := Area;
      if Inner.w < 200 or else Inner.h < 90 then
         return;
      end if;

      Weather_Icons.Draw_Wind_Compass
        (C, V.Icons, Inner.x + 18, Inner.y, Av.Wind_Deg, Av.Flight_Cat);
      declare
         Cat_Tag : constant String := Av.ICAO & " " & M.Flight_Cat_Label (Av.Flight_Cat);
         BW      : constant Natural := Natural'Min (Comp_Col_W, Widgets.Badge_Width (Cat_Tag));
         BX      : constant Natural := Inner.x + (Comp_Col_W - BW) / 2;
      begin
         Widgets.Badge (C, (BX, Inner.y + 62, BW, 19), Colors, Cat_Tag, Flight_Badge_Style (Av.Flight_Cat));
      end;

      if Col_W > 80 then
         declare
            Wind_Str : constant String :=
              Int_Img (Av.Wind_Deg) & Deg_UTF8 & " @ " & Int_Img (Av.Wind_Kt) & " kt"
              & (if Av.Gust_Kt > 0 then " (G" & Int_Img (Av.Gust_Kt) & ")" else "");
            Vis_Str  : constant String :=
              Int_Img (Av.Vis_SM10 / 10) & "." & Int_Img (Av.Vis_SM10 mod 10) & " SM";
            TD_Str   : constant String :=
              Int_Img (Av.Temp_C) & Deg_UTF8 & "C / " & Int_Img (Av.Dewpoint_C) & Deg_UTF8 & "C";
            DA_Str   : constant String := Int_Img (Av.Density_Alt_Ft) & " ft (Elev " & Int_Img (Av.Elevation_Ft) & " ft)";
            Col2_X   : constant Natural := Detail_X + Col_W + 16;
         begin
            Widgets.Key_Value (C, (Detail_X, Inner.y + 4,             Col_W, Row_H), Colors, "Station:",    Av.ICAO & " (" & Av.Observed_UTC (1 .. Av.Obs_Len) & ")");
            Widgets.Key_Value (C, (Detail_X, Inner.y + 4 + Row_H,     Col_W, Row_H), Colors, "Ceiling:",    M.Format_Ceiling (Av));
            Widgets.Key_Value (C, (Detail_X, Inner.y + 4 + Row_H * 2, Col_W, Row_H), Colors, "Wind:",       Wind_Str);

            Widgets.Key_Value (C, (Col2_X, Inner.y + 4,             Col_W, Row_H), Colors, "Altimeter:",  M.Format_Altimeter (Av.Altimeter_In100));
            Widgets.Key_Value (C, (Col2_X, Inner.y + 4 + Row_H,     Col_W, Row_H), Colors, "Visibility:", Vis_Str);
            Widgets.Key_Value (C, (Col2_X, Inner.y + 4 + Row_H * 2, Col_W, Row_H), Colors, "Temp / DA:",  TD_Str & "  |  " & DA_Str);
         end;
      end if;

      if Inner.y + Inner.h >= Strip_Y + 24 then
         declare
            Max_W  : constant Natural := (if Inner.w > 12 then Inner.w - 12 else 0);
            M_Line : constant String := "METAR: " & Av.Raw_METAR (1 .. Av.Raw_METAR_Len);
            T_Line : constant String := "TAF:   " & Av.Raw_TAF (1 .. Av.Raw_TAF_Len);
         begin
            UI.Fill_Rect (C, (Inner.x, Strip_Y - 5, Inner.w, 1), UI.Blend (Colors.edge, Colors.field, 90));
            UI.Draw_Code_Text_Transparent
              (C, Inner.x + 4, Strip_Y, UI.Fit_Code_Text (M_Line, Max_W), Colors.text);
            if Av.Raw_TAF_Len > 0 then
               UI.Draw_Code_Text_Transparent
                 (C, Inner.x + 4, Strip_Y + UI.Code_Text_Height + 4,
                  UI.Fit_Code_Text (T_Line, Max_W), Colors.muted);
            end if;
         end;
      end if;
   end Draw_Aviation_Briefing;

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
      City        : M.City_Weather renames V.Model.Cities (V.Model.Active_City);
      Menu_Rect   : constant UI.Rect := (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Outer_Box   : constant Stacks.Box := Stacks.To_Box (Body_Bounds);
      Inner_Box   : constant Stacks.Box := Stacks.Inset (Outer_Box, Widgets.DEFAULT_PADDING, Widgets.DEFAULT_PADDING);
      Root_V      : Stacks.VStack := Stacks.Make_VStack (Inner_Box, Gap => 10);
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);

      Toolbar_B : Stacks.Box;
      Hero_B    : Stacks.Box;
      Chart_B   : Stacks.Box;
      Daily_B   : Stacks.Box;
      Status_R  : UI.Rect;

      City_Def  : constant Combo.Model := Build_City_Combo_Model (V.Model);
      Combo_R   : UI.Rect := (others => 0);
   begin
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
      Stacks.Take_Top (Root_V, (if Bounds.h < 560 then 122 else 136), Hero_B);
      Stacks.Take_Top (Root_V, (if Bounds.h <= 660 then 172 else 200), Chart_B);
      Daily_B := Stacks.Remaining_V (Root_V);

      ------------------------------------------------------------------------
      --  1. Top Single-Row Toolbar
      ------------------------------------------------------------------------
      declare
         TB_Rect    : constant UI.Rect := Stacks.To_Rect (Toolbar_B);
         TB_In      : constant Stacks.Box := Stacks.Inset (Toolbar_B, 4, 4);
         TB_H       : Stacks.HStack := Stacks.Make_HStack (TB_In, Gap => Metrics.Space_S);
         Add_W      : constant Natural := Widgets.Button_Width ("     Add City");
         Ref_W      : constant Natural := Widgets.Button_Width ("     Refresh", CHORD_REFRESH);
         Unit_W     : constant Natural := 168;
         Status_Txt : constant String :=
           (case City.Freshness is
               when M.Fresh_Live     => "Live " & Int_Img (City.Age_Minutes) & "m ago",
               when M.Fresh_Cached   => "Cached " & Int_Img (City.Age_Minutes) & "m ago",
               when M.Fresh_Updating => "Updating...",
               when M.Fresh_Error    => "Offline Cache");
         Status_Dot : constant UI.Color :=
           (case City.Freshness is
               when M.Fresh_Live | M.Fresh_Cached => Colors.good,
               when M.Fresh_Updating              => Colors.accent,
               when M.Fresh_Error                 => Colors.danger);
         Badge_W : constant Natural := Widgets.Metadata_Width (Status_Txt, with_dot => True) + 4;
         Slot    : Stacks.Box;
         Add_Res, Ref_Res : UI.Widget_Result;
         Unit_Idx     : Natural := (if V.Model.Units = M.Units_Imperial then 0 else 1);
         Unit_Changed : Boolean := False;
      begin
         Widgets.Toolbar (C, TB_Rect, Colors);

         Stacks.Take_Left (TB_H, 196, Slot);
         Combo_R := Stacks.To_Rect (Slot);

         Stacks.Take_Left (TB_H, Stacks.Layout_Coord (Add_W), Slot);
         declare
            AR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_ADD, AR,
                            Damage, Colors, "     Add City", Add_Res);
            CuBit.UI.Icons.Draw
              (C, AR.x + 6, AR.y + (if AR.h > 16 then (AR.h - 16) / 2 else 0), CuBit.UI.Icons.Add);
         end;

         Stacks.Take_Left (TB_H, Stacks.Layout_Coord (Ref_W), Slot);
         declare
            RR : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Button (C, UI_St, Map, ID_BTN_REFRESH, RR,
                            Damage, Colors, "     Refresh", Ref_Res, hint => CHORD_REFRESH);
            CuBit.UI.Icons.Draw
              (C, RR.x + 6, RR.y + (if RR.h > 16 then (RR.h - 16) / 2 else 0), CuBit.UI.Icons.Refresh);
         end;

         Stacks.Take_Right (TB_H, Stacks.Layout_Coord (Badge_W), Slot);
         declare
            B_Rect : constant UI.Rect := Stacks.To_Rect (Slot);
         begin
            Widgets.Metadata_Item
              (C, B_Rect, Colors, Status_Txt,
               dot_color => Status_Dot, with_dot => True,
               muted => City.Freshness = M.Fresh_Updating);
         end;

         Stacks.Take_Right (TB_H, Stacks.Layout_Coord (Unit_W), Slot);
         Widgets.Segmented_Control
           (C, UI_St, Map, ID_SEG_UNITS, Stacks.To_Rect (Slot), Damage, Colors,
            UNIT_LABELS, Unit_Idx, Unit_Changed);

         if Add_Res.activated then
            V.Add_Modal := True;
            V.Add_Err_Len := 0;
            declare
               Acc : Boolean := False;
            begin
               City_Edits.Initialize (V.Add_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
            Action := Action_State_Changed;
         elsif Ref_Res.activated then
            V.Model.Cities (V.Model.Active_City).Freshness := M.Fresh_Updating;
            Action := Action_Refresh_Requested;
         elsif Unit_Changed then
            M.Set_Units (V.Model, (if Unit_Idx = 0 then M.Units_Imperial else M.Units_Metric));
            Action := Action_Units_Changed;
         end if;
      end;

      ------------------------------------------------------------------------
      --  2. Upper Hero Row: Current Conditions + Atmosphere & Sun
      ------------------------------------------------------------------------
      declare
         Hero_H  : Stacks.HStack := Stacks.Make_HStack (Hero_B, Gap => Metrics.Space_M);
         Left_W  : constant Natural := (Natural (Hero_B.w) * 47) / 100;
         Left_B  : Stacks.Box;
         Right_B : Stacks.Box;
         L_In, R_In : UI.Rect;
      begin
         Stacks.Take_Left (Hero_H, Stacks.Layout_Coord (Left_W), Left_B);
         Right_B := Stacks.Remaining_H (Hero_H);

         Widgets.Group_Box (C, Stacks.To_Rect (Left_B), Colors, "Current Conditions", L_In, padding => 8);
         if L_In.w > 160 and then L_In.h >= 64 then
            Weather_Icons.Draw_Hero_Condition (C, V.Icons, L_In.x + 6, L_In.y + 2, City.Cond);

            declare
               TX      : constant Natural := L_In.x + 80;
               Temp_S  : constant String := M.Format_Temp (City.Temp_C10, V.Model.Units);
               Temp_W  : constant Natural := UI.Styled_Text_Width (Temp_S, UI.Emphasis_Face, UI.Heading_Size);
               TX2     : constant Natural := TX + Temp_W + 16;
               Avail_W : constant Natural := (if L_In.x + L_In.w > TX2 + 4 then L_In.x + L_In.w - TX2 - 4 else 0);
               Cond_S  : constant String := M.Condition_Label (City.Cond);
               Sub_S   : constant String :=
                 "Feels like " & M.Format_Temp (City.Feels_C10, V.Model.Units)
                 & "  |  H " & M.Format_Temp (City.Daily (1).High_C10, V.Model.Units, Include_Unit => False)
                 & " / L " & M.Format_Temp (City.Daily (1).Low_C10, V.Model.Units, Include_Unit => False);
            begin
               --  Large temperature vertically centered beside the 64x64 CVIF icon.
               UI.Draw_Styled_Text_Transparent
                 (C, TX, L_In.y + 12, Temp_S, Colors.text, UI.Emphasis_Face, UI.Heading_Size);

               --  Condition & feels-like/high-low cleanly paired to the right with generous breathing room.
               UI.Draw_Emphasis_Text_Transparent
                 (C, TX2, L_In.y + 13, UI.Fit_UI_Text (Cond_S, Avail_W), Colors.text);
               UI.Draw_UI_Text_Transparent
                 (C, TX2, L_In.y + 34, UI.Fit_UI_Text (Sub_S, Avail_W), Colors.muted);

               if L_In.h >= 94 then
                  declare
                     Sep_Y : constant Natural := L_In.y + L_In.h - 29;
                     BX    : Natural := L_In.x + 6;
                     BY    : constant Natural := L_In.y + L_In.h - 22;
                     UV_T  : constant String := M.UV_Label (City.UV_Index);
                     PR_T  : constant String := "Precip " & Int_Img (City.Precip_Pct) & "%";
                     AQ_T  : constant String := M.AQI_Label (City.AQI);
                     AV_T  : constant String := City.Aviation.ICAO & " " & M.Flight_Cat_Label (City.Aviation.Flight_Cat);
                     Av_Danger : constant Boolean :=
                       Widgets."=" (Flight_Badge_Style (City.Aviation.Flight_Cat), Widgets.Badge_Danger);
                     W1    : constant Natural := Widgets.Metadata_Width (UV_T);
                     W2    : constant Natural := Widgets.Metadata_Width (PR_T);
                     W3    : constant Natural := Widgets.Metadata_Width (AQ_T, with_dot => True);
                     W4    : constant Natural :=
                       (if Av_Danger then Widgets.Badge_Width (AV_T)
                        else Widgets.Metadata_Width (AV_T, with_dot => True));
                  begin
                     UI.Fill_Rect (C, (L_In.x + 4, Sep_Y, (if L_In.w > 8 then L_In.w - 8 else 0), 1),
                                   UI.Blend (Colors.edge, Colors.panel, 95));
                     if BX + W1 <= L_In.x + L_In.w then
                        Widgets.Metadata_Item (C, (BX, BY, W1, 20), Colors, UV_T, muted => True);
                        BX := BX + W1 + 12;
                     end if;
                     if BX + W2 <= L_In.x + L_In.w then
                        Widgets.Metadata_Item (C, (BX, BY, W2, 20), Colors, PR_T, muted => True);
                        BX := BX + W2 + 12;
                     end if;
                     if BX + W3 <= L_In.x + L_In.w then
                        Widgets.Metadata_Item
                          (C, (BX, BY, W3, 20), Colors, AQ_T,
                           dot_color => Colors.good, with_dot => True, muted => False);
                        BX := BX + W3 + 12;
                     end if;
                     if BX + W4 <= L_In.x + L_In.w then
                        if Av_Danger then
                           Widgets.Badge (C, (BX, BY, W4, 20), Colors, AV_T, Widgets.Badge_Danger);
                        else
                           Widgets.Metadata_Item
                             (C, (BX, BY, W4, 20), Colors, AV_T,
                              dot_color => Colors.good, with_dot => True, muted => False);
                        end if;
                     end if;
                  end;
               end if;
            end;
         end if;

         Widgets.Group_Box (C, Stacks.To_Rect (Right_B), Colors, "Atmosphere & Sun", R_In, padding => 8);
         if R_In.w > 240 and then R_In.h > 64 then
            declare
               Meters_W  : constant Natural := 86;
               KV_Area_W : constant Natural := (if R_In.w > Meters_W + 8 then R_In.w - Meters_W - 8 else R_In.w);
               Col1_W    : constant Natural := (if KV_Area_W > 10 then ((KV_Area_W - 10) * 46) / 100 else KV_Area_W);
               Col2_W    : constant Natural := (if KV_Area_W > Col1_W + 10 then KV_Area_W - Col1_W - 10 else 0);
               Col2_X    : constant Natural := R_In.x + Col1_W + 10;
               Row_H     : constant Natural := Natural'Min (29, (if R_In.h > 10 then (R_In.h - 10) / 3 else 22));
               Wind_Val  : constant String :=
                 M.Format_Wind (City.Wind_Kph10, City.Wind_Deg, V.Model.Units);
               Press_Val : constant String := Int_Img (City.Pressure_Hpa) & " hPa";
               Hum_Tier : constant UI.Activity_Tier :=
                 (if City.Humidity_Pct >= 80 then UI.Activity_High
                  elsif City.Humidity_Pct >= 55 then UI.Activity_Moderate
                  else UI.Activity_Low);
               Rain_Tier : constant UI.Activity_Tier :=
                 (if City.Precip_Pct >= 65 then UI.Activity_High
                  elsif City.Precip_Pct >= 30 then UI.Activity_Moderate
                  elsif City.Precip_Pct > 0 then UI.Activity_Low
                  else UI.Activity_Idle);
               MX : constant Natural := R_In.x + KV_Area_W + 8;
            begin
               Widgets.Key_Value (C, (R_In.x, R_In.y + 4,             Col1_W, Row_H), Colors, "Wind:",       Wind_Val);
               Widgets.Key_Value (C, (R_In.x, R_In.y + 4 + Row_H,     Col1_W, Row_H), Colors, "Dew Point:",  M.Format_Temp (City.Dew_C10, V.Model.Units));
               Widgets.Key_Value (C, (R_In.x, R_In.y + 4 + Row_H * 2, Col1_W, Row_H), Colors, "Visibility:", M.Format_Visibility (City.Vis_Km10, V.Model.Units));

               Widgets.Key_Value (C, (Col2_X, R_In.y + 4,             Col2_W, Row_H), Colors, "Humidity:",   Int_Img (City.Humidity_Pct) & "%");
               Widgets.Key_Value (C, (Col2_X, R_In.y + 4 + Row_H,     Col2_W, Row_H), Colors, "Pressure:",   Press_Val);
               Widgets.Key_Value (C, (Col2_X, R_In.y + 4 + Row_H * 2, Col2_W, Row_H), Colors, "Sun:",        City.Sunrise & "-" & City.Sunset);

               Widgets.Level_Meter (C, (MX,      R_In.y + 4, 41, UI.Sub_Clamp (R_In.h, 8)), Colors, City.Humidity_Pct, Hum_Tier,  "Hum");
               Widgets.Level_Meter (C, (MX + 45, R_In.y + 4, 41, UI.Sub_Clamp (R_In.h, 8)), Colors, City.Precip_Pct,   Rain_Tier, "Rain");
            end;
         end if;
      end;

      ------------------------------------------------------------------------
      --  3. Middle Section: Next 24 Hours Chart / Aviation METAR & TAF
      ------------------------------------------------------------------------
      declare
         C_Rect  : constant UI.Rect := Stacks.To_Rect (Chart_B);
         C_In    : UI.Rect;
         Title_S : constant String :=
           (if V.Model.Chart = M.Chart_Aviation
            then "Aviation Weather (METAR / TAF)"
            else "Next 24 Hours");
         Seg_W   : constant Natural := 412;
         Seg_Idx : Natural := M.Chart_Mode'Pos (V.Model.Chart);
         Seg_Chg : Boolean := False;
      begin
         Widgets.Group_Box (C, C_Rect, Colors, Title_S, C_In, padding => 8);
         if C_In.w > 120 and then C_In.h > 60 then
            declare
               Hdr_H  : constant Natural := CONTROL_HEIGHT;
               Seg_X  : constant Natural := (if C_In.x + C_In.w > Seg_W then C_In.x + C_In.w - Seg_W else C_In.x);
               Plot_R : constant UI.Rect :=
                 (C_In.x, C_In.y + Hdr_H + 6, C_In.w,
                  (if C_In.h > Hdr_H + 6 then C_In.h - Hdr_H - 6 else 0));
               Hint_S : constant String :=
                 (if V.Model.Chart /= M.Chart_Aviation and then V.Model.Hovered_Hour in M.Hour_Index
                  then City.Hourly (V.Model.Hovered_Hour).Hour_Label
                         (1 .. City.Hourly (V.Model.Hovered_Hour).Hour_Len)
                       & "  |  " & M.Format_Temp (City.Hourly (V.Model.Hovered_Hour).Temp_C10, V.Model.Units)
                       & "  |  Precip " & Int_Img (City.Hourly (V.Model.Hovered_Hour).Precip_Pct) & "%"
                       & "  |  Wind " & M.Format_Wind_Speed (City.Hourly (V.Model.Hovered_Hour).Wind_Kph10, V.Model.Units)
                  else (case V.Model.Chart is
                           when M.Chart_Temperature => "Hourly temperature curve (hover any hour)",
                           when M.Chart_Precip      => "Hourly precipitation probability (%) — hover any hour",
                           when M.Chart_Wind        => "Hourly sustained wind (" & (if V.Model.Units = M.Units_Imperial then "mph" else "km/h") & ") — hover any hour",
                           when M.Chart_Aviation    => "NOAA Aviation Weather Center METAR / TAF & live wind compass for " & City.Aviation.ICAO));
               Hint_Color : constant UI.Color :=
                 (if V.Model.Chart /= M.Chart_Aviation and then V.Model.Hovered_Hour in M.Hour_Index
                  then Colors.text else Colors.muted);
            begin
               UI.Draw_UI_Text_Transparent
                 (C, C_In.x + 2, C_In.y + (Hdr_H - UI.UI_Text_Height) / 2,
                  UI.Fit_UI_Text (Hint_S, (if Seg_X > C_In.x + 12 then Seg_X - C_In.x - 12 else 0)),
                  Hint_Color);

               Widgets.Segmented_Control
                 (C, UI_St, Map, ID_SEG_CHART,
                  (Seg_X, C_In.y, Natural'Min (Seg_W, C_In.w), Hdr_H),
                  Damage, Colors, CHART_LABELS, Seg_Idx, Seg_Chg);

               if Seg_Chg and then Seg_Idx <= M.Chart_Mode'Pos (M.Chart_Mode'Last) then
                  M.Set_Chart (V.Model, M.Chart_Mode'Val (Seg_Idx));
                  Action := Action_State_Changed;
               end if;

               if V.Model.Chart = M.Chart_Aviation then
                  Draw_Aviation_Briefing (V, C, Plot_R, Colors);
               else
                  Draw_Hourly_Chart (V, C, Plot_R, Colors);
               end if;
            end;
         end if;
      end;

      ------------------------------------------------------------------------
      --  4. Bottom Section: 7-Day Forecast Table (CVIF icons + Temp Range Bar)
      ------------------------------------------------------------------------
      declare
         D_Rect  : constant UI.Rect := Stacks.To_Rect (Daily_B);
         D_In    : UI.Rect;
         Right_F : constant Tables.Column_Flags := [3 | 5 | 6 => True, others => False];
         Week_Min : Integer := Integer'Last;
         Week_Max : Integer := Integer'First;
      begin
         for R in M.Day_Index loop
            if City.Daily (R).Low_C10 < Week_Min then
               Week_Min := City.Daily (R).Low_C10;
            end if;
            if City.Daily (R).High_C10 > Week_Max then
               Week_Max := City.Daily (R).High_C10;
            end if;
         end loop;

         Widgets.Group_Box (C, D_Rect, Colors, "7-Day Forecast", D_In, padding => 8);

         if D_In.w > 120 and then D_In.h > HEADER_HEIGHT + ROW_HEIGHT then
            declare
               In_T   : constant UI.Rect :=
                 (D_In.x + 1, D_In.y + 1,
                  (if D_In.w > 2 then D_In.w - 2 else 0),
                  (if D_In.h > 2 then D_In.h - 2 else 0));
               H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
               R_Area : constant UI.Rect :=
                 (In_T.x, In_T.y + H_Rect.h, In_T.w,
                  (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
               function Title (Col : Tables.Column_Index) return String is
                 (case Col is
                     when 1 => "Day",
                     when 2 => "Condition",
                     when 3 => "Low",
                     when 4 => "Temperature Range",
                     when 5 => "High",
                     when 6 => "Precip",
                     when others => "Wind");
               procedure Draw_H is new Tables.Columns_Header (Title);
            begin
               V.Table_Rows := R_Area;

               UI.Fill_Rect (C, D_In, Colors.field);
               UI.Stroke_Rect (C, D_In, Colors.shadow, Colors.highlight);
               Controls.Add_Surface (Map, ID_DAY_SURF, R_Area);

               Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
                       V.Day_Columns, Right_Aligned => Right_F);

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
                        elsif Col = 6 and then D.Precip_Pct >= 50 then Charts_Palette.Light_Series (1)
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
         end if;
      end;

      ------------------------------------------------------------------------
      --  5. Footer Status Line (with raised 3D shortcut keycaps)
      ------------------------------------------------------------------------
      declare
         Line    : SL.Line;
         Lead_S  : constant String :=
           City.Name (1 .. City.Name_Len) & " (" & M.Format_Coords (City.Lat_E2, City.Lon_E2) & ")  |  "
           & City.Source_Tag (1 .. City.Source_Len);
         Right_S : constant String := "Synced with Calendar";
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_REFRESH, "refresh");
         SL.Add_Hint (Line, CHORD_UNITS,   "units");
         SL.Add_Hint (Line, CHORD_AV,      "aviation");
         SL.Draw (C, Status_R, Colors, Lead_S, Line, Right_S);
      end;

      ------------------------------------------------------------------------
      --  6. Top-Layer Overlays: City ComboBox Dropdown & Add City Modal
      ------------------------------------------------------------------------
      Combo.Draw
        (C, Map, V.City_Combo, City_Def, ID_CITY_COMBO, Combo_R, Colors,
         Focused => (UI_St.keyboardItem = State.Widget_ID (ID_CITY_COMBO)));
      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      if V.Add_Modal then
         declare
            Frame   : UI.Rect;
            OK_Res, Can_Res : UI.Widget_Result;
            Add_W : constant Natural := Widgets.Button_Width ("Add", CHORD_ENTER);
            Can_W : constant Natural := Widgets.Button_Width ("Cancel", CHORD_ESC);
         begin
            UI.Draw_Modal_Frame (C, Bounds, Colors, 440, 174, "Add ZIP Code, City, or ICAO", Frame);
            UI.Draw_UI_Text_Transparent
              (C, Frame.x + 14, Frame.y + 38,
               "US ZIP code, city, or 4-letter ICAO (e.g. 80202, Seattle, KORD):", Colors.muted);

            declare
               Edit_R   : constant UI.Rect := (Frame.x + 14, Frame.y + 62, Frame.w - 28, CONTROL_HEIGHT);
               Edit_Res : UI.Widget_Result;
            begin
               UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
               UI_St.textCursor := City_Edits.Cursor (V.Add_Edit) - 1;
               UI_St.textSelectionStart := City_Edits.Selection_First (V.Add_Edit) - 1;
               UI_St.textSelectionEnd := City_Edits.Selection_Last (V.Add_Edit) - 1;
               Widgets.Text_Field
                 (C, UI_St, Map, ID_MODAL_EDIT, Edit_R, Damage, Colors,
                  City_Edits.Content (V.Add_Edit), Edit_Res);
               if Edit_Res.activated then
                  UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
               end if;
            end;

            if V.Add_Err_Len > 0 then
               UI.Draw_UI_Text_Transparent
                 (C, Frame.x + 14, Frame.y + 98, V.Add_Error (1 .. V.Add_Err_Len), Colors.danger);
            else
               UI.Draw_UI_Text_Transparent
                 (C, Frame.x + 14, Frame.y + 98,
                  "Pre-loaded offline catalog + live Open-Meteo & NOAA METAR refresh.", Colors.muted);
            end if;

            declare
               BY   : constant Natural := Frame.y + Frame.h - CONTROL_HEIGHT - 12;
               OK_X : constant Natural := Frame.x + Frame.w - 14 - Add_W;
               CN_X : constant Natural := OK_X - 8 - Can_W;
            begin
               Widgets.Button (C, UI_St, Map, ID_MODAL_CANCEL,
                               (CN_X, BY, Can_W, CONTROL_HEIGHT), Damage, Colors,
                               "Cancel", Can_Res, hint => CHORD_ESC);
               Widgets.Button (C, UI_St, Map, ID_MODAL_OK,
                               (OK_X, BY, Add_W, CONTROL_HEIGHT), Damage, Colors,
                               "Add", OK_Res, hint => CHORD_ENTER);
               if Can_Res.activated then
                  V.Add_Modal := False;
                  UI_St.keyboardItem := State.NO_ITEM;
                  Action := Action_State_Changed;
               elsif OK_Res.activated then
                  declare
                     Added : Boolean;
                     Idx   : M.City_Index;
                  begin
                     M.Add_City_By_Query (V.Model, City_Edits.Content (V.Add_Edit), Added, Idx);
                     if Added then
                        V.Add_Modal := False;
                        UI_St.keyboardItem := State.NO_ITEM;
                        Sync_Combo (V);
                        Action := Action_City_Changed;
                     else
                        V.Add_Error (1 .. 31) := "Enter a city name or ICAO code.";
                        V.Add_Err_Len := 31;
                     end if;
                  end;
               end if;
            end;
         end;
      end if;
   end Render;

   ---------------------------------------------------------------------------
   --  Keyboard, Text & Pointer Input Handling (instant zero-stall response)
   ---------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      K : constant Keys.Key := Pressed.Pressed;
   begin
      Changed := False;
      Action := Action_None;

      if V.Add_Modal then
         if K = Keys.Escape then
            V.Add_Modal := False;
            UI_St.keyboardItem := State.NO_ITEM;
            Changed := True;
            return;
         elsif K = Keys.Enter then
            declare
               Added : Boolean;
               Idx   : M.City_Index;
            begin
               M.Add_City_By_Query (V.Model, City_Edits.Content (V.Add_Edit), Added, Idx);
               if Added then
                  V.Add_Modal := False;
                  UI_St.keyboardItem := State.NO_ITEM;
                  Sync_Combo (V);
                  Action := Action_City_Changed;
               else
                  V.Add_Error (1 .. 31) := "Enter a city name or ICAO code.";
                  V.Add_Err_Len := 31;
               end if;
               Changed := True;
               return;
            end;
         else
            declare
               Has_Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
               Ed : Boolean := False;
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
            Def : constant Combo.Model := Build_City_Combo_Model (V.Model);
            C_Chg, C_Hnd : Boolean := False;
            CK : Combo.Key := Combo.Cancel;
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
            V.Add_Modal := True;
            V.Add_Err_Len := 0;
            declare
               Acc : Boolean := False;
            begin
               City_Edits.Initialize (V.Add_Edit, "", Acc);
               pragma Unreferenced (Acc);
            end;
            UI_St.keyboardItem := State.Widget_ID (ID_MODAL_EDIT);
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
      Target : constant Controls.Control_ID := Controls.Hit (Map, X, Y);
      Def    : constant Combo.Model := Build_City_Combo_Model (V.Model);
      Combo_Chg, Combo_Handled : Boolean := False;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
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
            Plot_L : constant Natural := V.Plot_Rect.x + 54;
            Plot_W : constant Natural := (if V.Plot_Rect.w > 76 then V.Plot_Rect.w - 76 else 1);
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
            Row_Hit : constant Natural := 1 + (Y - V.Table_Rows.y) / ROW_HEIGHT;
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
      elsif V.Hovered_Day /= 0 and then Action_P = Controls.Pointer_Move then
         V.Hovered_Day := 0;
         Changed := True;
      end if;
   end Handle_Pointer;
end Weather_View;
