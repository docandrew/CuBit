------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of CuBit.UI.Calendar_Grids: pure-integer civil calendar
--  arithmetic and Alloy 3D-beveled Month & Compact Date Grid renderer.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.UI.Calendar_Grids is
   use type CuBit.Keys.Key;

   ---------------------------------------------------------------------------
   --  Civil Date Arithmetic
   ---------------------------------------------------------------------------
   function Is_Leap_Year (Year : Year_Number) return Boolean is
     ((Year mod 4 = 0 and then Year mod 100 /= 0) or else (Year mod 400 = 0));

   function Days_In_Month (Year : Year_Number; Month : Month_Number) return Day_Number is
   begin
      case Month is
         when 1 | 3 | 5 | 7 | 8 | 10 | 12 => return 31;
         when 4 | 6 | 9 | 11              => return 30;
         when 2 => return (if Is_Leap_Year (Year) then 29 else 28);
      end case;
   end Days_In_Month;

   --  Sakamoto's algorithm: 0 = Sunday .. 6 = Saturday.
   function Weekday_Of (D : Calendar_Date) return Weekday is
      T : constant array (Month_Number) of Natural :=
        [0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4];
      Y : Natural := D.Year;
   begin
      if D.Month < 3 then
         Y := Y - 1;
      end if;
      return Weekday ((Y + Y / 4 - Y / 100 + Y / 400 + T (D.Month) + D.Day) mod 7);
   end Weekday_Of;

   function Compare (A, B : Calendar_Date) return Integer is
   begin
      if A.Year /= B.Year then
         return (if A.Year < B.Year then -1 else 1);
      elsif A.Month /= B.Month then
         return (if A.Month < B.Month then -1 else 1);
      elsif A.Day /= B.Day then
         return (if A.Day < B.Day then -1 else 1);
      else
         return 0;
      end if;
   end Compare;

   function Add_Days (D : Calendar_Date; Delta_Days : Integer) return Calendar_Date is
      R   : Calendar_Date := D;
      Rem_Days : Integer := Delta_Days;
   begin
      while Rem_Days > 0 loop
         declare
            DIM : constant Day_Number := Days_In_Month (R.Year, R.Month);
            Left : constant Natural := DIM - R.Day;
         begin
            if Rem_Days <= Integer (Left) then
               R.Day := R.Day + Day_Number (Rem_Days);
               Rem_Days := 0;
            else
               Rem_Days := Rem_Days - Integer (Left) - 1;
               if R.Month = 12 then
                  if R.Year < Year_Number'Last then
                     R.Year := R.Year + 1;
                     R.Month := 1;
                     R.Day := 1;
                  else
                     R.Day := 31;
                     Rem_Days := 0;
                  end if;
               else
                  R.Month := R.Month + 1;
                  R.Day := 1;
               end if;
            end if;
         end;
      end loop;

      while Rem_Days < 0 loop
         if -Rem_Days < Integer (R.Day) then
            R.Day := R.Day - Day_Number (-Rem_Days);
            Rem_Days := 0;
         else
            Rem_Days := Rem_Days + Integer (R.Day);
            if R.Month = 1 then
               if R.Year > Year_Number'First then
                  R.Year := R.Year - 1;
                  R.Month := 12;
                  R.Day := 31;
               else
                  R.Day := 1;
                  Rem_Days := 0;
               end if;
            else
               R.Month := R.Month - 1;
               R.Day := Days_In_Month (R.Year, R.Month);
            end if;
         end if;
      end loop;
      return R;
   end Add_Days;

   procedure Step_Month
     (Year         : in out Year_Number;
      Month        : in out Month_Number;
      Delta_Months : Integer)
   is
      Total : Integer := (Year - Year_Number'First) * 12 + (Month - 1) + Delta_Months;
      Max_T : constant Integer := (Year_Number'Last - Year_Number'First) * 12 + 11;
   begin
      if Total < 0 then
         Total := 0;
      elsif Total > Max_T then
         Total := Max_T;
      end if;
      Year := Year_Number (Year_Number'First + Total / 12);
      Month := Month_Number (1 + (Total mod 12));
   end Step_Month;

   function Month_Name (M : Month_Number) return String is
   begin
      case M is
         when  1 => return "January";
         when  2 => return "February";
         when  3 => return "March";
         when  4 => return "April";
         when  5 => return "May";
         when  6 => return "June";
         when  7 => return "July";
         when  8 => return "August";
         when  9 => return "September";
         when 10 => return "October";
         when 11 => return "November";
         when 12 => return "December";
      end case;
   end Month_Name;

   function Month_Short (M : Month_Number) return String is
   begin
      case M is
         when  1 => return "Jan";
         when  2 => return "Feb";
         when  3 => return "Mar";
         when  4 => return "Apr";
         when  5 => return "May";
         when  6 => return "Jun";
         when  7 => return "Jul";
         when  8 => return "Aug";
         when  9 => return "Sep";
         when 10 => return "Oct";
         when 11 => return "Nov";
         when 12 => return "Dec";
      end case;
   end Month_Short;

   function Weekday_Name (W : Weekday) return String is
   begin
      case W is
         when 0 => return "Sunday";
         when 1 => return "Monday";
         when 2 => return "Tuesday";
         when 3 => return "Wednesday";
         when 4 => return "Thursday";
         when 5 => return "Friday";
         when 6 => return "Saturday";
      end case;
   end Weekday_Name;

   function Weekday_Short (W : Weekday) return String is
   begin
      case W is
         when 0 => return "Sun";
         when 1 => return "Mon";
         when 2 => return "Tue";
         when 3 => return "Wed";
         when 4 => return "Thu";
         when 5 => return "Fri";
         when 6 => return "Sat";
      end case;
   end Weekday_Short;

   function Two_Dig (N : Natural) return String is
      V : constant Natural := N mod 100;
   begin
      return [1 => Character'Val (Character'Pos ('0') + V / 10),
              2 => Character'Val (Character'Pos ('0') + V mod 10)];
   end Two_Dig;

   function Day_Img (D : Day_Number) return String is
      Raw : constant String := Day_Number'Image (D);
   begin
      return Raw (Raw'First + 1 .. Raw'Last);
   end Day_Img;

   function Format_ISO (D : Calendar_Date) return String is
      Y_Img : constant String := Year_Number'Image (D.Year);
   begin
      return Y_Img (Y_Img'First + 1 .. Y_Img'Last) & "-" & Two_Dig (D.Month) & "-" & Two_Dig (D.Day);
   end Format_ISO;

   procedure Parse_ISO (Text : String; D : out Calendar_Date; OK : out Boolean) is
      function Dig (C : Character) return Natural is (Character'Pos (C) - Character'Pos ('0'));
      Y, M, Dy : Natural;
   begin
      D := (2026, 12, 16);
      OK := False;
      if Text'Length < 10 then
         return;
      end if;
      declare
         F : constant Integer := Text'First;
      begin
         if Text (F + 4) /= '-' or else Text (F + 7) /= '-' then
            return;
         end if;
         for K in 0 .. 9 loop
            if K /= 4 and then K /= 7 and then Text (F + K) not in '0' .. '9' then
               return;
            end if;
         end loop;
         Y := Dig (Text (F)) * 1000 + Dig (Text (F + 1)) * 100 + Dig (Text (F + 2)) * 10 + Dig (Text (F + 3));
         M := Dig (Text (F + 5)) * 10 + Dig (Text (F + 6));
         Dy := Dig (Text (F + 8)) * 10 + Dig (Text (F + 9));
         if Y in Year_Number and then M in Month_Number and then Dy >= 1
           and then Dy <= Days_In_Month (Y, M)
         then
            D := (Year => Y, Month => M, Day => Dy);
            OK := True;
         end if;
      end;
   end Parse_ISO;

   ---------------------------------------------------------------------------
   --  Grid Geometry & Navigation
   ---------------------------------------------------------------------------
   procedure Compute_Layout
     (Bounds     : Rect;
      View_Year  : Year_Number;
      View_Month : Month_Number;
      Header_H   : Positive := CuBit.UI_Metrics.Header_Height;
      Layout     : out Grid_Layout)
   is
      First_Of_Month : constant Calendar_Date := (View_Year, View_Month, 1);
      Lead_Cols      : constant Weekday := Weekday_Of (First_Of_Month);
      DIM            : constant Day_Number := Days_In_Month (View_Year, View_Month);
      Total_Cells    : constant Natural := Lead_Cols + DIM;
      In_X : constant Natural := Bounds.x + 1;
      In_Y : constant Natural := Bounds.y + 1;
      In_W : constant Natural := (if Bounds.w > 2 then Bounds.w - 2 else 0);
      In_H : constant Natural := (if Bounds.h > 2 then Bounds.h - 2 else 0);
      HH   : constant Natural := Natural'Min (Header_H, In_H);
      GH   : constant Natural := (if In_H > HH then In_H - HH else 0);
   begin
      Layout.View_Year := View_Year;
      Layout.View_Month := View_Month;
      Layout.Rows := (if Total_Cells > 35 then 6 else 5);
      Layout.First_Date := Add_Days (First_Of_Month, -Integer (Lead_Cols));
      Layout.Header_Rect := (In_X, In_Y, In_W, HH);
      Layout.Grid_Rect := (In_X, In_Y + HH, In_W, GH);
      Layout.Cell_W := In_W / 7;
      Layout.Cell_H := GH / Layout.Rows;
   end Compute_Layout;

   function Cell_Rect
     (Layout : Grid_Layout;
      Row    : Positive;
      Col    : Weekday) return Rect
   is
      X0 : constant Natural := Layout.Grid_Rect.x + (Col * Layout.Grid_Rect.w) / 7;
      X1 : constant Natural := Layout.Grid_Rect.x + ((Col + 1) * Layout.Grid_Rect.w) / 7;
      Y0 : constant Natural := Layout.Grid_Rect.y + ((Row - 1) * Layout.Grid_Rect.h) / Layout.Rows;
      Y1 : constant Natural := Layout.Grid_Rect.y + (Row * Layout.Grid_Rect.h) / Layout.Rows;
   begin
      return (x => X0, y => Y0,
              w => (if X1 > X0 then X1 - X0 else 0),
              h => (if Y1 > Y0 then Y1 - Y0 else 0));
   end Cell_Rect;

   function Cell_Date
     (Layout : Grid_Layout;
      Row    : Positive;
      Col    : Weekday) return Calendar_Date
   is
   begin
      return Add_Days (Layout.First_Date, (Row - 1) * 7 + Col);
   end Cell_Date;

   procedure Hit_Test
     (Layout   : Grid_Layout;
      X, Y     : Natural;
      Hit_Date : out Calendar_Date;
      Valid    : out Boolean)
   is
   begin
      Hit_Date := Layout.First_Date;
      Valid := False;
      if Layout.Grid_Rect.w = 0 or else Layout.Grid_Rect.h = 0 then
         return;
      end if;
      if X < Layout.Grid_Rect.x or else X >= Layout.Grid_Rect.x + Layout.Grid_Rect.w
        or else Y < Layout.Grid_Rect.y or else Y >= Layout.Grid_Rect.y + Layout.Grid_Rect.h
      then
         return;
      end if;
      declare
         Col : constant Weekday :=
           Weekday'Min (6, ((X - Layout.Grid_Rect.x) * 7) / Layout.Grid_Rect.w);
         Row : constant Positive :=
           Positive'Min (Layout.Rows, 1 + ((Y - Layout.Grid_Rect.y) * Layout.Rows) / Layout.Grid_Rect.h);
      begin
         Hit_Date := Cell_Date (Layout, Row, Col);
         Valid := True;
      end;
   end Hit_Test;

   procedure Handle_Key
     (Selected : in out Calendar_Date;
      Pressed  : CuBit.Keys.Chord;
      Changed  : out Boolean)
   is
      K : constant CuBit.Keys.Key := Pressed.Pressed;
   begin
      Changed := False;
      case K is
         when CuBit.Keys.Left =>
            Selected := Add_Days (Selected, -1);
            Changed := True;
         when CuBit.Keys.Right =>
            Selected := Add_Days (Selected, 1);
            Changed := True;
         when CuBit.Keys.Up =>
            Selected := Add_Days (Selected, -7);
            Changed := True;
         when CuBit.Keys.Down =>
            Selected := Add_Days (Selected, 7);
            Changed := True;
         when CuBit.Keys.Home =>
            Selected := Add_Days (Selected, -Integer (Weekday_Of (Selected)));
            Changed := True;
         when CuBit.Keys.End_Key =>
            Selected := Add_Days (Selected, 6 - Integer (Weekday_Of (Selected)));
            Changed := True;
         when CuBit.Keys.Page_Up =>
            declare
               Y : Year_Number := Selected.Year;
               M : Month_Number := Selected.Month;
            begin
               Step_Month (Y, M, -1);
               Selected := (Y, M, Day_Number'Min (Selected.Day, Days_In_Month (Y, M)));
               Changed := True;
            end;
         when CuBit.Keys.Page_Down =>
            declare
               Y : Year_Number := Selected.Year;
               M : Month_Number := Selected.Month;
            begin
               Step_Month (Y, M, 1);
               Selected := (Y, M, Day_Number'Min (Selected.Day, Days_In_Month (Y, M)));
               Changed := True;
            end;
         when others =>
            null;
      end case;
   end Handle_Key;

   ---------------------------------------------------------------------------
   --  Shared Alloy 3D-Beveled Sun..Sat Header Strip
   ---------------------------------------------------------------------------
   procedure Draw_Weekday_Header
     (C      : Canvas;
      Layout : Grid_Layout;
      Colors : Theme)
   is
      H_Top : constant Color := Blend (Colors.highlight, Colors.panel, 110);
      H_Bot : constant Color := Blend (Colors.shadow, Colors.panel, 28);
   begin
      if Is_Empty (Layout.Header_Rect) then
         return;
      end if;
      Fill_Vertical_Gradient (C, Layout.Header_Rect, H_Top, H_Bot);
      Fill_Rect (C, (Layout.Header_Rect.x, Layout.Header_Rect.y + Layout.Header_Rect.h - 1,
                     Layout.Header_Rect.w, 1), Colors.edge);
      for Col in Weekday loop
         declare
            X0  : constant Natural := Layout.Header_Rect.x + (Col * Layout.Header_Rect.w) / 7;
            X1  : constant Natural := Layout.Header_Rect.x + ((Col + 1) * Layout.Header_Rect.w) / 7;
            CW  : constant Natural := (if X1 > X0 then X1 - X0 else 0);
            Lbl : constant String := Weekday_Short (Col);
            LW  : constant Natural := Emphasis_Text_Width (Lbl);
            LX  : constant Natural := X0 + (if CW > LW then (CW - LW) / 2 else 0);
            LY  : constant Natural :=
              Layout.Header_Rect.y + (if Layout.Header_Rect.h > UI_Text_Height
                                      then (Layout.Header_Rect.h - UI_Text_Height) / 2 else 0);
         begin
            if Col > 0 then
               Fill_Rect (C, (X0, Layout.Header_Rect.y + 3, 1,
                              (if Layout.Header_Rect.h > 6 then Layout.Header_Rect.h - 6 else 0)),
                          Blend (Colors.edge, Colors.panel, 150));
            end if;
            Draw_Emphasis_Text_Transparent
              (C, LX, LY, Lbl,
               (if Col = 0 or else Col = 6 then Colors.muted else Colors.text));
         end;
      end loop;
   end Draw_Weekday_Header;

   ---------------------------------------------------------------------------
   --  Compact Date Picker Renderer
   ---------------------------------------------------------------------------
   procedure Draw_Compact
     (C          : Canvas;
      Map        : in out Controls.Control_Map;
      Surface_ID : Controls.Control_ID;
      Bounds     : Rect;
      Colors     : Theme;
      View_Year  : Year_Number;
      View_Month : Month_Number;
      Today      : Calendar_Date;
      Selected   : Calendar_Date;
      Has_Hover  : Boolean;
      Hovered    : Calendar_Date;
      Focused    : Boolean;
      Layout     : out Grid_Layout)
   is
      Grid_Line : constant Color := Blend (Colors.edge, Colors.field, 70);
   begin
      Compute_Layout (Bounds, View_Year, View_Month, CuBit.UI_Metrics.Header_Height, Layout);
      Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      Draw_Weekday_Header (C, Layout, Colors);
      Controls.Add_Surface (Map, Surface_ID, Layout.Grid_Rect);

      for Row in 1 .. Layout.Rows loop
         for Col in Weekday loop
            declare
               R       : constant Rect := Cell_Rect (Layout, Row, Col);
               D       : constant Calendar_Date := Cell_Date (Layout, Row, Col);
               In_Mo   : constant Boolean := (D.Year = View_Year and then D.Month = View_Month);
               Is_Tod  : constant Boolean := (D = Today);
               Is_Sel  : constant Boolean := (D = Selected);
               Is_Hov  : constant Boolean := (Has_Hover and then D = Hovered);
               BG      : constant Color :=
                 (if Is_Sel then Colors.selection
                  elsif Is_Hov then Blend (Colors.selection, Colors.field, 36)
                  elsif not In_Mo then Blend (Colors.panel, Colors.field, 75)
                  else Colors.field);
               FG      : constant Color :=
                 (if Is_Sel then Colors.selectionText
                  elsif not In_Mo then Colors.muted
                  else Colors.text);
               Lbl     : constant String := Day_Img (D.Day);
               LW      : constant Natural := UI_Text_Width (Lbl);
               LX      : constant Natural := R.x + (if R.w > LW then (R.w - LW) / 2 else 0);
               LY      : constant Natural := R.y + (if R.h > UI_Text_Height then (R.h - UI_Text_Height) / 2 else 0);
            begin
               Fill_Rect (C, R, BG);
               if Col > 0 then
                  Fill_Rect (C, (R.x, R.y, 1, R.h), Grid_Line);
               end if;
               if Row > 1 then
                  Fill_Rect (C, (R.x, R.y, R.w, 1), Grid_Line);
               end if;
               if Is_Tod and then not Is_Sel then
                  Stroke_Rect (C, (R.x + 2, R.y + 2, (if R.w > 4 then R.w - 4 else 0),
                                   (if R.h > 4 then R.h - 4 else 0)), Colors.accent, Colors.accent);
               end if;
               if Is_Sel or else Is_Tod then
                  Draw_Emphasis_Text_Transparent (C, LX, LY, Lbl, FG);
               else
                  Draw_UI_Text_Transparent (C, LX, LY, Lbl, FG);
               end if;
               if Is_Sel and then Focused then
                  Draw_Focus_Ring (C, R, Colors);
               end if;
            end;
         end loop;
      end loop;
   end Draw_Compact;

   ---------------------------------------------------------------------------
   --  Full-Size Interactive Month Grid Renderer
   ---------------------------------------------------------------------------
   procedure Draw_Month
     (C          : Canvas;
      Map        : in out Controls.Control_Map;
      Surface_ID : Controls.Control_ID;
      Bounds     : Rect;
      Colors     : Theme;
      View_Year  : Year_Number;
      View_Month : Month_Number;
      Today      : Calendar_Date;
      Selected   : Calendar_Date;
      Has_Hover  : Boolean;
      Hovered    : Calendar_Date;
      Focused    : Boolean;
      Layout     : out Grid_Layout)
   is
      Grid_Line : constant Color := Blend (Colors.edge, Colors.field, 95);
      Out_Tint  : constant Color := Blend (Colors.panel, Colors.field, 68);
      Wknd_Tint : constant Color := Blend (Colors.panel, Colors.field, 24);
      Sel_Tint  : constant Color := Blend (Colors.selection, Colors.field, 22);
      Hov_Tint  : constant Color := Blend (Colors.selection, Colors.field, 14);
   begin
      Compute_Layout (Bounds, View_Year, View_Month, CuBit.UI_Metrics.Header_Height, Layout);
      Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      Draw_Weekday_Header (C, Layout, Colors);
      Controls.Add_Surface (Map, Surface_ID, Layout.Grid_Rect);

      for Row in 1 .. Layout.Rows loop
         for Col in Weekday loop
            declare
               R       : constant Rect := Cell_Rect (Layout, Row, Col);
               D       : constant Calendar_Date := Cell_Date (Layout, Row, Col);
               In_Mo   : constant Boolean := (D.Year = View_Year and then D.Month = View_Month);
               Is_Tod  : constant Boolean := (D = Today);
               Is_Sel  : constant Boolean := (D = Selected);
               Is_Hov  : constant Boolean := (Has_Hover and then D = Hovered);
               BG      : constant Color :=
                 (if Is_Sel then Sel_Tint
                  elsif Is_Hov then Hov_Tint
                  elsif not In_Mo then Out_Tint
                  elsif Col = 0 or else Col = 6 then Wknd_Tint
                  else Colors.field);
               Num_S   : constant String := Day_Img (D.Day);
               Num_W   : constant Natural := Emphasis_Text_Width (Num_S);
               Hdr_H   : constant Natural := 22;
               Num_X   : constant Natural := R.x + 6;
               Num_Y   : constant Natural := R.y + 4;
               Right_X : Natural := Num_X + Num_W + 6;
               Cell_C  : constant Canvas := With_Clip (C, R);
            begin
               Fill_Rect (Cell_C, R, BG);

               --  Crisp Alloy cell gridlines.
               if Col > 0 then
                  Fill_Rect (Cell_C, (R.x, R.y, 1, R.h), Grid_Line);
               end if;
               if Row > 1 then
                  Fill_Rect (Cell_C, (R.x, R.y, R.w, 1), Grid_Line);
               end if;

               --  Date numeral (Today gets a crisp compact CuBit teal pill around the numeral
               --  so the top-right cell header keeps full space for weather icons & temps).
               if Is_Tod then
                  declare
                     Pill_W : constant Natural := Natural'Max (22, Num_W + 8);
                     Pill_R : constant Rect := (Num_X - 2, R.y + 3, Pill_W, 18);
                  begin
                     Fill_Rect (Cell_C, Pill_R, Colors.selection);
                     Draw_Emphasis_Text_Transparent
                       (Cell_C, Pill_R.x + (Pill_W - Num_W) / 2, Pill_R.y + 1,
                        Num_S, Colors.selectionText);
                     Right_X := Pill_R.x + Pill_W + 4;
                  end;
               elsif Is_Sel then
                  Draw_Emphasis_Text_Transparent (Cell_C, Num_X, Num_Y, Num_S, Colors.text);
               else
                  Draw_UI_Text_Transparent
                    (Cell_C, Num_X, Num_Y, Num_S,
                     (if In_Mo then Colors.text else Colors.muted));
               end if;

               --  Delegate Header_Right (weather) and Body_Rect (events/todos) to caller.
               declare
                  Hdr_Right : constant Rect :=
                    (x => Right_X,
                     y => R.y + 2,
                     w => (if R.x + R.w > Right_X + 4 then R.x + R.w - Right_X - 4 else 0),
                     h => Hdr_H);
                  Body_R : constant Rect :=
                    (x => R.x + 4,
                     y => R.y + Hdr_H + 4,
                     w => (if R.w > 8 then R.w - 8 else 0),
                     h => (if R.h > Hdr_H + 8 then R.h - Hdr_H - 8 else 0));
               begin
                  Draw_Cell_Body (Cell_C, D, In_Mo, Is_Tod, Is_Sel, Hdr_Right, Body_R, Colors);
               end;

               --  Crisp 2px selected cell border (matching Alloy selection accent).
               if Is_Sel then
                  Stroke_Rect (Cell_C, (R.x + 1, R.y + 1,
                                        (if R.w > 2 then R.w - 2 else 0),
                                        (if R.h > 2 then R.h - 2 else 0)),
                               Colors.selection, Colors.selection);
                  if Focused and then R.w > 4 and then R.h > 4 then
                     Stroke_Rect (Cell_C, (R.x + 2, R.y + 2, R.w - 4, R.h - 4),
                                  Blend (Colors.selection, Colors.field, 140),
                                  Blend (Colors.selection, Colors.field, 140));
                  end if;
               end if;
            end;
         end loop;
      end loop;
   end Draw_Month;
end CuBit.UI.Calendar_Grids;
