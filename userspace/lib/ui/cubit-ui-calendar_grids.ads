------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable Alloy 3D-beveled Month / Date Grid widget (CuBit.UI.Calendar_Grids)
--  supporting both full-size Calendar grids (with cell-content callbacks) and
--  compact Date Pickers (for Notes @due, Clock alarms, Lists, and Files).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Keys;
with CuBit.UI.Controls;
with CuBit.UI_Metrics;

package CuBit.UI.Calendar_Grids is
   subtype Year_Number  is Positive range 1970 .. 2999;
   subtype Month_Number is Positive range 1 .. 12;
   subtype Day_Number   is Positive range 1 .. 31;
   subtype Weekday      is Natural range 0 .. 6; -- 0 = Sunday .. 6 = Saturday
   subtype Grid_Rows    is Positive range 5 .. 6;

   type Calendar_Date is record
      Year  : Year_Number  := 2026;
      Month : Month_Number := 12;
      Day   : Day_Number   := 16;
   end record;

   type Grid_Layout is record
      View_Year   : Year_Number  := 2026;
      View_Month  : Month_Number := 12;
      Rows        : Grid_Rows    := 5;
      First_Date  : Calendar_Date := (2026, 11, 29);
      Header_Rect : Rect := (others => 0);
      Grid_Rect   : Rect := (others => 0);
      Cell_W      : Natural := 0;
      Cell_H      : Natural := 0;
   end record;

   --  Pure integer civil date utilities (zero heap, zero float).
   function Is_Leap_Year (Year : Year_Number) return Boolean;
   function Days_In_Month (Year : Year_Number; Month : Month_Number) return Day_Number;
   function Weekday_Of (D : Calendar_Date) return Weekday;
   function Compare (A, B : Calendar_Date) return Integer; -- -1, 0, +1
   function Add_Days (D : Calendar_Date; Delta_Days : Integer) return Calendar_Date;
   procedure Step_Month
     (Year         : in out Year_Number;
      Month        : in out Month_Number;
      Delta_Months : Integer);

   function Month_Name (M : Month_Number) return String;
   function Month_Short (M : Month_Number) return String;
   function Weekday_Name (W : Weekday) return String;
   function Weekday_Short (W : Weekday) return String;

   function Format_ISO (D : Calendar_Date) return String; -- "YYYY-MM-DD"
   procedure Parse_ISO (Text : String; D : out Calendar_Date; OK : out Boolean);

   --  Layout geometry & hit-testing.
   procedure Compute_Layout
     (Bounds     : Rect;
      View_Year  : Year_Number;
      View_Month : Month_Number;
      Header_H   : Positive := CuBit.UI_Metrics.Header_Height;
      Layout     : out Grid_Layout);

   function Cell_Rect
     (Layout : Grid_Layout;
      Row    : Positive;
      Col    : Weekday) return Rect;

   function Cell_Date
     (Layout : Grid_Layout;
      Row    : Positive;
      Col    : Weekday) return Calendar_Date;

   procedure Hit_Test
     (Layout   : Grid_Layout;
      X, Y     : Natural;
      Hit_Date : out Calendar_Date;
      Valid    : out Boolean);

   --  Standard keyboard navigation: Left/Right (+-1d), Up/Down (+-7d),
   --  Page_Up/Page_Down (+-1mo), Home/End_Key (Sun/Sat of week).
   procedure Handle_Key
     (Selected : in out Calendar_Date;
      Pressed  : CuBit.Keys.Chord;
      Changed  : out Boolean);

   --  Compact date-picker grid (centered day numerals, Today ring, selection fill).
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
      Layout     : out Grid_Layout);

   --  Full-size interactive month grid. Draws Alloy 3D-beveled Sun..Sat header,
   --  sunken white grid, date numerals, Today pill, selection frame, and invokes
   --  Draw_Cell_Body with each cell's clean Header_Right (e.g. weather) and
   --  Body_Rect (e.g. events / To-Do pills).
   generic
      with procedure Draw_Cell_Body
        (C            : Canvas;
         Date         : Calendar_Date;
         In_Month     : Boolean;
         Is_Today     : Boolean;
         Is_Selected  : Boolean;
         Header_Right : Rect;
         Body_Rect    : Rect;
         Colors       : Theme);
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
      Layout     : out Grid_Layout);
end CuBit.UI.Calendar_Grids;
