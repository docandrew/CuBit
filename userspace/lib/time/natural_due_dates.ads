------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure natural-language due-date parser and ISO anchor formatter shared by
--  Notes (notes.app) and Calendar (calendar.app).
--
--  @description
--  Parses human-friendly due expressions such as:
--    - ISO:          "2026-12-23", "2026-12-23 14:00"
--    - Relative:     "today", "tomorrow", "yesterday", "next week", "in 3 days", "+5d"
--    - Weekdays:     "Monday", "Mon", "next Friday", "Fri 14:00"
--    - Day Month:    "23 Dec", "23 Dec 2026", "23rd December", "23 Dec 2026 09:30"
--    - Month Day:    "Dec 23", "Dec 23, 2026", "December 23 2026"
--    - Slash/Dash:   "12/23", "12/23/2026", "12/23/26"
--  Relative expressions are anchored to a concrete YYYY-MM-DD date relative to
--  Today so "@due(tomorrow)" never keeps sliding one day into the future.
------------------------------------------------------------------------------
pragma Ada_2022;
with Civil_Time;

package Natural_Due_Dates with Pure is
   Max_Time_Len : constant := 8;

   type Parsed_Due is record
      Valid     : Boolean := False;
      Year      : Civil_Time.Year_Number := 2026;
      Month     : Civil_Time.Month_Number := 1;
      Day       : Civil_Time.Day_Number := 1;
      Time_Str  : String (1 .. Max_Time_Len) := [others => ' '];
      Time_Len  : Natural range 0 .. Max_Time_Len := 0;
   end record;

   procedure Add_Days
     (Y  : Civil_Time.Year_Number;
      M  : Civil_Time.Month_Number;
      D  : Civil_Time.Day_Number;
      Delta_Days : Integer;
      OY : out Civil_Time.Year_Number;
      OM : out Civil_Time.Month_Number;
      OD : out Civil_Time.Day_Number);

   --  0 = Sunday, 1 = Monday, ..., 6 = Saturday.
   function Weekday_Of
     (Y : Civil_Time.Year_Number;
      M : Civil_Time.Month_Number;
      D : Civil_Time.Day_Number) return Natural;

   function Parse
     (Raw     : String;
      Today_Y : Civil_Time.Year_Number;
      Today_M : Civil_Time.Month_Number;
      Today_D : Civil_Time.Day_Number) return Parsed_Due;

   --  Format a parsed due date as canonical "YYYY-MM-DD" or "YYYY-MM-DD HH:MM".
   procedure Format_ISO
     (P   : Parsed_Due;
      Buf : out String;
      Len : out Natural);

   --  If Raw parses cleanly, writes canonical anchored ISO date into Out_Buf;
   --  otherwise leaves Anchored = False and copies trimmed Raw unchanged.
   procedure Normalize_Due
     (Raw      : String;
      Today_Y  : Civil_Time.Year_Number;
      Today_M  : Civil_Time.Month_Number;
      Today_D  : Civil_Time.Day_Number;
      Out_Buf  : out String;
      Out_Len  : out Natural;
      Anchored : out Boolean);
end Natural_Due_Dates;
