------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure, zero-heap-churn Calendar model with RFC 5545 (.ics) import/export,
--  recurrence expansion, and live IPC feed ingestion for weather.app
--  (com.cubit-os.weather.forecast) and notes.app (com.cubit-os.notes.todos).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Location;
with CuBit.UI.Calendar_Grids;

package Calendar_Model is
   package CG renames CuBit.UI.Calendar_Grids;

   Max_Events       : constant := 128;
   Max_Todos        : constant := 64;
   Max_Forecast     : constant := 14;
   Max_Title_Len    : constant := 64;
   Max_Loc_Len      : constant := 40;
   Max_Source_Len   : constant := 32;
   Max_Cond_Len     : constant := 24;
   Max_Day_Matches  : constant := 16;

   type View_Mode is (Mode_Month, Mode_Week, Mode_Agenda);

   type Holiday_Region is
     (Region_US,
      Region_CA,
      Region_UK,
      Region_JP,
      Region_Intl,
      Region_None);

   type Holiday_Pref is
     (Pref_Auto,
      Pref_US,
      Pref_CA,
      Pref_UK,
      Pref_JP,
      Pref_Intl,
      Pref_None);

   type Event_Category is (Cat_Work, Cat_Personal, Cat_Meal_Errand, Cat_Holiday);

   type Recurrence_Kind is (Recur_None, Recur_Daily, Recur_Weekly, Recur_Monthly, Recur_Yearly);

   type Weather_Icon_Kind is
     (WIcon_Sun, WIcon_Partly_Cloudy, WIcon_Overcast, WIcon_Fog,
      WIcon_Rain, WIcon_Snow, WIcon_Storm);

   type Calendar_Event is record
      Id           : Natural := 0;
      Active       : Boolean := False;
      Date         : CG.Calendar_Date := (2026, 12, 16);
      All_Day      : Boolean := False;
      Start_Min    : Natural range 0 .. 1439 := 600; -- 10:00
      End_Min      : Natural range 0 .. 1440 := 660; -- 11:00
      Category     : Event_Category := Cat_Work;
      Recurrence   : Recurrence_Kind := Recur_None;
      Reminder_Min : Natural := 15;
      Title        : String (1 .. Max_Title_Len) := [others => ' '];
      Title_Len    : Natural := 0;
      Location     : String (1 .. Max_Loc_Len) := [others => ' '];
      Loc_Len      : Natural := 0;
   end record;

   type Event_Array is array (1 .. Max_Events) of Calendar_Event;

   type Synced_Todo is record
      Active     : Boolean := False;
      Note_Index : Natural := 0;      --  1-based index in notes.app
      Note_Id    : Natural := 0;
      Checked    : Boolean := False;
      Has_Due    : Boolean := False;
      Due_Date   : CG.Calendar_Date := (2026, 12, 16);
      Text       : String (1 .. Max_Title_Len) := [others => ' '];
      Text_Len   : Natural := 0;
      Source     : String (1 .. Max_Source_Len) := [others => ' '];
      Source_Len : Natural := 0;
   end record;

   type Todo_Array is array (1 .. Max_Todos) of Synced_Todo;

   type Day_Weather is record
      Valid      : Boolean := False;
      Date       : CG.Calendar_Date := (2026, 12, 16);
      WMO_Code   : Natural := 0;
      Icon       : Weather_Icon_Kind := WIcon_Partly_Cloudy;
      Cond       : String (1 .. Max_Cond_Len) := [others => ' '];
      Cond_Len   : Natural := 0;
      Low_C10    : Integer := 0;
      High_C10   : Integer := 0;
      Precip_Pct : Natural := 0;
      Wind_Kph10 : Natural := 0;
      Wind_Deg   : Natural := 0;
   end record;

   type Forecast_Array is array (1 .. Max_Forecast) of Day_Weather;

   type Slot_List is array (1 .. Max_Day_Matches) of Natural;

   type Calendar_State is record
      Today          : CG.Calendar_Date := (2026, 12, 16);
      Selected_Date  : CG.Calendar_Date := (2026, 12, 16);
      View_Year      : CG.Year_Number   := 2026;
      View_Month     : CG.Month_Number  := 12;
      Mode           : View_Mode        := Mode_Month;

      Events         : Event_Array;
      Event_Count    : Natural := 0;
      Next_Event_Id  : Natural := 1;
      Selected_Ev_Id : Natural := 0;

      Todos          : Todo_Array;
      Todo_Count     : Natural := 0;
      Open_Todos     : Natural := 0;
      Notes_Synced   : Boolean := False;

      City_Name      : String (1 .. 32) := [others => ' '];
      City_Len       : Natural := 0;
      ICAO           : String (1 .. 4)  := "KDEN";
      Flight_Cat     : String (1 .. 4)  := "VFR ";
      Flight_Cat_Len : Natural := 3;
      Use_Metric     : Boolean := False;
      Forecast       : Forecast_Array;
      Forecast_Count : Natural := 0;
      Weather_Synced : Boolean := False;

      Home_Locale_Region : Holiday_Region := Region_US;
      Holiday_Setting    : Holiday_Pref := Pref_Auto;
      Holidays_Region    : Holiday_Region := Region_US;
      Holidays_Year      : CG.Year_Number := 2026;
      Holidays_Loaded    : Boolean := False;

      Last_Toggled_Todo_Idx : Natural := 0;
      Revision              : Natural := 1;
   end record;

   procedure Init_Default (S : out Calendar_State; Seed_Examples : Boolean := False);

   function Holiday_Region_From_Locale (Locale_Tag : String) return Holiday_Region;
   function Effective_Holiday_Region (S : Calendar_State) return Holiday_Region;
   function Parse_Holiday_Pref (Text : String) return Holiday_Pref;
   function Format_Holiday_Pref (Pref : Holiday_Pref) return String;

   procedure Apply_Home_Locale
     (S          : in out Calendar_State;
      Locale_Tag : String;
      Changed    : out Boolean);

   procedure Set_Holiday_Pref
     (S       : in out Calendar_State;
      Pref    : Holiday_Pref;
      Changed : out Boolean);

   procedure Populate_Holidays
     (S      : in out Calendar_State;
      Year   : CG.Year_Number;
      Region : Holiday_Region);

   --  Navigation.
   procedure Go_Today (S : in out Calendar_State);
   procedure Select_Date (S : in out Calendar_State; D : CG.Calendar_Date);
   procedure Step_Period (S : in out Calendar_State; Delta_Step : Integer);
   procedure Set_Mode (S : in out Calendar_State; M : View_Mode);

   --  Event CRUD + recurrence matching.
   procedure Add_Event
     (S            : in out Calendar_State;
      Date         : CG.Calendar_Date;
      Title        : String;
      Start_Min    : Natural := 540;
      End_Min      : Natural := 600;
      All_Day      : Boolean := False;
      Category     : Event_Category := Cat_Work;
      Location     : String := "";
      Recurrence   : Recurrence_Kind := Recur_None;
      Reminder_Min : Natural := 15;
      Created_Id   : out Natural);

   procedure Delete_Event (S : in out Calendar_State; Event_Id : Natural; Deleted : out Boolean);

   function Occurs_On (E : Calendar_Event; D : CG.Calendar_Date) return Boolean;

   procedure Events_For_Date
     (S       : Calendar_State;
      D       : CG.Calendar_Date;
      Matches : out Slot_List;
      Count   : out Natural);

   procedure Todos_For_Date
     (S       : Calendar_State;
      D       : CG.Calendar_Date;
      Matches : out Slot_List;
      Count   : out Natural);

   function Weather_For_Date (S : Calendar_State; D : CG.Calendar_Date) return Natural;

   procedure Toggle_Todo_Slot (S : in out Calendar_State; Slot : Positive);

   --  RFC 5545 (.ics) import & export.
   procedure Import_ICS
     (S        : in out Calendar_State;
      ICS_Text : String;
      Imported : out Natural);

   procedure Export_ICS
     (S      : Calendar_State;
      Buffer : out String;
      Length : out Natural);

   --  Live IPC feed ingestion matching weather.app & notes.app exact wire schemas.
   procedure Ingest_Weather_Forecast
     (S       : in out Calendar_State;
      Payload : String;
      Count   : out Natural);

   procedure Apply_System_Location
     (S       : in out Calendar_State;
      Loc     : CuBit.Location.Location_Record;
      Changed : out Boolean);

   procedure Ingest_Notes_Todos
     (S       : in out Calendar_State;
      Payload : String;
      Count   : out Natural);

   --  Formatting helpers.
   function WMO_To_Icon (WMO : Natural) return Weather_Icon_Kind;
   function Category_Label (C : Event_Category) return String;
   function Format_Time (Minutes : Natural) return String; -- "HH:MM"
   function Format_Temp_Short (C10 : Integer; Metric : Boolean) return String;
   function Format_Temp_Unit (C10 : Integer; Metric : Boolean) return String;
   function Format_Wind_Short (Kph10 : Natural; Deg : Natural; Metric : Boolean) return String;
end Calendar_Model;
