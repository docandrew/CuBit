------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure, bounded, zero-allocation model for Clock (clock.app, APP-010.1):
--  World Clock (IANA Time_Zones + DST rules), concurrent named Timers,
--  millisecond Stopwatch with laps, and recurring Alarms.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Civil_Time;
with Time_Zones;

package Clock_Model is
   Max_Cities : constant := 16;
   Max_Timers : constant := 16;
   Max_Laps   : constant := 64;
   Max_Alarms : constant := 16;
   Max_Label  : constant := 40;

   subtype City_Count  is Natural range 0 .. Max_Cities;
   subtype City_Index  is Positive range 1 .. Max_Cities;
   subtype Timer_Count is Natural range 0 .. Max_Timers;
   subtype Timer_Index is Positive range 1 .. Max_Timers;
   subtype Lap_Count   is Natural range 0 .. Max_Laps;
   subtype Lap_Index   is Positive range 1 .. Max_Laps;
   subtype Alarm_Count is Natural range 0 .. Max_Alarms;
   subtype Alarm_Index is Positive range 1 .. Max_Alarms;

   type Tab_Kind is (Tab_World, Tab_Timers, Tab_Stopwatch, Tab_Alarms);

   type Sync_Quality is
     (Quality_Unknown,
      Quality_RTC_Only,
      Quality_SNTP,
      Quality_NTS_Verified);

   type Timer_State is (Timer_Ready, Timer_Running, Timer_Paused, Timer_Done);

   type Repeat_Kind is (Repeat_Once, Repeat_Daily, Repeat_Weekdays, Repeat_Weekends);

   type Event_Kind is (Event_None, Event_Timer_Done, Event_Alarm_Fired);

   type Triggered_Event is record
      Kind      : Event_Kind := Event_None;
      Item_Id   : Positive := 1;
      Label     : String (1 .. Max_Label) := [others => ' '];
      Label_Len : Natural range 0 .. Max_Label := 0;
   end record;

   type World_City is record
      Zone      : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Label     : String (1 .. Max_Label) := [others => ' '];
      Label_Len : Natural range 0 .. Max_Label := 0;
   end record;

   type City_Array is array (City_Index) of World_City;

   type Timer_Item is record
      Id           : Positive := 1;
      Label        : String (1 .. Max_Label) := [others => ' '];
      Label_Len    : Natural range 0 .. Max_Label := 0;
      Duration_Ms  : Unsigned_64 := 60_000;
      Remaining_Ms : Unsigned_64 := 60_000;
      State        : Timer_State := Timer_Ready;
   end record;

   type Timer_Array is array (Timer_Index) of Timer_Item;

   type Lap_Record is record
      Number   : Positive := 1;
      Split_Us : Unsigned_64 := 0;
      Total_Us : Unsigned_64 := 0;
   end record;

   type Lap_Array is array (Lap_Index) of Lap_Record;

   type Stopwatch_State is record
      Running      : Boolean := False;
      Elapsed_Us   : Unsigned_64 := 0;
      Last_Lap_Us  : Unsigned_64 := 0;
      Laps         : Lap_Array;
      Lap_Total    : Lap_Count := 0;
      Fastest_Lap  : Natural range 0 .. Max_Laps := 0;
      Slowest_Lap  : Natural range 0 .. Max_Laps := 0;
   end record;

   type Alarm_Item is record
      Id             : Positive := 1;
      Hour           : Natural range 0 .. 23 := 7;
      Minute         : Natural range 0 .. 59 := 0;
      Label          : String (1 .. Max_Label) := [others => ' '];
      Label_Len      : Natural range 0 .. Max_Label := 0;
      Repeat         : Repeat_Kind := Repeat_Daily;
      Enabled        : Boolean := True;
      Last_Fired_Day : Integer_64 := -1;
   end record;

   type Alarm_Array is array (Alarm_Index) of Alarm_Item;

   type Model_State is record
      Active_Tab   : Tab_Kind := Tab_Timers;
      Use_24h      : Boolean := False;
      Local_Zone   : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Now_UTC      : Integer_64 := 1_797_441_268; -- 2026-12-16 17:14:28 UTC
      Quality      : Sync_Quality := Quality_RTC_Only;
      Last_Mono_Us : Unsigned_64 := 0;
      Has_Mono     : Boolean := False;

      --  World Clock
      Cities        : City_Array;
      City_Total    : City_Count := 0;
      Selected_City : City_Count := 0;

      --  Timers
      Timers         : Timer_Array;
      Timer_Total    : Timer_Count := 0;
      Selected_Timer : Timer_Count := 0;
      Next_Timer_Id  : Positive := 1;

      --  Stopwatch
      Stopwatch      : Stopwatch_State;
      Selected_Lap   : Lap_Count := 0;

      --  Alarms
      Alarms         : Alarm_Array;
      Alarm_Total    : Alarm_Count := 0;
      Selected_Alarm : Alarm_Count := 0;
      Next_Alarm_Id  : Positive := 1;
   end record;

   procedure Initialize
     (M          : out Model_State;
      Local_Zone : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Now_UTC    : Integer_64 := 1_797_441_268;
      Quality    : Sync_Quality := Quality_RTC_Only;
      Seed_Demo  : Boolean := False);

   --  Advance timers, stopwatch, and alarm checks from monotonic microseconds.
   procedure Tick
     (M           : in out Model_State;
      Now_Mono_Us : Unsigned_64;
      Now_UTC     : Integer_64;
      Fired       : out Triggered_Event);

   --  Suggested next wakeup delta in milliseconds (zero busy-polling).
   function Next_Wake_Delta_Ms (M : Model_State) return Unsigned_64;

   --  World Clock operations.
   procedure Add_City
     (M     : in out Model_State;
      Zone  : Time_Zones.Time_Zone;
      Label : String;
      Added : out Boolean);
   procedure Add_City_By_Name
     (M         : in out Model_State;
      IANA_Name : String;
      Label     : String;
      Added     : out Boolean);
   procedure Remove_City (M : in out Model_State; Index : City_Count);
   function Zone_Offset_Seconds (Zone : Time_Zones.Time_Zone; UTC : Integer_64) return Integer_32;
   function Local_Date_Time (Zone : Time_Zones.Time_Zone; UTC : Integer_64) return Civil_Time.Date_Time;

   --  Timer operations.
   procedure Add_Timer
     (M           : in out Model_State;
      Label       : String;
      Duration_Ms : Unsigned_64;
      Auto_Start  : Boolean := True;
      Created_Idx : out Timer_Count);
   procedure Toggle_Timer (M : in out Model_State; Index : Timer_Count);
   procedure Start_Timer (M : in out Model_State; Index : Timer_Count);
   procedure Pause_Timer (M : in out Model_State; Index : Timer_Count);
   procedure Reset_Timer (M : in out Model_State; Index : Timer_Count);
   procedure Remove_Timer (M : in out Model_State; Index : Timer_Count);
   function Running_Timer_Count (M : Model_State) return Timer_Count;
   function Timer_Progress_Percent (T : Timer_Item) return Natural;

   --  Stopwatch operations.
   procedure Stopwatch_Toggle (M : in out Model_State);
   procedure Stopwatch_Lap (M : in out Model_State);
   procedure Stopwatch_Reset (M : in out Model_State);

   --  Alarm operations.
   procedure Add_Alarm
     (M           : in out Model_State;
      Hour        : Natural;
      Minute      : Natural;
      Label       : String;
      Repeat      : Repeat_Kind;
      Enabled     : Boolean := True;
      Created_Idx : out Alarm_Count);
   procedure Toggle_Alarm (M : in out Model_State; Index : Alarm_Count);
   procedure Remove_Alarm (M : in out Model_State; Index : Alarm_Count);
   function Armed_Alarm_Count (M : Model_State) return Alarm_Count;

   --  Formatting helpers.
   function Weekday_Index (Year : Civil_Time.Year_Number; Month : Civil_Time.Month_Number;
                           Day : Civil_Time.Day_Number) return Natural; -- 0=Sun .. 6=Sat
   function Weekday_Name (Dow : Natural) return String;
   function Month_Short_Name (Month : Civil_Time.Month_Number) return String;
   function Quality_Label (Q : Sync_Quality) return String;
   function Timer_State_Label (S : Timer_State) return String;
   function Repeat_Label (R : Repeat_Kind) return String;
   function Format_Unsigned (V : Unsigned_64) return String;
   function Format_Time (DT : Civil_Time.Date_Time; Use_24h : Boolean; With_Seconds : Boolean := True) return String;
   function Format_Hour_Min (Hour, Minute : Natural; Use_24h : Boolean) return String;
   function Format_Date_Full (DT : Civil_Time.Date_Time) return String;
   function Format_Date_Short (DT : Civil_Time.Date_Time) return String;
   function Format_UTC_Offset (Offset_Sec : Integer_32) return String;
   function Format_Hour_Diff (Target_Sec, Local_Sec : Integer_32) return String;
   function Format_Duration_Ms (Ms : Unsigned_64) return String;
   function Format_Stopwatch_Us (Us : Unsigned_64) return String;
   function City_Label (C : World_City) return String;
   function Timer_Label (T : Timer_Item) return String;
   function Alarm_Label (A : Alarm_Item) return String;
   function Event_Label (E : Triggered_Event) return String;
   function Format_Clipboard_Summary (M : Model_State) return String;

end Clock_Model;
