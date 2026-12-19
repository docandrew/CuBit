------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Clock_Model (pure, bounded, zero heap allocation).
------------------------------------------------------------------------------
pragma Ada_2022;
with Time_Zone_Rules;

package body Clock_Model is

   procedure Copy_Bounded
     (Dst : out String;
      Len : out Natural;
      Src : String)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      Len := N;
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
   end Copy_Bounded;

   function Two_Digit (N : Natural) return String is
      D  : constant Natural := N mod 100;
      Hi : constant Character := Character'Val (Character'Pos ('0') + D / 10);
      Lo : constant Character := Character'Val (Character'Pos ('0') + D mod 10);
   begin
      return [1 => Hi, 2 => Lo];
   end Two_Digit;

   function Format_Unsigned (V : Unsigned_64) return String is
      Img : constant String := Unsigned_64'Image (V);
   begin
      if Img'Length > 0 and then Img (Img'First) = ' ' then
         return Img (Img'First + 1 .. Img'Last);
      end if;
      return Img;
   end Format_Unsigned;

   function Zone_Offset_Seconds (Zone : Time_Zones.Time_Zone; UTC : Integer_64) return Integer_32 is
   begin
      if Time_Zone_Rules.Supported (UTC) then
         return Time_Zone_Rules.Offset (Zone, UTC);
      end if;
      return 0;
   end Zone_Offset_Seconds;

   function Local_Date_Time (Zone : Time_Zones.Time_Zone; UTC : Integer_64) return Civil_Time.Date_Time is
      Off      : constant Integer_64 := Integer_64 (Zone_Offset_Seconds (Zone, UTC));
      Shifted  : constant Integer_64 := UTC + Off;
      Clamped  : constant Civil_Time.Timestamp :=
        (if Shifted < Civil_Time.Timestamp'First then Civil_Time.Timestamp'First
         elsif Shifted > Civil_Time.Timestamp'Last then Civil_Time.Timestamp'Last
         else Shifted);
   begin
      return Civil_Time.Split (Clamped);
   end Local_Date_Time;

   procedure Initialize
     (M          : out Model_State;
      Local_Zone : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Now_UTC    : Integer_64 := 1_797_441_268;
      Quality    : Sync_Quality := Quality_RTC_Only;
      Seed_Demo  : Boolean := False)
   is
      Added : Boolean;
      Idx_T : Timer_Count;
      Idx_A : Alarm_Count;
   begin
      M := (others => <>);
      M.Active_Tab := Tab_World;
      M.Use_24h := False;
      M.Local_Zone := Local_Zone;
      M.Now_UTC := Now_UTC;
      M.Quality := Quality;

      --  Always show the user's local time zone first.
      declare
         ZN    : constant String := Time_Zones.Name (Local_Zone);
         Start : Integer := ZN'First;
      begin
         for I in reverse ZN'Range loop
            if ZN (I) = '/' then
               Start := I + 1;
               exit;
            end if;
         end loop;
         declare
            Friendly : String := ZN (Start .. ZN'Last);
         begin
            for Ch of Friendly loop
               if Ch = '_' then
                  Ch := ' ';
               end if;
            end loop;
            Add_City (M, Local_Zone, Friendly, Added);
         end;
      end;

      if not Seed_Demo then
         return;
      end if;

      M.Active_Tab := Tab_Timers;
      Add_City_By_Name (M, "America/New_York", "New York", Added);
      Add_City_By_Name (M, "Europe/London", "London", Added);
      Add_City_By_Name (M, "Europe/Zurich", "Zurich", Added);
      Add_City_By_Name (M, "Asia/Tokyo", "Tokyo", Added);
      Add_City_By_Name (M, "UTC", "UTC", Added);

      Add_Timer (M, "Deep Work (Pomodoro)", 25 * 60_000, Auto_Start => False, Created_Idx => Idx_T);
      Add_Timer (M, "Tea Steep", 3 * 60_000, Auto_Start => False, Created_Idx => Idx_T);
      Add_Timer (M, "Build Check", 10 * 60_000, Auto_Start => False, Created_Idx => Idx_T);
      M.Selected_Timer := 1;

      Add_Alarm (M, 7, 30, "Morning Standup", Repeat_Weekdays, Enabled => False, Created_Idx => Idx_A);
      Add_Alarm (M, 17, 0, "End of Day Wrap", Repeat_Weekdays, Enabled => False, Created_Idx => Idx_A);
      M.Selected_Alarm := 1;
   end Initialize;

   procedure Recompute_Lap_Extremes (SW : in out Stopwatch_State) is
      Min_Idx : Natural := 0;
      Max_Idx : Natural := 0;
   begin
      if SW.Lap_Total < 2 then
         SW.Fastest_Lap := 0;
         SW.Slowest_Lap := 0;
         return;
      end if;
      Min_Idx := 1;
      Max_Idx := 1;
      for I in 2 .. SW.Lap_Total loop
         if SW.Laps (I).Split_Us < SW.Laps (Min_Idx).Split_Us then
            Min_Idx := I;
         end if;
         if SW.Laps (I).Split_Us > SW.Laps (Max_Idx).Split_Us then
            Max_Idx := I;
         end if;
      end loop;
      SW.Fastest_Lap := Min_Idx;
      SW.Slowest_Lap := Max_Idx;
   end Recompute_Lap_Extremes;

   procedure Tick
     (M           : in out Model_State;
      Now_Mono_Us : Unsigned_64;
      Now_UTC     : Integer_64;
      Fired       : out Triggered_Event)
   is
      Delta_Us : Unsigned_64 := 0;
      Delta_Ms : Unsigned_64 := 0;
   begin
      Fired := (others => <>);
      M.Now_UTC := Now_UTC;

      if M.Has_Mono and then Now_Mono_Us > M.Last_Mono_Us then
         Delta_Us := Now_Mono_Us - M.Last_Mono_Us;
         Delta_Ms := Delta_Us / 1_000;
      end if;
      M.Last_Mono_Us := Now_Mono_Us;
      M.Has_Mono := True;

      --  1. Advance running Stopwatch with microsecond accuracy.
      if M.Stopwatch.Running and then Delta_Us > 0 then
         M.Stopwatch.Elapsed_Us := M.Stopwatch.Elapsed_Us + Delta_Us;
      end if;

      --  2. Advance running Timers.
      if Delta_Ms > 0 then
         for I in 1 .. M.Timer_Total loop
            if M.Timers (I).State = Timer_Running then
               if Delta_Ms >= M.Timers (I).Remaining_Ms then
                  M.Timers (I).Remaining_Ms := 0;
                  M.Timers (I).State := Timer_Done;
                  if Fired.Kind = Event_None then
                     Fired.Kind := Event_Timer_Done;
                     Fired.Item_Id := M.Timers (I).Id;
                     Fired.Label := M.Timers (I).Label;
                     Fired.Label_Len := M.Timers (I).Label_Len;
                  end if;
               else
                  M.Timers (I).Remaining_Ms := M.Timers (I).Remaining_Ms - Delta_Ms;
               end if;
            end if;
         end loop;
      end if;

      --  3. Check armed Alarms against local civil time.
      declare
         DT      : constant Civil_Time.Date_Time := Local_Date_Time (M.Local_Zone, Now_UTC);
         Dow     : constant Natural := Weekday_Index (DT.Year, DT.Month, DT.Day);
         Day_Key : constant Integer_64 :=
           Integer_64 (DT.Year) * 10_000 + Integer_64 (DT.Month) * 100 + Integer_64 (DT.Day);
      begin
         for I in 1 .. M.Alarm_Total loop
            declare
               A : Alarm_Item renames M.Alarms (I);
               Day_Match : constant Boolean :=
                 (case A.Repeat is
                    when Repeat_Once | Repeat_Daily => True,
                    when Repeat_Weekdays            => Dow in 1 .. 5,
                    when Repeat_Weekends            => Dow = 0 or else Dow = 6);
            begin
               if A.Enabled and then Day_Match
                 and then A.Hour = DT.Hour
                 and then A.Minute = DT.Minute
                 and then DT.Second <= 5
                 and then A.Last_Fired_Day /= Day_Key
               then
                  A.Last_Fired_Day := Day_Key;
                  if A.Repeat = Repeat_Once then
                     A.Enabled := False;
                  end if;
                  if Fired.Kind = Event_None then
                     Fired.Kind := Event_Alarm_Fired;
                     Fired.Item_Id := A.Id;
                     Fired.Label := A.Label;
                     Fired.Label_Len := A.Label_Len;
                  end if;
               end if;
            end;
         end loop;
      end;
   end Tick;

   function Next_Wake_Delta_Ms (M : Model_State) return Unsigned_64 is
   begin
      if M.Stopwatch.Running and then M.Active_Tab = Tab_Stopwatch then
         return 50;  -- Crisp 20 Hz stopwatch readout only while active.
      elsif Running_Timer_Count (M) > 0 then
         return 250; -- Snappy sub-second timer countdown updates.
      else
         return 1_000; -- 1 Hz wall-clock second tick.
      end if;
   end Next_Wake_Delta_Ms;

   procedure Add_City
     (M     : in out Model_State;
      Zone  : Time_Zones.Time_Zone;
      Label : String;
      Added : out Boolean)
   is
      use type Time_Zones.Time_Zone;
   begin
      Added := False;
      for I in 1 .. M.City_Total loop
         if M.Cities (I).Zone = Zone then
            return;
         end if;
      end loop;
      if M.City_Total = Max_Cities then
         return;
      end if;
      M.City_Total := M.City_Total + 1;
      M.Cities (M.City_Total).Zone := Zone;
      Copy_Bounded (M.Cities (M.City_Total).Label, M.Cities (M.City_Total).Label_Len,
                    (if Label'Length > 0 then Label else Time_Zones.Name (Zone)));
      if M.Selected_City = 0 then
         M.Selected_City := 1;
      end if;
      Added := True;
   end Add_City;

   procedure Add_City_By_Name
     (M         : in out Model_State;
      IANA_Name : String;
      Label     : String;
      Added     : out Boolean)
   is
      Z     : Time_Zones.Time_Zone;
      Found : Boolean := False;
   begin
      Added := False;
      Time_Zones.Find (IANA_Name, Z, Found);
      if not Found then
         return;
      end if;
      Add_City (M, Z, (if Label'Length > 0 then Label else IANA_Name), Added);
   end Add_City_By_Name;

   procedure Remove_City (M : in out Model_State; Index : City_Count) is
   begin
      if Index not in 1 .. M.City_Total or else M.City_Total <= 1 then
         return;
      end if;
      for I in Index .. M.City_Total - 1 loop
         M.Cities (I) := M.Cities (I + 1);
      end loop;
      M.City_Total := M.City_Total - 1;
      if M.Selected_City > M.City_Total then
         M.Selected_City := M.City_Total;
      end if;
   end Remove_City;

   procedure Add_Timer
     (M           : in out Model_State;
      Label       : String;
      Duration_Ms : Unsigned_64;
      Auto_Start  : Boolean := True;
      Created_Idx : out Timer_Count)
   is
      Dur : constant Unsigned_64 := Unsigned_64'Max (1_000, Duration_Ms);
   begin
      Created_Idx := 0;
      if M.Timer_Total = Max_Timers then
         return;
      end if;
      M.Timer_Total := M.Timer_Total + 1;
      Created_Idx := M.Timer_Total;
      M.Timers (Created_Idx).Id := M.Next_Timer_Id;
      if M.Next_Timer_Id < Positive'Last then
         M.Next_Timer_Id := M.Next_Timer_Id + 1;
      end if;
      Copy_Bounded (M.Timers (Created_Idx).Label, M.Timers (Created_Idx).Label_Len,
                    (if Label'Length > 0 then Label else "Timer"));
      M.Timers (Created_Idx).Duration_Ms := Dur;
      M.Timers (Created_Idx).Remaining_Ms := Dur;
      M.Timers (Created_Idx).State := (if Auto_Start then Timer_Running else Timer_Ready);
      M.Selected_Timer := Created_Idx;
   end Add_Timer;

   procedure Start_Timer (M : in out Model_State; Index : Timer_Count) is
   begin
      if Index not in 1 .. M.Timer_Total then
         return;
      end if;
      if M.Timers (Index).State = Timer_Done or else M.Timers (Index).Remaining_Ms = 0 then
         M.Timers (Index).Remaining_Ms := M.Timers (Index).Duration_Ms;
      end if;
      M.Timers (Index).State := Timer_Running;
   end Start_Timer;

   procedure Pause_Timer (M : in out Model_State; Index : Timer_Count) is
   begin
      if Index in 1 .. M.Timer_Total and then M.Timers (Index).State = Timer_Running then
         M.Timers (Index).State := Timer_Paused;
      end if;
   end Pause_Timer;

   procedure Toggle_Timer (M : in out Model_State; Index : Timer_Count) is
   begin
      if Index not in 1 .. M.Timer_Total then
         return;
      end if;
      if M.Timers (Index).State = Timer_Running then
         Pause_Timer (M, Index);
      else
         Start_Timer (M, Index);
      end if;
   end Toggle_Timer;

   procedure Reset_Timer (M : in out Model_State; Index : Timer_Count) is
   begin
      if Index not in 1 .. M.Timer_Total then
         return;
      end if;
      M.Timers (Index).Remaining_Ms := M.Timers (Index).Duration_Ms;
      M.Timers (Index).State := Timer_Ready;
   end Reset_Timer;

   procedure Remove_Timer (M : in out Model_State; Index : Timer_Count) is
   begin
      if Index not in 1 .. M.Timer_Total then
         return;
      end if;
      for I in Index .. M.Timer_Total - 1 loop
         M.Timers (I) := M.Timers (I + 1);
      end loop;
      M.Timer_Total := M.Timer_Total - 1;
      if M.Selected_Timer > M.Timer_Total then
         M.Selected_Timer := M.Timer_Total;
      end if;
   end Remove_Timer;

   function Running_Timer_Count (M : Model_State) return Timer_Count is
      Count : Timer_Count := 0;
   begin
      for I in 1 .. M.Timer_Total loop
         if M.Timers (I).State = Timer_Running then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Running_Timer_Count;

   function Timer_Progress_Percent (T : Timer_Item) return Natural is
   begin
      if T.Duration_Ms = 0 then
         return 100;
      elsif T.Remaining_Ms >= T.Duration_Ms then
         return 0;
      else
         declare
            Elapsed : constant Unsigned_64 := T.Duration_Ms - T.Remaining_Ms;
         begin
            return Natural'Min (100, Natural ((Elapsed * 100) / T.Duration_Ms));
         end;
      end if;
   end Timer_Progress_Percent;

   procedure Stopwatch_Toggle (M : in out Model_State) is
   begin
      M.Stopwatch.Running := not M.Stopwatch.Running;
   end Stopwatch_Toggle;

   procedure Stopwatch_Lap (M : in out Model_State) is
      Total : constant Unsigned_64 := M.Stopwatch.Elapsed_Us;
      Split : constant Unsigned_64 :=
        (if Total >= M.Stopwatch.Last_Lap_Us then Total - M.Stopwatch.Last_Lap_Us else 0);
   begin
      if Total = 0 and then not M.Stopwatch.Running then
         return;
      end if;
      if M.Stopwatch.Lap_Total = Max_Laps then
         for I in 1 .. Max_Laps - 1 loop
            M.Stopwatch.Laps (I) := M.Stopwatch.Laps (I + 1);
         end loop;
         M.Stopwatch.Lap_Total := Max_Laps - 1;
      end if;
      M.Stopwatch.Lap_Total := M.Stopwatch.Lap_Total + 1;
      M.Stopwatch.Laps (M.Stopwatch.Lap_Total) :=
        (Number   => M.Stopwatch.Lap_Total,
         Split_Us => Split,
         Total_Us => Total);
      M.Stopwatch.Last_Lap_Us := Total;
      M.Selected_Lap := M.Stopwatch.Lap_Total;
      Recompute_Lap_Extremes (M.Stopwatch);
   end Stopwatch_Lap;

   procedure Stopwatch_Reset (M : in out Model_State) is
   begin
      M.Stopwatch := (others => <>);
      M.Selected_Lap := 0;
   end Stopwatch_Reset;

   procedure Add_Alarm
     (M           : in out Model_State;
      Hour        : Natural;
      Minute      : Natural;
      Label       : String;
      Repeat      : Repeat_Kind;
      Enabled     : Boolean := True;
      Created_Idx : out Alarm_Count)
   is
   begin
      Created_Idx := 0;
      if M.Alarm_Total = Max_Alarms or else Hour > 23 or else Minute > 59 then
         return;
      end if;
      M.Alarm_Total := M.Alarm_Total + 1;
      Created_Idx := M.Alarm_Total;
      M.Alarms (Created_Idx).Id := M.Next_Alarm_Id;
      if M.Next_Alarm_Id < Positive'Last then
         M.Next_Alarm_Id := M.Next_Alarm_Id + 1;
      end if;
      M.Alarms (Created_Idx).Hour := Hour;
      M.Alarms (Created_Idx).Minute := Minute;
      Copy_Bounded (M.Alarms (Created_Idx).Label, M.Alarms (Created_Idx).Label_Len,
                    (if Label'Length > 0 then Label else "Alarm"));
      M.Alarms (Created_Idx).Repeat := Repeat;
      M.Alarms (Created_Idx).Enabled := Enabled;
      M.Alarms (Created_Idx).Last_Fired_Day := -1;
      M.Selected_Alarm := Created_Idx;
   end Add_Alarm;

   procedure Toggle_Alarm (M : in out Model_State; Index : Alarm_Count) is
   begin
      if Index in 1 .. M.Alarm_Total then
         M.Alarms (Index).Enabled := not M.Alarms (Index).Enabled;
      end if;
   end Toggle_Alarm;

   procedure Remove_Alarm (M : in out Model_State; Index : Alarm_Count) is
   begin
      if Index not in 1 .. M.Alarm_Total then
         return;
      end if;
      for I in Index .. M.Alarm_Total - 1 loop
         M.Alarms (I) := M.Alarms (I + 1);
      end loop;
      M.Alarm_Total := M.Alarm_Total - 1;
      if M.Selected_Alarm > M.Alarm_Total then
         M.Selected_Alarm := M.Alarm_Total;
      end if;
   end Remove_Alarm;

   function Armed_Alarm_Count (M : Model_State) return Alarm_Count is
      Count : Alarm_Count := 0;
   begin
      for I in 1 .. M.Alarm_Total loop
         if M.Alarms (I).Enabled then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Armed_Alarm_Count;

   --  Sakamoto's algorithm: 0=Sunday .. 6=Saturday.
   function Weekday_Index
     (Year  : Civil_Time.Year_Number;
      Month : Civil_Time.Month_Number;
      Day   : Civil_Time.Day_Number) return Natural
   is
      T : constant array (1 .. 12) of Natural := [0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4];
      Y : Natural := Year;
   begin
      if Month < 3 then
         Y := Y - 1;
      end if;
      return (Y + Y / 4 - Y / 100 + Y / 400 + T (Month) + Day) mod 7;
   end Weekday_Index;

   function Weekday_Name (Dow : Natural) return String is
     (case Dow mod 7 is
        when 0 => "Sunday",
        when 1 => "Monday",
        when 2 => "Tuesday",
        when 3 => "Wednesday",
        when 4 => "Thursday",
        when 5 => "Friday",
        when others => "Saturday");

   function Month_Short_Name (Month : Civil_Time.Month_Number) return String is
     (case Month is
        when 1 => "Jan", when 2 => "Feb", when 3 => "Mar", when 4 => "Apr",
        when 5 => "May", when 6 => "Jun", when 7 => "Jul", when 8 => "Aug",
        when 9 => "Sep", when 10 => "Oct", when 11 => "Nov", when 12 => "Dec");

   function Quality_Label (Q : Sync_Quality) return String is
     (case Q is
        when Quality_Unknown      => "Unsynced",
        when Quality_RTC_Only     => "RTC Only",
        when Quality_SNTP         => "SNTP Sync",
        when Quality_NTS_Verified => "NTS Verified");

   function Timer_State_Label (S : Timer_State) return String is
     (case S is
        when Timer_Ready   => "Ready",
        when Timer_Running => "Running",
        when Timer_Paused  => "Paused",
        when Timer_Done    => "Done");

   function Repeat_Label (R : Repeat_Kind) return String is
     (case R is
        when Repeat_Once     => "Once",
        when Repeat_Daily    => "Daily",
        when Repeat_Weekdays => "Weekdays",
        when Repeat_Weekends => "Weekends");

   function Format_Time
     (DT           : Civil_Time.Date_Time;
      Use_24h      : Boolean;
      With_Seconds : Boolean := True) return String
   is
      Sec : constant String := (if With_Seconds then ":" & Two_Digit (DT.Second) else "");
   begin
      if Use_24h then
         return Two_Digit (DT.Hour) & ":" & Two_Digit (DT.Minute) & Sec;
      else
         declare
            Is_PM : constant Boolean := DT.Hour >= 12;
            H12   : constant Natural := (if DT.Hour mod 12 = 0 then 12 else DT.Hour mod 12);
         begin
            return Format_Unsigned (Unsigned_64 (H12)) & ":" & Two_Digit (DT.Minute) & Sec &
              (if Is_PM then " PM" else " AM");
         end;
      end if;
   end Format_Time;

   function Format_Hour_Min (Hour, Minute : Natural; Use_24h : Boolean) return String is
      DT : constant Civil_Time.Date_Time :=
        (Year => 2026, Month => 1, Day => 1,
         Hour => Natural'Min (23, Hour), Minute => Natural'Min (59, Minute), Second => 0);
   begin
      return Format_Time (DT, Use_24h, With_Seconds => False);
   end Format_Hour_Min;

   function Format_Date_Full (DT : Civil_Time.Date_Time) return String is
   begin
      return Weekday_Name (Weekday_Index (DT.Year, DT.Month, DT.Day)) & ", " &
        Month_Short_Name (DT.Month) & " " & Format_Unsigned (Unsigned_64 (DT.Day)) &
        ", " & Format_Unsigned (Unsigned_64 (DT.Year));
   end Format_Date_Full;

   function Format_Date_Short (DT : Civil_Time.Date_Time) return String is
   begin
      return Month_Short_Name (DT.Month) & " " & Format_Unsigned (Unsigned_64 (DT.Day));
   end Format_Date_Short;

   function Format_UTC_Offset (Offset_Sec : Integer_32) return String is
      Sign : constant String := (if Offset_Sec < 0 then "-" else "+");
      Abs_S : constant Unsigned_64 := Unsigned_64 (abs Integer_64 (Offset_Sec));
      Hrs   : constant Unsigned_64 := Abs_S / 3_600;
      Mins  : constant Unsigned_64 := (Abs_S / 60) mod 60;
   begin
      if Offset_Sec = 0 then
         return "UTC";
      elsif Mins = 0 then
         return "UTC" & Sign & Format_Unsigned (Hrs);
      else
         return "UTC" & Sign & Format_Unsigned (Hrs) & ":" & Two_Digit (Natural (Mins));
      end if;
   end Format_UTC_Offset;

   function Format_Hour_Diff (Target_Sec, Local_Sec : Integer_32) return String is
      Diff : constant Integer_64 := Integer_64 (Target_Sec) - Integer_64 (Local_Sec);
      Sign : constant String := (if Diff < 0 then "-" else "+");
      Abs_M : constant Unsigned_64 := Unsigned_64 (abs Diff) / 60;
      Hrs   : constant Unsigned_64 := Abs_M / 60;
      Mins  : constant Unsigned_64 := Abs_M mod 60;
   begin
      if Diff = 0 then
         return "Local";
      elsif Mins = 0 then
         return Sign & Format_Unsigned (Hrs) & "h";
      else
         return Sign & Format_Unsigned (Hrs) & "h" & Two_Digit (Natural (Mins)) & "m";
      end if;
   end Format_Hour_Diff;

   function Format_Duration_Ms (Ms : Unsigned_64) return String is
      Total_Sec : constant Unsigned_64 := (Ms + 999) / 1_000;
      Hours     : constant Unsigned_64 := Total_Sec / 3_600;
      Minutes   : constant Unsigned_64 := (Total_Sec / 60) mod 60;
      Seconds   : constant Unsigned_64 := Total_Sec mod 60;
   begin
      if Ms = 0 then
         return "00:00";
      elsif Hours > 0 then
         return Format_Unsigned (Hours) & ":" &
           Two_Digit (Natural (Minutes)) & ":" & Two_Digit (Natural (Seconds));
      else
         return Two_Digit (Natural (Minutes)) & ":" & Two_Digit (Natural (Seconds));
      end if;
   end Format_Duration_Ms;

   function Format_Stopwatch_Us (Us : Unsigned_64) return String is
      Total_Cs : constant Unsigned_64 := Us / 10_000;
      Cs       : constant Natural := Natural (Total_Cs mod 100);
      Total_S  : constant Unsigned_64 := Total_Cs / 100;
      Sec      : constant Natural := Natural (Total_S mod 60);
      Min      : constant Natural := Natural ((Total_S / 60) mod 60);
      Hrs      : constant Unsigned_64 := Total_S / 3_600;
   begin
      return Two_Digit (Natural (Hrs mod 100)) & ":" & Two_Digit (Min) & ":" &
        Two_Digit (Sec) & "." & Two_Digit (Cs);
   end Format_Stopwatch_Us;

   function City_Label (C : World_City) return String is
     (if C.Label_Len > 0 then C.Label (1 .. C.Label_Len) else Time_Zones.Name (C.Zone));

   function Timer_Label (T : Timer_Item) return String is
     (if T.Label_Len > 0 then T.Label (1 .. T.Label_Len) else "Timer");

   function Alarm_Label (A : Alarm_Item) return String is
     (if A.Label_Len > 0 then A.Label (1 .. A.Label_Len) else "Alarm");

   function Event_Label (E : Triggered_Event) return String is
     (if E.Label_Len > 0 then E.Label (1 .. E.Label_Len) else "Clock Event");

   function Format_Clipboard_Summary (M : Model_State) return String is
      DT : constant Civil_Time.Date_Time := Local_Date_Time (M.Local_Zone, M.Now_UTC);
   begin
      case M.Active_Tab is
         when Tab_World =>
            if M.Selected_City in 1 .. M.City_Total then
               declare
                  C   : World_City renames M.Cities (M.Selected_City);
                  CDT : constant Civil_Time.Date_Time := Local_Date_Time (C.Zone, M.Now_UTC);
                  Off : constant Integer_32 := Zone_Offset_Seconds (C.Zone, M.Now_UTC);
               begin
                  return City_Label (C) & ": " & Format_Time (CDT, M.Use_24h) & " (" &
                    Format_Date_Full (CDT) & ", " & Format_UTC_Offset (Off) & ")";
               end;
            end if;
         when Tab_Timers =>
            if M.Selected_Timer in 1 .. M.Timer_Total then
               declare
                  T : Timer_Item renames M.Timers (M.Selected_Timer);
               begin
                  return Timer_Label (T) & ": " & Format_Duration_Ms (T.Remaining_Ms) &
                    " / " & Format_Duration_Ms (T.Duration_Ms) & " [" & Timer_State_Label (T.State) & "]";
               end;
            end if;
         when Tab_Stopwatch =>
            return "Stopwatch: " & Format_Stopwatch_Us (M.Stopwatch.Elapsed_Us) &
              " (" & Format_Unsigned (Unsigned_64 (M.Stopwatch.Lap_Total)) & " laps)";
         when Tab_Alarms =>
            if M.Selected_Alarm in 1 .. M.Alarm_Total then
               declare
                  A : Alarm_Item renames M.Alarms (M.Selected_Alarm);
               begin
                  return Alarm_Label (A) & ": " & Format_Hour_Min (A.Hour, A.Minute, M.Use_24h) &
                    " (" & Repeat_Label (A.Repeat) & ")";
               end;
            end if;
      end case;
      return Format_Time (DT, M.Use_24h) & " " & Format_Date_Full (DT);
   end Format_Clipboard_Summary;

end Clock_Model;
