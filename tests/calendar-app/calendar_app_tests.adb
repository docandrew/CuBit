------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted regression tests for CuBit.UI.Calendar_Grids + Calendar (APP-010.4):
--  civil date math, recurrence expansion, RFC 5545 .ics round-trip, live
--  weather.app + notes.app CCL wire ingestion, CCL RPC, frame latency, and
--  real CuBit.UI Alloy PNG screenshots (Month, Week, Agenda).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar;
with Ada.Direct_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Location;
with CuBit.UI;
with CuBit.UI.Calendar_Grids;
with CuBit.UI.Controls;
with CuBit.UI.State;
with Calendar_CCL;
with Calendar_Model;
with Calendar_View;

procedure Calendar_App_Tests is
   package CG renames CuBit.UI.Calendar_Grids;
   package M  renames Calendar_Model;
   package V  renames Calendar_View;
   use Ada.Text_IO;
   use type CG.Calendar_Date, M.View_Mode, M.Weather_Icon_Kind, M.Holiday_Region;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; Cond : Boolean) is
   begin
      if Cond then
         Passed := Passed + 1;
         Put_Line ("  [PASS] " & Name);
      else
         Failed := Failed + 1;
         Put_Line ("  [FAIL] " & Name);
      end if;
   end Check;

   function Contains (Haystack, Needle : String) return Boolean is
   begin
      return Ada.Strings.Fixed.Index (Haystack, Needle) > 0;
   end Contains;

   W : constant Positive := 1160;
   H : constant Positive := 720;
   type Pixel_Array is array (0 .. W * H - 1) of aliased Unsigned_32;
   FB : aliased Pixel_Array := [others => 0];

   function Make_Canvas return CuBit.UI.Canvas is
     ((addr => FB (0)'Address,
       width => W, height => H, pitch => W * 4,
       clipEnabled => False, clip => (0, 0, W, H),
       others => <>));

   procedure Write_PPM (Path : String) is
      package Byte_IO is new Ada.Direct_IO (Unsigned_8);
      F : Byte_IO.File_Type;
      Header : constant String := "P6" & ASCII.LF & "1160 720" & ASCII.LF & "255" & ASCII.LF;
   begin
      Byte_IO.Create (F, Byte_IO.Out_File, Path);
      for Ch of Header loop
         Byte_IO.Write (F, Unsigned_8 (Character'Pos (Ch)));
      end loop;
      for Pix of FB loop
         Byte_IO.Write (F, Unsigned_8 (Shift_Right (Pix, 16) and 16#FF#));
         Byte_IO.Write (F, Unsigned_8 (Shift_Right (Pix, 8) and 16#FF#));
         Byte_IO.Write (F, Unsigned_8 (Pix and 16#FF#));
      end loop;
      Byte_IO.Close (F);
   end Write_PPM;

   procedure Render_Once
     (View  : in out V.View_State;
      UI_St : in out CuBit.UI.State.UI_State;
      Map   : in out CuBit.UI.Controls.Control_Map)
   is
      C      : constant CuBit.UI.Canvas := Make_Canvas;
      Bounds : constant CuBit.UI.Rect := (0, 0, W, H);
      Act    : V.Host_Action;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Map);
      V.Render (View, C, UI_St, Map, Bounds, Bounds, CuBit.UI.CuBit_Alloy, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      pragma Unreferenced (Act);
   end Render_Once;

   S     : M.Calendar_State;
   View  : V.View_State;
   UI_St : CuBit.UI.State.UI_State;
   Map   : CuBit.UI.Controls.Control_Map;
begin
   Put_Line ("=== Calendar (calendar.app, APP-010.4) & CuBit.UI.Calendar_Grids Tests ===");

   --  1. CuBit.UI.Calendar_Grids civil date math & navigation
   Check ("Leap year detection (2024 leap, 2026 non-leap, 2000 leap, 2100 non-leap)",
          CG.Is_Leap_Year (2024) and then not CG.Is_Leap_Year (2026)
          and then CG.Is_Leap_Year (2000) and then not CG.Is_Leap_Year (2100));
   Check ("Weekday_Of 2026-12-16 is Wednesday (3) and 2026-12-01 is Tuesday (2)",
          CG.Weekday_Of ((2026, 12, 16)) = 3 and then CG.Weekday_Of ((2026, 12, 1)) = 2);
   Check ("Add_Days crosses year boundary cleanly",
          CG.Add_Days ((2026, 12, 30), 5) = (2027, 1, 4)
          and then CG.Add_Days ((2027, 1, 2), -4) = (2026, 12, 29));
   declare
      D  : CG.Calendar_Date;
      Ok : Boolean;
   begin
      CG.Parse_ISO ("2026-12-16", D, Ok);
      Check ("ISO date round-trip", Ok and then CG.Format_ISO (D) = "2026-12-16");
   end;

   --  2. CuBit.UI.Calendar_Grids compact date-picker & hit-test
   declare
      L   : CG.Grid_Layout;
      Hit : CG.Calendar_Date;
      Vld : Boolean;
      Sel : CG.Calendar_Date := (2026, 12, 16);
      Chg : Boolean;
   begin
      CG.Draw_Compact (Make_Canvas, Map, 99, (20, 20, 240, 200), CuBit.UI.CuBit_Alloy,
                       2026, 12, (2026, 12, 16), Sel, False, Sel, True, L);
      CG.Hit_Test (L, L.Grid_Rect.x + L.Cell_W * 3 + 5, L.Grid_Rect.y + L.Cell_H * 2 + 5, Hit, Vld);
      Check ("Calendar_Grids compact draw & Hit_Test -> 2026-12-16",
             L.Rows = 5 and then Vld and then Hit = (2026, 12, 16));
      CG.Handle_Key (Sel, CuBit.Keys."+" (CuBit.Keys.Down), Chg);
      Check ("Calendar_Grids Handle_Key Down -> +7 days (2026-12-23)",
             Chg and then Sel = (2026, 12, 23));
   end;

   --  3. Clean default (Home Locale holidays) — traveling does NOT overwrite holidays!
   M.Init_Default (S, Seed_Examples => False);
   declare
      Matches : M.Slot_List;
      Cnt     : Natural;
      Loc     : CuBit.Location.Location_Record;
      OK, Chg : Boolean := False;
   begin
      M.Events_For_Date (S, (2026, 11, 26), Matches, Cnt);
      Check ("Clean default populates Home Locale (US) holidays (Thanksgiving 2026-11-26, 0 fake events)",
             S.Event_Count = 11 and then S.Forecast_Count = 0 and then S.Todo_Count = 0
             and then Cnt = 1 and then S.Events (Matches (1)).Title (1 .. 16) = "Thanksgiving Day");
      --  Traveling to Tokyo updates travel city/weather ONLY — US holidays remain intact!
      CuBit.Location.Resolve_Query ("Tokyo", Loc, OK);
      M.Apply_System_Location (S, Loc, Chg);
      M.Events_For_Date (S, (2026, 11, 26), Matches, Cnt);
      Check ("Traveling to Tokyo updates weather header without overwriting Home Locale holidays",
             OK and then Chg and then S.ICAO = "RJTT"
             and then S.Holidays_Region = M.Region_US and then Cnt = 1);
      --  Changing Home Locale (system.locale) to en-GB switches holidays to UK Bank Holidays
      M.Apply_Home_Locale (S, "en-GB", Chg);
      M.Events_For_Date (S, (2026, 12, 26), Matches, Cnt);
      Check ("Changing Home Locale to en-GB loads UK Bank Holidays (Boxing Day Dec 26)",
             Chg and then S.Holidays_Region = M.Region_UK
             and then Cnt = 1 and then S.Events (Matches (1)).Title (1 .. 10) = "Boxing Day");
      --  Explicit Holiday dropdown override (Japan, then Off, then Auto)
      M.Set_Holiday_Pref (S, M.Pref_JP, Chg);
      M.Events_For_Date (S, (2026, 5, 5), Matches, Cnt);
      Check ("Holiday dropdown override -> Japan loads Japan public holidays (Children's Day May 5)",
             Chg and then S.Holidays_Region = M.Region_JP
             and then Cnt = 1 and then S.Events (Matches (1)).Title (1 .. 14) = "Children's Day");
      M.Set_Holiday_Pref (S, M.Pref_None, Chg);
      Check ("Holiday dropdown override -> Off hides all holidays cleanly (0 events)",
             Chg and then S.Holidays_Region = M.Region_None and then S.Event_Count = 0);
      M.Set_Holiday_Pref (S, M.Pref_Auto, Chg);
      Check ("Holiday dropdown -> Auto restores Home Locale (UK) holidays",
             Chg and then S.Holidays_Region = M.Region_UK and then S.Event_Count = 6);
   end;

   --  3b. Calendar_Model recurrence & live IPC feeds (weather.app + notes.app)
   M.Init_Default (S, Seed_Examples => True);
   Check ("Test seed loads holidays + events, weather forecast, and Note To-Dos",
          S.Event_Count = 19 and then S.Forecast_Count = 7 and then S.Todo_Count = 5
          and then S.Weather_Synced and then S.Notes_Synced);

   declare
      Matches : M.Slot_List;
      Cnt     : Natural;
   begin
      --  Kernel Sync starts Thu Dec 17 with Recur_Weekly -> occurs on Thu Dec 24!
      M.Events_For_Date (S, (2026, 12, 24), Matches, Cnt);
      Check ("Weekly recurrence expands Kernel Sync onto Thu Dec 24",
             Cnt = 1 and then S.Events (Matches (1)).Title (1 .. 11) = "Kernel Sync");
      --  Navigating to 2027 automatically populates 2027 Christmas Day!
      M.Select_Date (S, (2027, 12, 25));
      M.Events_For_Date (S, (2027, 12, 25), Matches, Cnt);
      Check ("Navigating to 2027 auto-populates 2027 holidays (Christmas Day)", Cnt = 1);
      M.Select_Date (S, (2026, 12, 16));
   end;

   --  4. Live wire-format weather.app ingestion
   declare
      Got : Natural;
      LF  : constant Character := ASCII.LF;
   begin
      M.Ingest_Weather_Forecast
        (S,
         "WEATHER_CITY|Seattle, WA|KSEA|MVFR|metric|78|61|Rain Showers" & LF
         & "DAY|2026-12-16|61|Rain Showers|56|89|75|210|195" & LF
         & "DAY|2026-12-17|95|Thunderstorm|50|83|85|241|200" & LF,
         Got);
      Check ("Ingest_Weather_Forecast parses weather.app outlet wire format",
             Got = 2 and then S.City_Name (1 .. S.City_Len) = "Seattle, WA"
             and then S.ICAO = "KSEA" and then S.Use_Metric
             and then S.Forecast (2).Icon = M.WIcon_Storm);
   end;

   --  5. Live wire-format notes.app ingestion (including friendly "today"/"tomorrow")
   declare
      Got : Natural;
      T_Slots : M.Slot_List;
      T_Cnt   : Natural;
   begin
      M.Ingest_Notes_Todos
        (S,
         "(Notes_Todos revision => 9 open => 2 items => ["
         & "(Todo index => 1 note_id => 1 done => false text => ""Pack cables"" due => ""today"" source => ""Travel"") "
         & "(Todo index => 2 note_id => 2 done => false text => ""Submit report"" due => ""tomorrow"" source => ""Work"")"
         & "])",
         Got);
      M.Todos_For_Date (S, (2026, 12, 17), T_Slots, T_Cnt);
      Check ("Ingest_Notes_Todos parses notes.app CCL outlet & resolves 'tomorrow'",
             Got = 2 and then T_Cnt = 1
             and then S.Todos (T_Slots (1)).Text (1 .. 13) = "Submit report");
      M.Toggle_Todo_Slot (S, T_Slots (1));
      Check ("Toggle_Todo_Slot toggles checked state & updates open count",
             S.Todos (T_Slots (1)).Checked and then S.Open_Todos = 1
             and then S.Last_Toggled_Todo_Idx = 2);
   end;

   --  6. RFC 5545 (.ics) Export -> Import round-trip
   declare
      ICS_Buf : String (1 .. 8192);
      ICS_Len : Natural;
      S2      : M.Calendar_State;
      Imp     : Natural;
      Base    : Natural;
   begin
      M.Init_Default (S, Seed_Examples => True);
      M.Export_ICS (S, ICS_Buf, ICS_Len);
      M.Init_Default (S2, Seed_Examples => False);
      Base := S2.Event_Count;
      M.Import_ICS (S2, ICS_Buf (1 .. ICS_Len), Imp);
      Check ("RFC 5545 .ics export -> import round-trips all 19 events",
             ICS_Len > 200 and then Imp = 19 and then S2.Event_Count = Base + 19);
   end;

   --  7. CCL RPC operations & Reminders outlet
   declare
      Res : Calendar_CCL.RPC_Result;
      Rem_Buf : String (1 .. 2048);
      Rem_Len : Natural;
   begin
      Calendar_CCL.Dispatch (S, "calendar.today", "", Res);
      Check ("CCL calendar.today returns weather + events + Note To-Dos",
             Res.OK
             and then Contains (Res.Body_Text (1 .. Res.Body_Len), "WEATHER|Denver, CO|")
             and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Design Review")
             and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Review snapshot schedule"));

      Calendar_CCL.Dispatch (S, "calendar.add", "2026-12-23|14:00|15:00|work|Demo Day|HQ", Res);
      Check ("CCL calendar.add creates new event", Res.OK and then Res.Changed and then S.Event_Count = 20);

      Calendar_CCL.Format_Reminders_Outlet (S, Rem_Buf, Rem_Len);
      Check ("com.cubit-os.calendar.reminders outlet emits event & todo reminders",
             Rem_Len > 80
             and then Contains (Rem_Buf (1 .. Rem_Len), "REMINDER|event|2026-12-16|")
             and then Contains (Rem_Buf (1 .. Rem_Len), "REMINDER|todo|2026-12-16|"));
   end;

   --  7b. Unified system.location sync into Calendar weather header
   declare
      Loc : CuBit.Location.Location_Record;
      OK, Chg : Boolean := False;
   begin
      CuBit.Location.Resolve_Query ("98101", Loc, OK);
      M.Apply_System_Location (S, Loc, Chg);
      Check ("Calendar Apply_System_Location syncs ZIP 98101 -> Seattle, WA / KSEA",
             OK and then Chg
             and then S.City_Name (1 .. S.City_Len) = "Seattle, WA"
             and then S.ICAO = "KSEA");
   end;

   --  8. Real CuBit.UI Alloy rendering + latency benchmark + clean default screenshots
   V.Initialize (View, Seed_Examples => False);

   --  Screenshot 1: Month view (warm up CVIF icon cache, then benchmark)
   Render_Once (View, UI_St, Map);
   declare
      use Ada.Calendar;
      T0 : constant Time := Clock;
      N_Frames : constant := 20;
      Total_Us : Natural;
      Per_Frame_Us : Natural;
   begin
      for I in 1 .. N_Frames loop
         Render_Once (View, UI_St, Map);
      end loop;
      Total_Us := Natural ((Clock - T0) * 1_000_000.0);
      Per_Frame_Us := Total_Us / N_Frames;
      Put_Line ("  [BENCH] 1100x720 full Alloy Calendar frame render:" & Natural'Image (Per_Frame_Us) & " us");
      Check ("Full 1100x720 Alloy Calendar frame renders under 2000 us", Per_Frame_Us < 2000);
   end;
   Write_PPM ("build/calendar-month.ppm");

   --  Screenshot 2: Week hourly view (with inline 7-day weather & event blocks)
   M.Set_Mode (View.Model, M.Mode_Week);
   Render_Once (View, UI_St, Map);
   Write_PPM ("build/calendar-week.ppm");

   --  Screenshot 3: Agenda chronological table view (events + Note To-Dos + forecasts)
   M.Set_Mode (View.Model, M.Mode_Agenda);
   Render_Once (View, UI_St, Map);
   Write_PPM ("build/calendar-agenda.ppm");

   Put_Line ("=== Summary:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed ===");
   if Failed > 0 then
      raise Program_Error with "Calendar_App_Tests failed";
   end if;
end Calendar_App_Tests;
