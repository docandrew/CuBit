------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted regression tests for CuBit.UI.Calendar_Grids + Calendar (APP-010.4):
--  civil date math, recurrence expansion, RFC 5545 .ics round-trip, live
--  weather.app + notes.app CCL wire ingestion, CCL RPC, HIG Layout_Healthy
--  audits across Light/Dark and default/narrow sizes + modal, frame latency,
--  and real CuBit.UI Alloy PNG screenshots.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar;
with Ada.Streams.Stream_IO;
with Ada.Strings.Fixed;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Location;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Calendar_Grids;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Calendar_CCL;
with Calendar_Model;
with Calendar_View;

procedure Calendar_App_Tests is
   package CG renames CuBit.UI.Calendar_Grids;
   package M  renames Calendar_Model;
   package V  renames Calendar_View;
   package UI renames CuBit.UI;
   package TA renames CuBit.UI.Test_Audit;
   use Ada.Text_IO;
   use type Ada.Streams.Stream_Element_Offset, CG.Calendar_Date, M.View_Mode,
            M.Weather_Icon_Kind, M.Holiday_Region;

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

   W        : constant Positive := 1160;
   H        : constant Positive := 720;
   NARROW_W : constant Positive := 740;
   NARROW_H : constant Positive := 480;

   type Pixel_Array is array (Natural range <>) of aliased Unsigned_32;
   type Pixel_Array_Access is access Pixel_Array;

   FB : aliased Pixel_Array (0 .. W * H - 1) := [others => 0];

   function Make_Canvas return UI.Canvas is
     ((addr => FB (0)'Address,
       width => W, height => H, pitch => W * 4,
       clipEnabled => False, clip => (0, 0, W, H),
       others => <>));

   procedure Write_PPM (Path : String; Buf : Pixel_Array; Img_W, Img_H : Positive) is
      package SIO renames Ada.Streams.Stream_IO;
      F      : SIO.File_Type;
      W_Img  : constant String := Positive'Image (Img_W);
      H_Img  : constant String := Positive'Image (Img_H);
      Header : constant String :=
        "P6" & ASCII.LF
        & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
        & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF
        & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Img_W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      for Ch of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (SIO.Stream (F), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
      end loop;
      for Y in 0 .. Img_H - 1 loop
         for X in 0 .. Img_W - 1 loop
            declare
               Pix  : constant Unsigned_32 := Buf (Y * Img_W + X);
               Base : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Base + 1) := Ada.Streams.Stream_Element (Shift_Right (Pix, 16) and 16#FF#);
               Row (Base + 2) := Ada.Streams.Stream_Element (Shift_Right (Pix, 8) and 16#FF#);
               Row (Base + 3) := Ada.Streams.Stream_Element (Pix and 16#FF#);
            end;
         end loop;
         Ada.Streams.Stream_Element_Array'Write (SIO.Stream (F), Row);
      end loop;
      SIO.Close (F);
   end Write_PPM;

   procedure Render_Once
     (View  : aliased in out V.View_State;
      UI_St : in out UI.State.UI_State;
      Map   : in out UI.Controls.Control_Map)
   is
      C      : constant UI.Canvas := Make_Canvas;
      Bounds : constant UI.Rect := (0, 0, W, H);
      Act    : V.Host_Action;
   begin
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      V.Render (View, C, UI_St, Map, Bounds, Bounds, UI.CuBit_Alloy, Act);
      UI.State.Finish_Frame (UI_St);
      pragma Unreferenced (Act);
   end Render_Once;

   procedure Audit_And_Capture
     (View      : aliased in out V.View_State;
      Img_W     : Positive;
      Img_H     : Positive;
      Theme     : UI.Theme;
      Label     : String;
      PPM_Path  : String := "";
      Use_Modal : Boolean := False)
   is
      Buf   : constant Pixel_Array_Access := new Pixel_Array (0 .. Img_W * Img_H - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all (0)'Address, width => Img_W, height => Img_H, pitch => Img_W * 4,
         clipEnabled => False, clip => (0, 0, Img_W, Img_H), others => <>);
      R     : constant UI.Rect := (0, 0, Img_W, Img_H);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      Act   : V.Host_Action;
      Aud   : TA.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      View.Split_Sized := False;
      View.Inspector_Scroll := 0;
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      V.Render (View, C, A_UI, A_Map, R, R, Theme, Act);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (Act);
      if Use_Modal then
         Aud := TA.Audit_Layout (View.Modal_Tree, A_Map, Tree);
      else
         Aud := TA.Audit_Layout (View.Layout, A_Map, Tree);
      end if;
      declare
         Summary : constant String := TA.Layout_Audit_Summary (Aud);
      begin
         UI.Reset_Truncation_Audit (Enable => False);
         Check ("Layout_Healthy " & Label & " (" & Summary & ")", TA.Healthy (Aud));
      end;
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Buf.all, Img_W, Img_H);
      end if;
   end Audit_And_Capture;

   S      : M.Calendar_State;
   View   : aliased V.View_State;
   Seeded : aliased V.View_State;
   UI_St  : UI.State.UI_State;
   Map    : UI.Controls.Control_Map;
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
      CG.Draw_Compact (Make_Canvas, Map, 99, (20, 20, 240, 200), UI.CuBit_Alloy,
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
      CuBit.Location.Resolve_Query ("Tokyo", Loc, OK);
      M.Apply_System_Location (S, Loc, Chg);
      M.Events_For_Date (S, (2026, 11, 26), Matches, Cnt);
      Check ("Traveling to Tokyo updates weather header without overwriting Home Locale holidays",
             OK and then Chg and then S.ICAO = "RJTT"
             and then S.Holidays_Region = M.Region_US and then Cnt = 1);
      M.Apply_Home_Locale (S, "en-GB", Chg);
      M.Events_For_Date (S, (2026, 12, 26), Matches, Cnt);
      Check ("Changing Home Locale to en-GB loads UK Bank Holidays (Boxing Day Dec 26)",
             Chg and then S.Holidays_Region = M.Region_UK
             and then Cnt = 1 and then S.Events (Matches (1)).Title (1 .. 10) = "Boxing Day");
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
      M.Events_For_Date (S, (2026, 12, 24), Matches, Cnt);
      Check ("Weekly recurrence expands Kernel Sync onto Thu Dec 24",
             Cnt = 1 and then S.Events (Matches (1)).Title (1 .. 11) = "Kernel Sync");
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
      Got     : Natural;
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
      Res     : Calendar_CCL.RPC_Result;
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
      Loc     : CuBit.Location.Location_Record;
      OK, Chg : Boolean := False;
   begin
      CuBit.Location.Resolve_Query ("98101", Loc, OK);
      M.Apply_System_Location (S, Loc, Chg);
      Check ("Calendar Apply_System_Location syncs ZIP 98101 -> Seattle, WA / KSEA",
             OK and then Chg
             and then S.City_Name (1 .. S.City_Len) = "Seattle, WA"
             and then S.ICAO = "KSEA");
   end;

   --  8. Cached CuBit Isometric icons + HIG Layout_Healthy audits + screenshots
   V.Initialize (View, Seed_Examples => False);
   Check ("All cached CuBit Isometric CVIF icons loaded once in Initialize",
          V.All_Icons_Loaded (View));

   --  8a. Clean Default: Month / Week / Agenda across Default (1160x720) & Narrow (740x480), Light & Dark
   Audit_And_Capture (View, W, H, UI.CuBit_Alloy,      "Month Light 1160x720 default", "build/calendar-month.ppm");
   Audit_And_Capture (View, W, H, UI.CuBit_Alloy_Dark, "Month Dark 1160x720 default",  "build/calendar-after-dark.ppm");
   Audit_And_Capture (View, NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Month Light 740x480 narrow", "build/calendar-after-narrow.ppm");
   Audit_And_Capture (View, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Month Dark 740x480 narrow");

   M.Set_Mode (View.Model, M.Mode_Week);
   Audit_And_Capture (View, W, H, UI.CuBit_Alloy,      "Week Light 1160x720", "build/calendar-week.ppm");
   Audit_And_Capture (View, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Week Dark 740x480 narrow");

   M.Set_Mode (View.Model, M.Mode_Agenda);
   Audit_And_Capture (View, W, H, UI.CuBit_Alloy,      "Agenda Light 1160x720", "build/calendar-agenda.ppm");
   Audit_And_Capture (View, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Agenda Dark 740x480 narrow");
   M.Set_Mode (View.Model, M.Mode_Month);

   --  8b. Add Event Modal (Begin_Modal + Precision Form) in Light default & Dark narrow
   View.Add_Modal := True;
   Audit_And_Capture (View, W, H, UI.CuBit_Alloy, "Add Event Modal Light 1160x720",
                      "build/calendar-modal.ppm", Use_Modal => True);
   Audit_And_Capture (View, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Add Event Modal Dark 740x480",
                      Use_Modal => True);
   View.Add_Modal := False;

   --  8c. Contextual Help Dialog open
   UI.Message_Dialogs.Open
     (View.Help_Dialog, UI.Message_Dialogs.Alert,
      "Calendar & Local .ics Storage",
      "Events save in standard RFC 5545 (.ics) format at @home/Calendar/events.ics.");
   UI.Message_Dialogs.Layout (View.Help_Dialog, (0, 0, W, H));
   Audit_And_Capture (View, W, H, UI.CuBit_Alloy, "Help Dialog Light 1160x720");
   UI.Message_Dialogs.Close (View.Help_Dialog);

   --  8d. Populated Seeded Calendar (Forecast + Events + Selected Event Form + Note To-Dos)
   V.Initialize (Seeded, Seed_Examples => True);
   Seeded.Model.Selected_Ev_Id := Seeded.Model.Events (13).Id; -- Design Review on Dec 16
   Audit_And_Capture (Seeded, W, H, UI.CuBit_Alloy,      "Seeded Month Light 1160x720", "build/calendar-seeded.ppm");
   Audit_And_Capture (Seeded, W, H, UI.CuBit_Alloy_Dark, "Seeded Month Dark 1160x720");
   Audit_And_Capture (Seeded, NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Seeded Month Light 740x480 narrow");
   Audit_And_Capture (Seeded, NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Seeded Month Dark 740x480 narrow");

   --  9. Render latency benchmark (20 full Alloy frames at 1160x720)
   Render_Once (View, UI_St, Map);
   declare
      use Ada.Calendar;
      T0           : constant Time := Clock;
      N_Frames     : constant := 20;
      Total_Us     : Natural;
      Per_Frame_Us : Natural;
   begin
      for I in 1 .. N_Frames loop
         Render_Once (View, UI_St, Map);
      end loop;
      Total_Us := Natural ((Clock - T0) * 1_000_000.0);
      Per_Frame_Us := Total_Us / N_Frames;
      Put_Line ("  [BENCH] 1160x720 full Alloy Calendar frame render:" & Natural'Image (Per_Frame_Us) & " us");
      Check ("Full 1160x720 Alloy Calendar frame renders under 2000 us", Per_Frame_Us < 2000);
   end;

   Put_Line ("=== Summary:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed ===");
   if Failed > 0 then
      raise Program_Error with "Calendar_App_Tests failed";
   end if;
end Calendar_App_Tests;
