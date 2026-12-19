------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, latency benchmark, CCL RPC verification, and real CuBit.UI
--  pixel-buffer screenshot renderer for Clock (clock.app, APP-010.1).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar; use Ada.Calendar;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Clock_CCL;
with Clock_Model;
with Clock_View;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Time_Zones;

procedure Clock_App_Tests is
   use type Ada.Streams.Stream_Element_Offset;
   use type Clock_Model.Tab_Kind, Clock_Model.Timer_State, Clock_Model.Event_Kind;
   use type Clock_View.Host_Action;
   package M renames Clock_Model;
   package V renames Clock_View;
   package Keys renames CuBit.Keys;
   package UI renames CuBit.UI;

   WIDTH  : constant := 980;
   HEIGHT : constant := 640;

   type Pixel_Buffer is array (0 .. WIDTH * HEIGHT - 1) of Unsigned_32;
   type Pixel_Buffer_Access is access Pixel_Buffer;

   Pixels : constant Pixel_Buffer_Access := new Pixel_Buffer'(others => 16#FF00_0000#);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => WIDTH, height => HEIGHT, pitch => WIDTH * 4,
      clipEnabled => False, clip => (others => 0), others => <>);
   Bounds : constant UI.Rect := (x => 0, y => 0, w => WIDTH, h => HEIGHT);
   Colors : constant UI.Theme := UI.CuBit_Alloy;

   type UI_State_Access is access UI.State.UI_State;
   type Control_Map_Access is access UI.Controls.Control_Map;
   type View_Access is access V.View_State;

   UI_St : constant UI_State_Access := new UI.State.UI_State;
   Map   : constant Control_Map_Access := new UI.Controls.Control_Map;
   View  : constant View_Access := new V.View_State;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   procedure Render_Once is
      Act : V.Host_Action;
   begin
      UI.Controls.Clear (Map.all);
      V.Render (View.all, Canvas, UI_St.all, Map.all, Bounds, Bounds, Colors, Act);
      pragma Unreferenced (Act);
   end Render_Once;

   procedure Save_PPM (Path : String) is
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      Header : constant String := "P6" & ASCII.LF & "980 640" & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. WIDTH * 3);
   begin
      Render_Once;
      Create (File, Out_File, Path);
      for Ch of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
      end loop;
      for Y in 0 .. HEIGHT - 1 loop
         for X in 0 .. WIDTH - 1 loop
            declare
               P    : constant Unsigned_32 := Pixels (Y * WIDTH + X);
               Base : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Base + 1) := Ada.Streams.Stream_Element ((Shift_Right (P, 16)) and 16#FF#);
               Row (Base + 2) := Ada.Streams.Stream_Element ((Shift_Right (P, 8)) and 16#FF#);
               Row (Base + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Ada.Streams.Stream_Element_Array'Write (Stream (File), Row);
      end loop;
      Close (File);
   end Save_PPM;

   Denver  : Time_Zones.Time_Zone;
   Found_Z : Boolean := False;
   Fired   : M.Triggered_Event;
   Changed : Boolean := False;
   Act     : V.Host_Action := V.Action_None;
   Reply   : Clock_CCL.RPC_Reply;
   Evt_Buf : String (1 .. 512);
   Evt_Len : Natural := 0;
   Idx_T   : M.Timer_Count;
begin
   --  0. Clean default state (local time only, 0 fake timers/alarms)
   V.Initialize (View.all, Seed_Demo => False);
   Check (View.Model.City_Total = 1 and then View.Model.Timer_Total = 0 and then View.Model.Alarm_Total = 0,
          "clean default starts with only local city and 0 fake timers/alarms");
   Render_Once;

   --  1. Initialize with America/Denver, 2026-12-16 10:14:28 MST (17:14:28 UTC), NTS Verified.
   V.Initialize (View.all, Seed_Demo => True);
   Time_Zones.Find ("America/Denver", Denver, Found_Z);
   Check (Found_Z, "IANA zone America/Denver found");
   M.Initialize
     (View.Model,
      Local_Zone => Denver,
      Now_UTC    => 1_797_441_268,
      Quality    => M.Quality_NTS_Verified,
      Seed_Demo  => True);

   --  Seed active timers matching the approved mockup.
   View.Model.Timers (1).State := M.Timer_Running;
   View.Model.Timers (1).Remaining_Ms := 18 * 60_000 + 42_000;
   View.Model.Timers (3).State := M.Timer_Paused;
   View.Model.Timers (3).Remaining_Ms := 4 * 60_000 + 15_000;
   M.Add_Timer (View.Model, "Stretch Break", 5 * 60_000, Auto_Start => False, Created_Idx => Idx_T);
   View.Model.Timers (Idx_T).Remaining_Ms := 0;
   View.Model.Timers (Idx_T).State := M.Timer_Done;
   View.Model.Selected_Timer := 1;
   View.Model.Alarms (1).Enabled := True;
   View.Model.Alarms (2).Enabled := True;

   Check (M.Zone_Offset_Seconds (Denver, 1_797_441_268) = -7 * 3_600,
          "America/Denver winter offset is UTC-7");
   Check (M.Running_Timer_Count (View.Model) = 1, "1 timer running");
   Check (M.Armed_Alarm_Count (View.Model) = 2, "2 alarms armed");
   Check (M.Timer_Progress_Percent (View.Model.Timers (1)) = 25, "Pomodoro at 25% progress");

   --  2. Render real CuBit.UI PNG screenshots of all 4 tabs!
   View.Model.Active_Tab := M.Tab_Timers;
   Save_PPM ("build/clock-timers.ppm");

   View.Model.Active_Tab := M.Tab_World;
   Save_PPM ("build/clock-world.ppm");

   View.Model.Active_Tab := M.Tab_Stopwatch;
   View.Model.Stopwatch.Running := True;
   View.Model.Stopwatch.Elapsed_Us := 12_340_000;
   M.Stopwatch_Lap (View.Model);
   View.Model.Stopwatch.Elapsed_Us := 22_890_000;
   M.Stopwatch_Lap (View.Model);
   View.Model.Stopwatch.Elapsed_Us := 36_420_000;
   M.Stopwatch_Lap (View.Model);
   View.Model.Stopwatch.Elapsed_Us := 45_180_000;
   Save_PPM ("build/clock-stopwatch.ppm");

   View.Model.Active_Tab := M.Tab_Alarms;
   Save_PPM ("build/clock-alarms.ppm");

   --  3. Interactive keyboard & monotonic tick verification.
   V.Handle_Key (View.all, Keys."+" (Keys.Digit_2), Changed, Act);
   Check (Changed and then View.Model.Active_Tab = M.Tab_Timers, "Key 2 switches to Timers tab");

   M.Add_Timer (View.Model, "Quick 2s", 2_000, Auto_Start => True, Created_Idx => Idx_T);
   M.Tick (View.Model, Now_Mono_Us => 1_000_000, Now_UTC => 1_797_441_268, Fired => Fired);
   Check (Fired.Kind = M.Event_None, "Initial tick establishes monotonic baseline");
   M.Tick (View.Model, Now_Mono_Us => 3_500_000, Now_UTC => 1_797_441_270, Fired => Fired);
   Check (Fired.Kind = M.Event_Timer_Done, "2s timer fires Event_Timer_Done after 2.5s");
   V.Notify_Event (View.all, Fired);
   Check (UI.Message_Dialogs.Is_Open (View.Alert), "Timer completion opens CuBit.UI.Message_Dialogs alert");
   V.Handle_Key (View.all, Keys."+" (Keys.Enter), Changed, Act);
   Check (not UI.Message_Dialogs.Is_Open (View.Alert), "Enter dismisses alert dialog cleanly");

   Clock_CCL.Format_Event_Record (View.Model, Fired, Evt_Buf, Evt_Len);
   Check (Evt_Len > 30, "CCL event outlet record encoded cleanly");
   Ada.Text_IO.Put_Line ("CCL event: " & Evt_Buf (1 .. Evt_Len));

   --  4. Full CCL RPC suite verification.
   Clock_CCL.Execute_Command (View.Model, "clock-app.now", Reply);
   Check (Reply.OK and then Clock_CCL.Reply_String (Reply)'Length > 40, "CCL clock-app.now returns record");

   Clock_CCL.Execute_Command (View.Model, "clock-app.world-add Asia/Singapore Singapore", Reply);
   Check (Reply.OK, "CCL world-add Asia/Singapore succeeds");

   Clock_CCL.Execute_Command (View.Model, "clock-app.timer-add 90 Coffee", Reply);
   Check (Reply.OK, "CCL timer-add 90 Coffee succeeds");

   Clock_CCL.Execute_Command (View.Model, "clock-app.stopwatch-status", Reply);
   Check (Reply.OK, "CCL stopwatch-status succeeds");

   Clock_CCL.Execute_Command (View.Model, "clock-app.alarm-add 06:45 Gym", Reply);
   Check (Reply.OK, "CCL alarm-add 06:45 Gym succeeds");

   Clock_CCL.Execute_Command (View.Model, "clock-app.format-24h true", Reply);
   Check (Reply.OK and then View.Model.Use_24h, "CCL format-24h switches to 24h");

   --  4b. Layer 1 viewport-matrix & truncation audit (default 960x640 & min 720x480).
   declare
      procedure Audit_Size (AW, AH : Positive; Tag : String; Expect_Zero_Trunc : Boolean) is
         Bnd  : constant UI.Rect := (0, 0, AW, AH);
         C    : constant UI.Canvas :=
           (addr => Pixels.all'Address, width => AW, height => AH, pitch => WIDTH * 4, others => <>);
         Act  : V.Host_Action;
         Cols : Natural;
      begin
         Pixels.all := [others => 0];
         View.Model.Active_Tab := M.Tab_World;
         UI.Reset_Truncation_Audit (Enable => True);
         UI.State.Begin_Frame (UI_St.all);
         UI.Controls.Clear (Map.all);
         V.Render (View.all, C, UI_St.all, Map.all, Bnd, Bnd, UI.CuBit_Alloy, Act);
         UI.State.Finish_Frame (UI_St.all);
         UI.Reset_Truncation_Audit (Enable => False);
         pragma Unreferenced (Act);
         Cols := UI.Test_Audit.Region_Distinct_Colors
           (Pixels.all'Address, WIDTH * 4, AW, AH, (12, 32, AW - 24, 72));
         Ada.Text_IO.Put_Line
           ("  [AUDIT] Clock " & Tag & ": distinct_hero_colors=" & Natural'Image (Cols)
            & " truncations=" & Natural'Image (UI.Truncation_Count)
            & " (" & UI.Test_Audit.Truncation_Summary & ")");
         Check (UI.Test_Audit.Controls_Healthy (Map.all), "Clock " & Tag & " control map healthy");
         Check (Cols >= 8, "Clock " & Tag & " hero banner renders non-blank content");
         if Expect_Zero_Trunc then
            Check (UI.Truncation_Count = 0, "Clock " & Tag & " has zero unexpected text truncation");
         end if;
      end Audit_Size;
   begin
      Audit_Size (960, 640, "default 960x640", Expect_Zero_Trunc => True);
      Audit_Size (720, 480, "min 720x480", Expect_Zero_Trunc => False);
   end;

   --  5. Latency benchmark: 10 full 980x640 Alloy frames.
   declare
      T0, T1 : Time;
   begin
      View.Model.Active_Tab := M.Tab_Timers;
      T0 := Clock;
      for F in 1 .. 10 loop
         Render_Once;
      end loop;
      T1 := Clock;
      declare
         Per_Frame_Us : constant Natural := Natural (Float (T1 - T0) * 1_000_000.0 / 10.0);
      begin
         Ada.Text_IO.Put_Line ("980x640 full Alloy frame render: " & Per_Frame_Us'Image & " us");
         Check (Per_Frame_Us < 16_000, "full software frame render faster than 60 Hz budget");
      end;
   end;

   Ada.Text_IO.Put_Line ("clock-app hosted tests: " & Passed'Image & " passed," & Failed'Image & " failed.");
   if Failed > 0 then
      raise Program_Error with "clock-app hosted test failure";
   end if;
end Clock_App_Tests;
