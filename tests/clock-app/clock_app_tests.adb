------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, HIG Layout_Healthy audits (all 4 tabs, Light/Dark,
--  Default/Narrow, empty & modal states), latency benchmark, CCL RPC
--  verification, and real CuBit.UI pixel-buffer screenshot renderer for
--  Clock (clock.app, APP-010.1).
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
with CuBit.UI.Accessibility;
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

   WIDTH    : constant := 980;
   HEIGHT   : constant := 640;
   NARROW_W : constant := 720;
   NARROW_H : constant := 480;

   type Pixel_Buffer is array (Natural range <>) of Unsigned_32;
   type Pixel_Buffer_Access is access Pixel_Buffer;

   Pixels : constant Pixel_Buffer_Access := new Pixel_Buffer (0 .. WIDTH * HEIGHT - 1);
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
      UI.State.Begin_Frame (UI_St.all);
      V.Render (View.all, Canvas, UI_St.all, Map.all, Bounds, Bounds, Colors, Act);
      UI.State.Finish_Frame (UI_St.all);
      pragma Unreferenced (Act);
   end Render_Once;

   procedure Write_PPM
     (Path : String;
      Buf  : Pixel_Buffer;
      W, H : Positive)
   is
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      W_Img  : constant String := Positive'Image (W);
      H_Img  : constant String := Positive'Image (H);
      Header : constant String :=
        "P6" & ASCII.LF & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
        & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      Create (File, Out_File, Path);
      for Ch of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (Ch))]);
      end loop;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P    : constant Unsigned_32 := Buf (Y * W + X);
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
   end Write_PPM;

   procedure Audit_And_Capture
     (W, H     : Positive;
      Theme    : UI.Theme;
      Label    : String;
      PPM_Path : String := "")
   is
      Buf   : constant Pixel_Buffer_Access := new Pixel_Buffer (0 .. W * H - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => W, height => H, pitch => W * 4,
         clipEnabled => False, clip => (others => 0), others => <>);
      R     : constant UI.Rect := (0, 0, W, H);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      Act   : V.Host_Action;
      Aud   : UI.Test_Audit.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      V.Render (View.all, C, A_UI, A_Map, R, R, Theme, Act);
      UI.State.Finish_Frame (A_UI);
      UI.Reset_Truncation_Audit (Enable => False);
      pragma Unreferenced (Act);
      Aud := UI.Test_Audit.Audit_Layout (View.Layout, A_Map, Tree);
      Check
        (UI.Test_Audit.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Buf.all, W, H);
      end if;
   end Audit_And_Capture;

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
   Pixels.all := [others => 16#FF00_0000#];

   --  0. Clean default state (local time only, 0 fake timers/alarms) + icons loaded.
   V.Initialize (View.all, Seed_Demo => False);
   Check (V.All_Icons_Loaded (View.all), "all cached CuBit Isometric CVIF icons loaded");
   Check (View.Model.City_Total = 1 and then View.Model.Timer_Total = 0 and then View.Model.Alarm_Total = 0,
          "clean default starts with only local city and 0 fake timers/alarms");
   View.Model.Active_Tab := M.Tab_Timers;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Empty Timers Light 980x640");
   View.Model.Active_Tab := M.Tab_Alarms;
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Empty Alarms Dark 720x480");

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

   --  Seed active timers matching realistic usage.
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

   --  2. Full HIG Layout_Healthy matrix (all 4 tabs x Default/Narrow x Light/Dark) + screenshots.
   View.Model.Active_Tab := M.Tab_Timers;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "Timers Light 980x640",  "build/clock-timers.ppm");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy_Dark, "Timers Dark 980x640",   "build/clock-timers-dark.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Timers Light 720x480", "build/clock-timers-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Timers Dark 720x480");

   View.Model.Active_Tab := M.Tab_World;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "World Light 980x640",   "build/clock-world.ppm");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy_Dark, "World Dark 980x640");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "World Light 720x480");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "World Dark 720x480");

   View.Model.Active_Tab := M.Tab_Stopwatch;
   View.Model.Stopwatch.Running := True;
   View.Model.Stopwatch.Elapsed_Us := 12_340_000;
   M.Stopwatch_Lap (View.Model);
   View.Model.Stopwatch.Elapsed_Us := 22_890_000;
   M.Stopwatch_Lap (View.Model);
   View.Model.Stopwatch.Elapsed_Us := 36_420_000;
   M.Stopwatch_Lap (View.Model);
   View.Model.Stopwatch.Elapsed_Us := 45_180_000;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "Stopwatch Light 980x640", "build/clock-stopwatch.ppm");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy_Dark, "Stopwatch Dark 980x640");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Stopwatch Light 720x480");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Stopwatch Dark 720x480");

   View.Model.Active_Tab := M.Tab_Alarms;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "Alarms Light 980x640", "build/clock-alarms.ppm");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy_Dark, "Alarms Dark 980x640");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Alarms Light 720x480");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Alarms Dark 720x480");

   --  Also verify exception badge rendering (Unsynced wall clock + Paused timer).
   View.Model.Active_Tab := M.Tab_Timers;
   View.Model.Selected_Timer := 3;
   View.Model.Quality := M.Quality_Unknown;
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Exception Badges Light 980x640");
   View.Model.Quality := M.Quality_NTS_Verified;
   View.Model.Selected_Timer := 1;

   --  3. Interactive keyboard & monotonic tick verification + open modal audit.
   V.Handle_Key (View.all, Keys."+" (Keys.Digit_2), Changed, Act);
   Check (Changed and then View.Model.Active_Tab = M.Tab_Timers, "Key 2 switches to Timers tab");

   M.Add_Timer (View.Model, "Quick 2s", 2_000, Auto_Start => True, Created_Idx => Idx_T);
   M.Tick (View.Model, Now_Mono_Us => 1_000_000, Now_UTC => 1_797_441_268, Fired => Fired);
   Check (Fired.Kind = M.Event_None, "Initial tick establishes monotonic baseline");
   M.Tick (View.Model, Now_Mono_Us => 3_500_000, Now_UTC => 1_797_441_270, Fired => Fired);
   Check (Fired.Kind = M.Event_Timer_Done, "2s timer fires Event_Timer_Done after 2.5s");
   V.Notify_Event (View.all, Fired);
   Check (UI.Message_Dialogs.Is_Open (View.Alert), "Timer completion opens CuBit.UI.Message_Dialogs alert");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Alert Modal Light 980x640");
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
