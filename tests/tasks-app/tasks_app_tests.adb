------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, HIG Layout_Healthy audits (Light/Dark, Default/Narrow),
--  latency checks, CCL RPC verification, and real CuBit.UI pixel-buffer
--  screenshot renderer for Task Manager (tasks.app, APP-001.11).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar; use Ada.Calendar;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Tasks_CCL;
with Tasks_Model;
with Tasks_View;

procedure Tasks_App_Tests is
   use type Ada.Streams.Stream_Element_Offset;
   use type Tasks_Model.Column_Kind, Tasks_Model.Column_Preset;
   use type Tasks_View.Host_Action, Tasks_View.Zone_Caption_Ptr, Tasks_CCL.Authority_Action;
   package M renames Tasks_Model;
   package V renames Tasks_View;
   package Keys renames CuBit.Keys;
   package UI renames CuBit.UI;

   WIDTH        : constant := 1_160;
   HEIGHT       : constant := 720;
   NARROW_W     : constant := 860;
   NARROW_H     : constant := 560;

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

   procedure Seed_Realistic_Snapshot (S : in out M.Model_State) is
      procedure Add
        (Pid, Launcher, Domain : Unsigned_64;
         Name, Identity        : String;
         State                 : M.Process_State;
         Class                 : M.Sched_Kind;
         Core                  : Unsigned_8;
         Frames                : Unsigned_32;
         Uptime_Sec            : Unsigned_64;
         Has_Lat               : Boolean := False;
         Lat_Us                : Unsigned_64 := 0)
      is
         P : M.Process_Info;
      begin
         P.Pid := Pid;
         P.Launcher_Pid := Launcher;
         P.Domain_Word := Domain;
         P.State := State;
         P.Sched_Class := Class;
         P.CPU_Core := Core;
         P.Frames := Frames;
         P.Started_Ms := S.Summary.Now_Ms - Uptime_Sec * 1_000;
         P.Latency_Known := Has_Lat;
         P.Latency_Us := Lat_Us;
         M.Set_Name (P, Name);
         M.Set_Identity (P, Identity);
         if Name = "text.app" then
            M.Add_Metric_Series (P, "text.input_to_render_us", 118, True, 118);
            M.Add_Metric_Series (P, "text.render_us", 94, True, 94);
         elsif Name = "desktop.svc" then
            M.Add_Metric_Series (P, "desktop.frame_us", 340, True, 340);
            M.Add_Metric_Series (P, "desktop.input_us", 62, True, 62);
         elsif Name = "intel-gpu.svc" then
            M.Add_Metric_Series (P, "intel-gpu.flip.lag_us", 88, True, 88);
         end if;
         M.Add_Process (S, P);
      end Add;
   begin
      M.Clear_Zones (S);
      M.Register_Zone (S, 1, "Home", Is_System => False, Frozen => False);
      M.Register_Zone (S, 2, "Work", Is_System => False, Frozen => False);
      M.Register_Zone (S, 3, "Vault", Is_System => False, Frozen => False);
      M.Register_Zone (S, 4, "Sandbox", Is_System => False, Frozen => False);

      S.Summary.Now_Ms := 10_000_000;
      S.Summary.Sample_Us := 142;
      S.Summary.RAM_Total_MiB := 4_096;
      S.Summary.CPU_Busy_Percent := 18;
      S.Summary.Core_Count := 8;
      S.Summary.Core_Load (1 .. 8) := [24, 15, 38, 9, 12, 6, 28, 11];
      S.Summary.Power_Known := True;
      S.Summary.Power_Mw := 11_400;
      S.Summary.On_AC := False;
      S.Summary.Battery_Known := True;
      S.Summary.Battery_Permille := 840;

      M.Clear_Processes (S);
      Add (51, 7, 4, "ladybird", "com.cubit-os.ladybird", M.State_Waiting, M.Sched_Normal, 1, 47_155, 2_299, True, 1_420);
      Add (7, 4, 0, "desktop.svc", "com.cubit-os.desktop", M.State_Running, M.Sched_Realtime, 0, 17_510, 9_672, True, 340);
      Add (42, 7, 1, "text.app", "com.cubit-os.text", M.State_Running, M.Sched_Normal, 2, 6_298, 4_448, True, 118);
      Add (39, 7, 1, "files.app", "com.cubit-os.files", M.State_Waiting, M.Sched_Normal, 3, 3_789, 4_544, True, 95);
      Add (14, 4, 0, "intel-gpu.svc", "com.cubit-os.intel-gpu", M.State_Running, M.Sched_Realtime, 1, 5_632, 9_670, True, 88);
      Add (9, 4, 0, "netstack.svc", "com.cubit-os.netstack", M.State_Running, M.Sched_Normal, 2, 3_072, 9_671, True, 64);
      Add (46, 7, 2, "ccl-console", "com.cubit-os.ccl-console", M.State_Waiting, M.Sched_Normal, 3, 2_458, 3_123, True, 52);
      Add (15, 4, 0, "mixer.svc", "com.cubit-os.mixer", M.State_Running, M.Sched_Realtime, 1, 2_150, 9_668, True, 44);
      Add (12, 4, 3, "secrets.svc", "com.cubit-os.secrets", M.State_Sleeping, M.Sched_Normal, 0, 1_587, 9_669, False, 0);
      Add (4, 1, 0, "procmgr.svc", "com.cubit-os.procmgr", M.State_Waiting, M.Sched_Normal, 0, 1_305, 9_674, True, 31);
      Add (11, 4, 0, "filesystem.svc", "com.cubit-os.filesystem", M.State_Waiting, M.Sched_Normal, 0, 2_816, 9_673, True, 185);
      Add (18, 4, 0, "metricsvc.svc", "com.cubit-os.metricsvc", M.State_Waiting, M.Sched_Normal, 2, 1_920, 9_668, True, 29);
      Add (22, 4, 0, "power.svc", "com.cubit-os.power", M.State_Sleeping, M.Sched_Normal, 0, 768, 9_667, False, 0);
      Add (58, 7, 1, "tasks.app", "com.cubit-os.tasks", M.State_Running, M.Sched_Normal, 3, 1_440, 145, True, 142);
      Add (60, 7, 2, "cussh.app", "com.cubit-os.cussh", M.State_Waiting, M.Sched_Normal, 1, 1_980, 1_240, True, 76);

      M.Rebuild_View (S);
      M.Select_By_Pid (S, 42); -- Select text.app
   end Seed_Realistic_Snapshot;

   procedure Render_Once is
      Req : V.Action_Request;
   begin
      UI.State.Begin_Frame (UI_St.all);
      V.Render (View.all, Canvas, UI_St.all, Map.all, Bounds, Bounds, Colors, Req);
      UI.State.Finish_Frame (UI_St.all);
      pragma Unreferenced (Req);
   end Render_Once;

   procedure Write_PPM
     (Path   : String;
      Buf    : Pixel_Buffer;
      W, H   : Positive)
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

   procedure Save_PPM (Path : String) is
   begin
      Render_Once;
      Write_PPM (Path, Pixels.all, WIDTH, HEIGHT);
   end Save_PPM;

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
      Req   : V.Action_Request;
      Aud   : UI.Test_Audit.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      V.Render (View.all, C, A_UI, A_Map, R, R, Theme, Req);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (Req);
      Aud := UI.Test_Audit.Audit_Layout (View.Layout, A_Map, Tree);
      Check
        (UI.Test_Audit.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Buf.all, W, H);
      end if;
   end Audit_And_Capture;

   --  Also render crisp 2x HiDPI screenshot (2320x1440) for review!
   procedure Save_PPM_2x (Path : String) is
      Dense    : constant Pixel_Buffer_Access := new Pixel_Buffer (0 .. 4 * WIDTH * HEIGHT - 1);
      D_Canvas : constant UI.Canvas :=
        (addr => Dense.all'Address, width => WIDTH, height => HEIGHT, pitch => 2 * WIDTH * 4,
         densityNumerator => 2, densityDenominator => 1, clipEnabled => False,
         clip => (others => 0), others => <>);
      Req      : V.Action_Request;
   begin
      Dense.all := [others => 16#FF00_0000#];
      UI.State.Begin_Frame (UI_St.all);
      V.Render (View.all, D_Canvas, UI_St.all, Map.all, Bounds, Bounds, Colors, Req);
      UI.State.Finish_Frame (UI_St.all);
      pragma Unreferenced (Req);
      Write_PPM (Path, Dense.all, 2 * WIDTH, 2 * HEIGHT);
   end Save_PPM_2x;

   Changed : Boolean := False;
   Req     : V.Action_Request;
   Reply   : Tasks_CCL.RPC_Reply;
   Snap    : String (1 .. 512);
   Snap_L  : Natural := 0;
begin
   Pixels.all := [others => 16#FF00_0000#];

   --  1. Initialize & seed realistic CuBit snapshot.
   V.Initialize (View.all, Can_Control_Zones => True, Can_Reap_Components => True);
   Check (V.All_Icons_Loaded (View.all), "all cached CuBit Isometric CVIF icons loaded");
   Seed_Realistic_Snapshot (View.Model);

   Check (View.Model.Process_Total = 15, "seeded 15 processes");
   Check (View.Model.Visible_Count = 15, "all 15 processes visible initially");
   Check (View.Model.Summary.Running_Count = 6, "6 running processes counted");
   Check (View.Model.Summary.Active_Zones = 5, "5 active zones counted");
   Check (M.Process_At_Row (View.Model, 1).Pid = 51, "default memory desc puts ladybird first");
   Check (M.Has_Selection (View.Model) and then M.Selected_Process (View.Model).Pid = 42,
          "selected text.app (PID 42) preserved");

   --  2. HIG Layout_Healthy audits & real screenshots across sizes and Light/Dark themes.
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "Light 1160x720 default",  "build/tasks-default.ppm");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy_Dark, "Dark 1160x720 default",   "build/tasks-dark.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Light 860x560 narrow", "build/tasks-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Dark 860x560 narrow");
   Save_PPM_2x ("build/tasks-default-2x.ppm");
   M.Select_By_Pid (View.Model, 14); -- intel-gpu.svc (showcases Stock.Gpu hero + Pause icon)
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy,      "Light 1160x720 gpu svc",  "build/tasks-gpu.ppm");
   M.Select_By_Pid (View.Model, 42); -- Restore text.app for subsequent checks

   --  Audit On-Demand Component + Metrics scroll in narrow window & custom zone name caption.
   declare
      Saved_Proc : constant M.Process_Info := View.Model.Processes (3);
   begin
      View.Model.Processes (3).Is_Component := True;
      View.Model.Processes (3).Comp_Slot := 1;
      View.Model.Processes (3).Comp_State_Code := 3;
      View.Model.Processes (3).Comp_Clients := 2;
      View.Model.Processes (3).Comp_Max_Clients := 8;
      View.Model.Processes (3).Comp_RAM_Ceiling_MB := 64;
      M.Set_Component_Contract (View.Model.Processes (3), "cubit.media.image-decode/v1");
      M.Register_Zone (View.Model, 9, "Finance", Is_System => False, Frozen => False);
      M.Rebuild_View (View.Model);
      M.Select_By_Pid (View.Model, 42);
      Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Light 860x560 component scroll");
      Check (View.Zone_Captions (View.Model.Zone_Total) /= null
             and then View.Zone_Captions (View.Model.Zone_Total).all = "Zone: Finance",
             "custom Trust Zone caption preserves exact name (never Zone: Custom)");
      View.Model.Processes (3) := Saved_Proc;
      Seed_Realistic_Snapshot (View.Model);
   end;

   --  3. Verify keyboard navigation, filtering, pause, refresh, copy, and confirm modal.
   V.Handle_Key (View.all, Keys."+" (Keys.Down), UI_St.all, Changed, Req);
   Check (Changed and then M.Selected_Process (View.Model).Pid /= 42, "Down moves selection");
   V.Handle_Key (View.all, Keys."+" (Keys.Up), UI_St.all, Changed, Req);
   Check (M.Selected_Process (View.Model).Pid = 42, "Up returns to text.app");

   V.Handle_Key (View.all, Keys."+" (Keys.Space), UI_St.all, Changed, Req);
   Check (View.Model.Paused, "Space toggles Pause on");
   V.Handle_Key (View.all, Keys."+" (Keys.Space), UI_St.all, Changed, Req);
   Check (not View.Model.Paused, "Space toggles Pause off");

   V.Handle_Key (View.all, Keys."+" (Keys.F5), UI_St.all, Changed, Req);
   Check (Req.Kind = V.Action_Refresh_Now, "F5 triggers immediate refresh");

   V.Handle_Key (View.all, Keys."+" (Keys.Ctrl, Keys.C), UI_St.all, Changed, Req);
   Check (Req.Kind = V.Action_Copy_Selected, "Ctrl+C triggers clipboard copy");

   --  Delete opens Message_Dialogs confirmation for non-System zone (Home).
   V.Handle_Key (View.all, Keys."+" (Keys.Delete), UI_St.all, Changed, Req);
   Check (UI.Message_Dialogs.Is_Open (View.Confirm), "Delete opens Freeze Trust Zone confirm dialog");
   Audit_And_Capture (WIDTH, HEIGHT, UI.CuBit_Alloy, "Light 1160x720 confirm modal", "build/tasks-confirm.ppm");
   V.Handle_Key (View.all, Keys."+" (Keys.Enter), UI_St.all, Changed, Req);
   Check (not UI.Message_Dialogs.Is_Open (View.Confirm)
          and then Req.Kind = V.Action_Freeze_Zone
          and then Req.Target_Zone = 1,
          "Enter confirms Freeze Zone for Home (#1)");

   --  Filter with '/' + typing + Escape clear.
   V.Handle_Key (View.all, Keys."+" (Keys.Slash), UI_St.all, Changed, Req);
   Check (View.Filter_Focused, "Slash focuses filter field");
   V.Handle_Text (View.all, "gpu", Changed);
   Check (View.Model.Visible_Count = 1 and then M.Process_At_Row (View.Model, 1).Pid = 14,
          "typing 'gpu' narrows instantly to intel-gpu.svc");
   V.Handle_Key (View.all, Keys."+" (Keys.Escape), UI_St.all, Changed, Req);
   Check (not View.Filter_Focused and then View.Model.Visible_Count = 15,
          "Escape clears filter and restores all 15 rows");

   --  4. CCL RPC & snapshot outlet verification.
   Tasks_CCL.Execute_Command (View.Model, "tasks.category realtime", Reply);
   Check (Reply.OK and then View.Model.Visible_Count = 3, "CCL category realtime -> 3 RT services");

   Tasks_CCL.Execute_Command (View.Model, "tasks.category all", Reply);
   Tasks_CCL.Execute_Command (View.Model, "tasks.zone Home", Reply);
   Check (Reply.OK and then View.Model.Visible_Count = 3, "CCL zone Home -> 3 apps");

   Tasks_CCL.Execute_Command (View.Model, "tasks.zone all", Reply);
   Tasks_CCL.Execute_Command (View.Model, "tasks.sort latency desc", Reply);
   Check (Reply.OK and then M.Process_At_Row (View.Model, 1).Pid = 51,
          "CCL sort latency desc -> ladybird (1420 us) first");

   Tasks_CCL.Execute_Command (View.Model, "tasks.inspect 42", Reply);
   Check (Reply.OK and then Tasks_CCL.Reply_String (Reply)'Length > 40, "CCL inspect 42 returns record");

   Tasks_CCL.Execute_Command (View.Model, "tasks.freeze-zone System", Reply);
   Check (not Reply.OK, "CCL freeze-zone refuses System TCB domain");

   Tasks_CCL.Execute_Command (View.Model, "tasks.freeze-zone Sandbox", Reply);
   Check (Reply.OK and then Reply.Action = Tasks_CCL.Action_Freeze_Zone and then Reply.Target_Zone = 4,
          "CCL freeze-zone accepts Sandbox (#4)");

   Tasks_CCL.Execute_Command (View.Model, "tasks.preset telemetry", Reply);
   Check (Reply.OK and then View.Model.Preset = M.Preset_Telemetry, "CCL preset telemetry works");
   V.Sync_Table_Columns (View.all);
   Save_PPM ("build/tasks-telemetry.ppm");

   Tasks_CCL.Format_Snapshot_Record (View.Model, Snap, Snap_L);
   Check (Snap_L > 40, "CCL snapshot outlet record formatted cleanly");
   Ada.Text_IO.Put_Line ("CCL snapshot: " & Snap (1 .. Snap_L));

   --  5. Latency stress benchmark: 256 processes + 10 full 1160x720 Alloy frames.
   declare
      T0, T1 : Time;
      Stress : M.Model_State;
   begin
      M.Initialize (Stress);
      Stress.Summary.Now_Ms := 5_000_000;
      for I in 1 .. M.Max_Processes loop
         declare
            P : M.Process_Info;
         begin
            P.Pid := Unsigned_64 (I);
            P.Frames := Unsigned_32 ((I * 137) mod 8_192);
            P.State := M.State_Waiting;
            P.Sched_Class := M.Sched_Normal;
            M.Set_Name (P, "proc-" & M.Format_Unsigned (Unsigned_64 (I)));
            M.Add_Process (Stress, P);
         end;
      end loop;
      T0 := Clock;
      for Round in 1 .. 50 loop
         M.Set_Sort (Stress, M.Col_Memory, (Round mod 2) = 0);
      end loop;
      T1 := Clock;
      declare
         Per_Rebuild_Us : constant Natural := Natural (Float (T1 - T0) * 1_000_000.0 / 50.0);
      begin
         Ada.Text_IO.Put_Line ("256-proc filter+sort rebuild: " & Per_Rebuild_Us'Image & " us");
         Check (Per_Rebuild_Us < 5_000, "256-process rebuild under 5 ms");
      end;

      T0 := Clock;
      for F in 1 .. 10 loop
         Render_Once;
      end loop;
      T1 := Clock;
      declare
         Per_Frame_Us : constant Natural := Natural (Float (T1 - T0) * 1_000_000.0 / 10.0);
      begin
         Ada.Text_IO.Put_Line ("1160x720 full Alloy frame render: " & Per_Frame_Us'Image & " us");
         Check (Per_Frame_Us < 33_000, "full software frame render faster than 30 Hz budget");
      end;
   end;

   Ada.Text_IO.Put_Line ("tasks-app hosted tests: " & Passed'Image & " passed," & Failed'Image & " failed.");
   if Failed > 0 then
      raise Program_Error with "tasks-app hosted test failure";
   end if;
end Tasks_App_Tests;
