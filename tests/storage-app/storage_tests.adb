------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests, HIG Layout_Healthy audits (default & narrow, Light & Dark),
--  System_Snapshots.Diff & secret-free GitOps export tests, Storehouse GC
--  accounting, CCL RPC tests, and Machined Alloy UI screenshot renderer for
--  Storage, Snapshots & Storehouse (storage.app, APP-010.12).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with System_Snapshots.Diff;
with Storage_CCL;
with Storage_Model;
with Storage_View;

procedure Storage_Tests is
   package SM  renames Storage_Model;
   package SV  renames Storage_View;
   package UI  renames CuBit.UI;
   package SSD renames System_Snapshots.Diff;
   package SIO renames Ada.Streams.Stream_IO;
   use type Ada.Streams.Stream_Element_Offset;
   use type SV.Active_Modal_Kind;

   type Pixel_Array is array (Natural range <>) of Unsigned_32;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
         Put_Line ("  [PASS] " & Label);
      else
         Failed := Failed + 1;
         Put_Line ("  [FAIL] " & Label);
      end if;
   end Check;

   function Contains (Hay, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then return True; end if;
      if Needle'Length > Hay'Length then return False; end if;
      for I in Hay'First .. Hay'Last - Needle'Length + 1 loop
         if Hay (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   procedure Write_PPM (Path : String; W, H : Positive; Pixels : Pixel_Array) is
      F   : SIO.File_Type;
      S   : SIO.Stream_Access;
      Hdr : constant String :=
        "P6" & ASCII.LF & Positive'Image (W) & " " & Positive'Image (H) & ASCII.LF & "255" & ASCII.LF;
      Row : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      String'Write (S, Hdr);
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P   : constant Unsigned_32 := Pixels (Y * W + X);
               Off : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Off + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (Off + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (Off + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Ada.Streams.Stream_Element_Array'Write (S, Row);
      end loop;
      SIO.Close (F);
   end Write_PPM;

   W : constant Positive := 1120;
   H : constant Positive := 700;
   type Pixel_Buf_Ptr is access Pixel_Array;
   Pixels : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. W * H - 1);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4,
      clipEnabled => False, clip => (0, 0, W, H), others => <>);
   Colors : constant UI.Theme := UI.CuBit_Alloy;

   V      : aliased SV.View_State;
   UI_St  : UI.State.UI_State;
   Map    : UI.Controls.Control_Map;
   Act    : SV.Host_Action := SV.Action_None;

   procedure Audit_View
     (Tab         : SM.Active_Tab;
      AW, AH      : Positive;
      Thm         : UI.Theme;
      Label       : String;
      Save_Path   : String := "";
      Modal       : SV.Active_Modal_Kind := SV.Modal_None)
   is
      Buf    : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. AW * AH - 1);
      C      : constant UI.Canvas :=
        (addr => Buf.all'Address, width => AW, height => AH, pitch => AW * 4,
         clipEnabled => False, clip => (0, 0, AW, AH), others => <>);
      St     : UI.State.UI_State;
      M      : UI.Controls.Control_Map;
      Tree   : aliased UI.Accessibility.Snapshot;
      Aud    : UI.Test_Audit.Layout_Audit_Result;
      Out_A  : SV.Host_Action := SV.Action_None;
   begin
      V.Model.Tab := Tab;
      V.Active_Modal := Modal;
      V.Disk_Sized := False;
      V.Snap_Sized := False;
      V.Store_Sized := False;
      V.Disk_Scroll := 0;
      V.Store_Scroll := 0;

      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (M, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (St);
      SV.Render (V, C, St, M, (0, 0, AW, AH), (0, 0, AW, AH), Thm, Out_A);
      UI.State.Finish_Frame (St);
      pragma Unreferenced (Out_A);

      if Modal /= SV.Modal_None then
         Aud := UI.Test_Audit.Audit_Layout (V.Modal_Tree, M, Tree);
      else
         Aud := UI.Test_Audit.Audit_Layout (V.Layout, M, Tree);
      end if;

      Check
        (UI.Test_Audit.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");

      if Save_Path'Length > 0 then
         Write_PPM (Save_Path, AW, AH, Buf.all);
      end if;
      V.Active_Modal := SV.Modal_None;
   end Audit_View;
begin
   Put_Line ("=== Storage, Snapshots & Storehouse (storage.app, APP-010.12) Hosted Tests ===");

   SV.Initialize (V);
   Check (V.Model.Dir_Total = 10 and then V.Model.Snap_Total = 6 and then V.Model.Pkg_Total = 14,
          "Initialized with 10 dir nodes, 6 real System_Snapshots, 14 Storehouse objects");
   Check (SM.Reclaimable_MB (V.Model) = 6_349 and then SM.Reclaimable_Count (V.Model) = 4,
          "Storehouse identifies 6.2 GB (6349 MB, 4 objects) reclaimable by GC");

   --  Screenshot 1: Tab 1 (Disk Usage — Volume Allocation bar + Directory Breakdown + Inspector)
   UI.Controls.Clear (Map);
   SV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
   Check (UI.Controls.Is_Valid (Map), "Storage Tab 1 (Disk Usage) control map valid");
   Write_PPM ("build/storage-disk-usage.ppm", W, H, Pixels.all);

   --  HIG Layout_Healthy audits across default (1120x700) & narrow (860x560) in Light & Dark
   Audit_View (SM.Tab_Disk_Usage, 1120, 700, UI.CuBit_Alloy,      "Disk Usage Light 1120x700");
   Audit_View (SM.Tab_Disk_Usage, 1120, 700, UI.CuBit_Alloy_Dark, "Disk Usage Dark 1120x700",
               Save_Path => "build/storage-after-dark.ppm");
   Audit_View (SM.Tab_Disk_Usage,  860, 560, UI.CuBit_Alloy,      "Disk Usage Light 860x560",
               Save_Path => "build/storage-after-narrow.ppm");
   Audit_View (SM.Tab_Disk_Usage,  860, 560, UI.CuBit_Alloy_Dark, "Disk Usage Dark 860x560");

   --  Audit destructive confirmation modal (Clean Unused Space)
   Audit_View (SM.Tab_Disk_Usage, 1120, 700, UI.CuBit_Alloy,      "Confirm GC Modal Light 1120x700",
               Modal => SV.Modal_Confirm_GC);
   Audit_View (SM.Tab_Disk_Usage,  860, 560, UI.CuBit_Alloy_Dark, "Confirm GC Modal Dark 860x560",
               Modal => SV.Modal_Confirm_GC);

   --  Real System_Snapshots.Diff + Secret-Free GitOps Declarative_System export
   declare
      D   : constant SSD.Snapshot_Diff := SM.Compute_Selected_Diff (V.Model);
      Txt : constant String := SSD.Format_Diff (D);
      CCL : constant String := SM.Export_Selected_Declarative (V.Model);
   begin
      Check (not SSD.Is_Empty (D) and then Contains (Txt, "audio-mixer.app")
             and then Contains (Txt, "archives.app"),
             "System_Snapshots.Diff detects new pins & settings between #5 and #6");
      Check (Contains (CCL, "Declarative_System") and then Contains (CCL, "archives.app")
             and then not Contains (CCL, "secrets_vault") and then not Contains (CCL, "config_db"),
             "Export_Declarative emits valid GitOps CCL with ZERO secrets_vault / config_db");
   end;

   --  Screenshot 2: Tab 2 (System Snapshots with Try-It countdown + live Structured Diff!)
   V.Model.Tab := SM.Tab_Snapshots;
   SM.Start_Try_It (V.Model, 4, Seconds => 52);
   V.Model.Selected_Snap := 6; -- Compare Try-It #4 against #6 in live Diff panel!
   Audit_View (SM.Tab_Snapshots, 1120, 700, UI.CuBit_Alloy,      "Snapshots Try-It Light 1120x700",
               Save_Path => "build/storage-snapshots.ppm");
   Audit_View (SM.Tab_Snapshots, 1120, 700, UI.CuBit_Alloy_Dark, "Snapshots Try-It Dark 1120x700");
   Audit_View (SM.Tab_Snapshots,  860, 560, UI.CuBit_Alloy,      "Snapshots Try-It Light 860x560");
   Audit_View (SM.Tab_Snapshots,  860, 560, UI.CuBit_Alloy_Dark, "Snapshots Try-It Dark 860x560");

   --  Audit Switch Snapshot confirmation modal
   V.Pending_Switch := 4;
   Audit_View (SM.Tab_Snapshots, 1120, 700, UI.CuBit_Alloy,      "Confirm Switch Modal Light 1120x700",
               Modal => SV.Modal_Confirm_Switch);

   --  Verify Try-It watchdog auto-reverts when countdown hits 0
   SM.Tick_Try_It (V.Model, 52);
   Check (not V.Model.Try_Active and then V.Model.Active_Snap = 6,
          "Try-It watchdog auto-reverts safely back to Snapshot #6 at 0s");

   --  Screenshot 3: Tab 3 (Storehouse & Packages with SIGN-001 SHA-256 inspector!)
   V.Model.Tab := SM.Tab_Storehouse;
   V.Model.Selected_Pkg := 5; -- music.app (Active Pin)
   Audit_View (SM.Tab_Storehouse, 1120, 700, UI.CuBit_Alloy,      "Storehouse Light 1120x700",
               Save_Path => "build/storage-storehouse.ppm");
   Audit_View (SM.Tab_Storehouse, 1120, 700, UI.CuBit_Alloy_Dark, "Storehouse Dark 1120x700");
   Audit_View (SM.Tab_Storehouse,  860, 560, UI.CuBit_Alloy,      "Storehouse Light 860x560");
   Audit_View (SM.Tab_Storehouse,  860, 560, UI.CuBit_Alloy_Dark, "Storehouse Dark 860x560");

   --  Test Storehouse GC frees 6349 MB and immediately updates Tab 1 free space!
   declare
      Free_Before  : constant Natural := SM.Free_MB (V.Model);
      Freed, Rem_N : Natural := 0;
   begin
      SM.Run_Storehouse_GC (V.Model, Freed, Rem_N);
      Check (Freed = 6_349 and then Rem_N = 4
             and then SM.Reclaimable_MB (V.Model) = 0
             and then SM.Free_MB (V.Model) = Free_Before + 6_349,
             "Storehouse GC reclaims 6.2 GB (4 objects) and grows volume Free space immediately");
   end;

   --  Test incremental non-blocking disk scan
   SM.Start_Scan (V.Model);
   declare
      Steps : Natural := 0;
   begin
      while SM.Step_Scan (V.Model) loop
         Steps := Steps + 1;
      end loop;
      Check (Steps >= 3 and then not V.Model.Scanning and then V.Model.Scan_Pct = 100,
             "Incremental directory scan completes non-blockingly across ticks");
   end;

   --  CCL RPC operations
   declare
      Resp : String (1 .. 2048);
      Len  : Natural := 0;
      Chg  : Boolean := False;
   begin
      Storage_CCL.Dispatch (V.Model, "storage.usage", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "volume=NVMe0") and then Contains (Resp (1 .. Len), "reclaimable=0 MB"),
             "RPC storage.usage reports post-GC volume & reclaimable telemetry");

      Storage_CCL.Dispatch (V.Model, "storage.snapshots", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "After Studio Mixer & Archive Manager"),
             "RPC storage.snapshots lists System_Snapshots timeline");

      Storage_CCL.Dispatch (V.Model, "storage.record Pre-PDF-Viewer", Resp, Len, Chg);
      Check (Chg and then V.Model.Snap_Total = 7 and then Contains (Resp (1 .. Len), "Snapshot #7"),
             "RPC storage.record captures Snapshot #7");

      Storage_CCL.Dispatch (V.Model, "storage.rollback-plan 4", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "active=#7 -> target=#4"),
             "RPC storage.rollback-plan previews structured rollback diff");

      Storage_CCL.Dispatch (V.Model, "storage.storehouse", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "desktop.svc") and then Contains (Resp (1 .. Len), "Active Pin"),
             "RPC storage.storehouse lists pinned SHA-256 objects");

      Storage_CCL.Dispatch (V.Model, "storage.export-declarative", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "Declarative_System") and then not Contains (Resp (1 .. Len), "secrets_vault"),
             "RPC storage.export-declarative emits secret-free GitOps CCL");
   end;

   --  Interactive tab switching under partial-damage hover + 1-px mouse jitter
   declare
      use type SM.Active_Tab;
      Full   : constant UI.Rect := (0, 0, W, H);
      Scan_R : UI.Rect;
      Tab1_R : UI.Rect;
      Tab2_R : UI.Rect;
      Tab3_R : UI.Rect;
      procedure Click_At (X, Y : Natural) is
      begin
         UI.State.Set_Pointer (UI_St, X, Y, down => True, pressed => True);
         UI.State.Set_Pointer (UI_St, X + 1, Y, down => True); -- 1-px jitter
         UI.State.Set_Pointer (UI_St, X + 1, Y, down => False, released => True);
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Map);
         SV.Render (V, Canvas, UI_St, Map, Full, Full, Colors, Act);
         UI.State.Finish_Frame (UI_St);
      end Click_At;
   begin
      V.Model.Tab := SM.Tab_Disk_Usage;
      UI.State.Set_Pointer (UI_St, 0, 0, down => False);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      SV.Render (V, Canvas, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);

      Scan_R := UI.Controls.Bounds (Map, SV.ID_BTN_SCAN);
      Tab1_R := UI.Controls.Bounds (Map, SV.ID_TABS_MAIN);
      Tab2_R := UI.Controls.Bounds (Map, SV.ID_TABS_MAIN + 1);
      Tab3_R := UI.Controls.Bounds (Map, SV.ID_TABS_MAIN + 2);

      --  Partial-damage hover over Scan button must preserve all 3 tab hitboxes!
      UI.State.Set_Pointer (UI_St, Scan_R.x + 8, Scan_R.y + 8, down => False);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      SV.Render (V, UI.With_Repair_Clip (Canvas, Scan_R), UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      Check (not UI.Is_Empty (UI.Controls.Bounds (Map, SV.ID_TABS_MAIN))
             and then not UI.Is_Empty (UI.Controls.Bounds (Map, SV.ID_TABS_MAIN + 1))
             and then not UI.Is_Empty (UI.Controls.Bounds (Map, SV.ID_TABS_MAIN + 2)),
             "Partial-damage hover on Scan preserves all 3 Storage tab hitboxes");

      --  Click Tab 2 (Snapshots), then Tab 3 (Storehouse), then Tab 1 (Disk Usage)
      Click_At (Tab2_R.x + Tab2_R.w / 2, Tab2_R.y + Tab2_R.h / 2);
      Check (V.Model.Tab = SM.Tab_Snapshots,
             "Interactive click with jitter switches to Snapshots tab");
      Click_At (Tab3_R.x + Tab3_R.w / 2, Tab3_R.y + Tab3_R.h / 2);
      Check (V.Model.Tab = SM.Tab_Storehouse,
             "Interactive click with jitter switches to Storehouse tab");
      Click_At (Tab1_R.x + Tab1_R.w / 2, Tab1_R.y + Tab1_R.h / 2);
      Check (V.Model.Tab = SM.Tab_Disk_Usage,
             "Interactive click with jitter switches back to Disk Usage tab");
   end;

   --  Render latency benchmark (20 frames on Tab 1)
   V.Model.Tab := SM.Tab_Disk_Usage;
   declare
      use Ada.Real_Time;
      T0, T1 : Time;
      Avg_Us : Natural;
   begin
      T0 := Clock;
      for Frame in 1 .. 20 loop
         UI.Controls.Clear (Map);
         SV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
      end loop;
      T1 := Clock;
      Avg_Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0 / 20.0);
      Put_Line ("  [BENCH] Average 1120x700 Storage & Snapshots render:" & Natural'Image (Avg_Us) & " us");
      Check (Avg_Us < 3000, "Render latency under 3000 us (hosted software)");
   end;

   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "Storage & Snapshots hosted tests failed";
   end if;
end Storage_Tests;
