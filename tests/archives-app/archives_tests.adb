------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted test suite, security verification (zip-slip, zip-bomb, bad CRC),
--  Python interop round-trip, CCL RPC tests, HIG Layout_Healthy audits
--  (Light/Dark, Default/Narrow, Empty, Modal, Busy), and Alloy UI screenshot
--  renderer for Archive Manager (archives.app, APP-010.8).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with CuBit.Archive;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Archives_CCL;
with Archives_Model;
with Archives_View;

procedure Archives_Tests is
   package CA renames CuBit.Archive;
   package AM renames Archives_Model;
   package AV renames Archives_View;
   package UI renames CuBit.UI;
   package TA renames CuBit.UI.Test_Audit;
   package SIO renames Ada.Streams.Stream_IO;
   use type CA.Archive_Format, CA.Entry_Safety, CA.Compression_Method;
   use type Ada.Streams.Stream_Element_Offset;

   type Pixel_Array is array (Natural range <>) of Unsigned_32;
   type Pixel_Buf_Ptr is access Pixel_Array;
   procedure Free_Pixels is new Ada.Unchecked_Deallocation (Pixel_Array, Pixel_Buf_Ptr);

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

   procedure Write_Bytes_File (Path : String; Data : CA.Byte_Array) is
      F : SIO.File_Type;
      S : SIO.Stream_Access;
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      for B of Data loop
         CA.Byte'Write (S, B);
      end loop;
      SIO.Close (F);
   end Write_Bytes_File;

   function Read_Bytes_File (Path : String) return CA.Byte_Array is
      F   : SIO.File_Type;
      Len : Natural;
   begin
      SIO.Open (F, SIO.In_File, Path);
      Len := Natural (SIO.Size (F));
      declare
         Buf : CA.Byte_Array (1 .. Len);
         S   : constant SIO.Stream_Access := SIO.Stream (F);
      begin
         for I in 1 .. Len loop
            CA.Byte'Read (S, Buf (I));
         end loop;
         SIO.Close (F);
         return Buf;
      end;
   end Read_Bytes_File;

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

   W        : constant Positive := 1120;
   H        : constant Positive := 700;
   NARROW_W : constant Positive := 760;
   NARROW_H : constant Positive := 520;
   MIN_W    : constant Positive := 720;
   MIN_H    : constant Positive := 480;

   V        : aliased AV.View_State;

   procedure Audit_And_Capture
     (Width, Height : Positive;
      Theme         : UI.Theme;
      Label         : String;
      PPM_Path      : String := "")
   is
      Buf   : Pixel_Buf_Ptr := new Pixel_Array (0 .. Width * Height - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => Width, height => Height, pitch => Width * 4,
         clipEnabled => False, clip => (0, 0, Width, Height), others => <>);
      R     : constant UI.Rect := (0, 0, Width, Height);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      Act   : AV.Host_Action := AV.Action_None;
      Aud   : TA.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      AV.Render (V, C, A_UI, A_Map, R, R, Theme, Act);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (Act);
      Aud := TA.Audit_Layout (V.Layout, A_Map, Tree);
      Check
        (TA.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & TA.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, Width, Height, Buf.all);
      end if;
      Free_Pixels (Buf);
   end Audit_And_Capture;

   Pixels : Pixel_Buf_Ptr := new Pixel_Array (0 .. W * H - 1);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4,
      clipEnabled => False, clip => (0, 0, W, H), others => <>);
   Colors : constant UI.Theme := UI.CuBit_Alloy;

   UI_St  : UI.State.UI_State;
   Map    : UI.Controls.Control_Map;
   Act    : AV.Host_Action := AV.Action_None;
begin
   Put_Line ("=== Archive Manager (archives.app, APP-010.8) Hosted Tests ===");

   --  1. Path Confinement (SPARK-proved Tar_Archives.Confined)
   Check (CA.Is_Path_Safe ("cubit-release/docs/README.md"), "Is_Path_Safe accepts normal confined path");
   Check (CA.Is_Path_Safe ("cubit-release/docs/"), "Is_Path_Safe accepts trailing-slash directory");
   Check (not CA.Is_Path_Safe ("../escape.sh"), "Is_Path_Safe blocks ../ traversal");
   Check (not CA.Is_Path_Safe ("a/../../escape.sh"), "Is_Path_Safe blocks nested .. traversal");
   Check (not CA.Is_Path_Safe ("/etc/passwd"), "Is_Path_Safe blocks absolute /path");
   Check (not CA.Is_Path_Safe ("win\backslash.txt"), "Is_Path_Safe blocks backslash separator");

   --  1b. Clean empty Archive Manager control map, icons & Layout_Healthy checks
   AV.Initialize (V, Seed_Demo => False);
   Check (AV.All_Icons_Loaded (V), "All cached CuBit Isometric CVIF icons loaded");
   Audit_And_Capture (W, H, UI.CuBit_Alloy,      "Empty Light 1120x700", "build/archives-empty.ppm");
   Audit_And_Capture (MIN_W, MIN_H, UI.CuBit_Alloy_Dark, "Empty Dark 720x480");

   --  2. Demo TAR.GZ archive initialization & blocked traversal verification
   AV.Initialize (V, Seed_Demo => True);
   Audit_And_Capture (W, H, UI.CuBit_Alloy,           "Light 1120x700 default", "build/archives-default.ppm");
   Audit_And_Capture (W, H, UI.CuBit_Alloy_Dark,      "Dark 1120x700 default",  "build/archives-dark.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy,      "Light 760x520 narrow", "build/archives-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Dark 760x520 narrow");
   Audit_And_Capture (MIN_W, MIN_H, UI.CuBit_Alloy,      "Light 720x480 minimum");
   Audit_And_Capture (MIN_W, MIN_H, UI.CuBit_Alloy_Dark, "Dark 720x480 minimum");

   Check (V.Model.Index.Format = CA.Fmt_TAR_GZ
          and then V.Model.Index.Entry_Count = 10
          and then V.Model.Index.Blocked_Count = 1,
          "Demo TAR.GZ parsed via real codec (10 entries, 1 ../escape.sh blocked)");
   Check (Contains (AM.Selected_Preview (V.Model), "CuBit.Archive.Verify_All"),
          "Quick Preview extracts live Ada code for selected src/main.adb");

   --  2b. Contextual Help modal opens cleanly and passes Layout_Healthy (zero modal overlap)
   AV.Open_Safety_Help (V);
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Help modal open Light 1120x700", "build/archives-help-modal.ppm");
   Check (AV.Help_Dialog_Open (V), "Contextual Help modal opened via Context_Help button");
   --  Dismiss modal by re-initializing demo state for subsequent tests
   AV.Initialize (V, Seed_Demo => True);

   --  Verify Extract_Entry refuses the blocked ../escape.sh entry (entry 10)
   declare
      Out_B : CA.Byte_Array (1 .. 4096);
      Out_L : Natural := 0;
      St    : CA.Entry_Safety;
      Ok    : Boolean := False;
   begin
      CA.Extract_Entry (V.Model.Raw_Data.all (1 .. V.Model.Raw_Len), V.Model.Policy, 10, Out_B, Out_L, St, Ok);
      Check (not Ok and then St = CA.Blocked_Traversal and then Out_L = 0,
             "Extract_Entry refuses zip-slip ../escape.sh with Blocked_Traversal");
   end;

   --  4. Cross-interop: inspect & extract Python-created DEFLATE ZIP and TAR.GZ
   declare
      Py_Zip : constant CA.Byte_Array := Read_Bytes_File ("build/py_deflate.zip");
      Py_Tgz : constant CA.Byte_Array := Read_Bytes_File ("build/py_deflate.tar.gz");
      Pol    : CA.Safety_Policy;
      Idx    : CA.Archive_Index;
      Ok     : Boolean := False;
      Buf    : CA.Byte_Array (1 .. 4096);
      Len    : Natural := 0;
      St     : CA.Entry_Safety;
   begin
      CA.Inspect_Archive (Py_Zip, Pol, Idx, Ok);
      Check (Ok and then Idx.Format = CA.Fmt_ZIP and then Idx.Entry_Count = 3
             and then Idx.Blocked_Count = 1 and then Idx.Entries (1).Method = CA.Method_Deflate,
             "Ada reads Python DEFLATE .zip (catches hostile ../evil.txt)");
      CA.Extract_Entry (Py_Zip, Pol, 1, Buf, Len, St, Ok);
      declare
         Txt : String (1 .. Len);
      begin
         for I in 1 .. Len loop
            Txt (I) := Character'Val (Buf (I));
         end loop;
         Check (Ok and then St = CA.Safe_OK and then Contains (Txt, "Hello from Python DEFLATE ZIP"),
                "Ada inflates Python DEFLATE .zip entry with verified CRC-32");
      end;

      CA.Inspect_Archive (Py_Tgz, Pol, Idx, Ok);
      Check (Ok and then Idx.Format = CA.Fmt_TAR_GZ and then Idx.Entry_Count >= 2,
             "Ada reads Python DEFLATE .tar.gz via SPARK Inflate_Streams");
      CA.Extract_Entry (Py_Tgz, Pol, 1, Buf, Len, St, Ok);
      declare
         Txt : String (1 .. Len);
      begin
         for I in 1 .. Len loop
            Txt (I) := Character'Val (Buf (I));
         end loop;
         Check (Ok and then Contains (Txt, "Hello from Python TAR.GZ"),
                "Ada extracts exact payload from Python .tar.gz");
      end;

      --  Zip-bomb ceiling test (tiny 16-byte Max_Total_Bytes trips Blocked_Zip_Bomb!)
      Pol.Max_Total_Bytes := 16;
      CA.Inspect_Archive (Py_Zip, Pol, Idx, Ok);
      Check (Idx.Zip_Bomb_Tripped and then Idx.Blocked_Count >= 1,
             "Zip-bomb byte ceiling trips Blocked_Zip_Bomb cleanly");

      --  Corrupted CRC-32 / payload test in ZIP (corrupt entry 1 DEFLATE payload)
      declare
         Bad_Zip : CA.Byte_Array := Py_Zip;
      begin
         Pol.Max_Total_Bytes := 134_217_728;
         Bad_Zip (Bad_Zip'First + 52) := Bad_Zip (Bad_Zip'First + 52) xor 16#FF#;
         CA.Inspect_Archive (Bad_Zip, Pol, Idx, Ok);
         Check (Idx.Entries (1).Safety = CA.Bad_Checksum and then Idx.Blocked_Count >= 2,
                "Corrupted ZIP DEFLATE payload/CRC caught as Bad_Checksum");
      end;
   end;

   --  5. Write Ada-created .zip, .tar.gz, and .tar.zst and verify round-trip + Python verification
   declare
      Ok : Boolean := False;
   begin
      AM.Create_Sample_Archive (V.Model, "ada_out.zip", CA.Fmt_ZIP, Ok);
      Check (Ok and then V.Model.Index.Format = CA.Fmt_ZIP and then V.Model.Index.Blocked_Count = 0,
             "Create_ZIP emits clean 0-blocked ZIP archive");
      Write_Bytes_File ("build/ada_out.zip", V.Model.Raw_Data.all (1 .. V.Model.Raw_Len));

      AM.Create_Sample_Archive (V.Model, "ada_out.tar.gz", CA.Fmt_TAR_GZ, Ok);
      Check (Ok and then V.Model.Index.Format = CA.Fmt_TAR_GZ,
             "Create_TAR_GZ emits valid RFC 1952 GZIP+TAR archive");
      Write_Bytes_File ("build/ada_out.tar.gz", V.Model.Raw_Data.all (1 .. V.Model.Raw_Len));

      AM.Create_Sample_Archive (V.Model, "cubit-rootfs-v0.9.tar.zst", CA.Fmt_TAR_ZST, Ok);
      Check (Ok and then V.Model.Index.Format = CA.Fmt_TAR_ZST
             and then V.Model.Raw_Len < 4096,
             "Create_TAR_ZST emits RFC 8878 Zstandard RLE+Raw TAR frame (compressed!)");
      Write_Bytes_File ("build/ada_out.tar.zst", V.Model.Raw_Data.all (1 .. V.Model.Raw_Len));
   end;

   --  6. CCL RPC operations
   declare
      Resp : String (1 .. 2048);
      Len  : Natural := 0;
      Chg  : Boolean := False;
   begin
      Archives_CCL.Dispatch (V.Model, "archives.list", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "cubit-release/src/main.adb"), "RPC archives.list enumerates entries");

      Archives_CCL.Dispatch (V.Model, "archives.inspect", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "TAR.ZST"), "RPC archives.inspect reports format & counts");

      Archives_CCL.Dispatch (V.Model, "archives.add cubit-release/docs/VERIFY.md", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "ok added"), "RPC archives.add re-encodes archive");

      Archives_CCL.Dispatch (V.Model, "archives.test", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "Integrity check complete"), "RPC archives.test verifies archive");

      Archives_CCL.Dispatch (V.Model, "archives.extract @home/Downloads/rootfs/", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "Extracted"), "RPC archives.extract unpacks safe entries");

      Archives_CCL.Dispatch (V.Model, "archives.status", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "format=TAR.ZST"), "RPC archives.status emits progress outlet payload");
   end;

   --  7. Screenshot 2: Clean TAR.ZST archive actively extracting (60% progress + live Busy_Bars)
   AM.Start_Extract_Safe (V.Model, "@home/Downloads/cubit-rootfs/");
   declare
      More : constant Boolean := AM.Step_Work (V.Model, Chunk => 6);
   begin
      Check (More and then V.Model.Progress_Pct > 0 and then V.Model.Progress_Pct < 100,
             "Incremental chunked extraction advances progress non-blockingly");
   end;
   V.Now_Ms := 420;
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Busy extracting Light 1120x700", "build/archives-zstd-extracting.ppm");

   --  8. Render latency benchmark (20 frames)
   declare
      use Ada.Real_Time;
      T0, T1 : Time;
      Avg_Us : Natural;
   begin
      T0 := Clock;
      for Frame in 1 .. 20 loop
         AV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
      end loop;
      T1 := Clock;
      Avg_Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0 / 20.0);
      Put_Line ("  [BENCH] Average 1120x700 Archive Manager render:" & Natural'Image (Avg_Us) & " us");
      Check (Avg_Us < 3000, "Render latency under 3000 us (hosted software)");
   end;

   Free_Pixels (Pixels);

   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "Archive Manager hosted tests failed";
   end if;
end Archives_Tests;
