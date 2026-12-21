------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted test suite for Ultra-Low-Latency Video Player & Safe Media Pipeline
--  (video.app, APP-010.14): MP4/MKV/CBV1 probing, SPARK QOI-Video decode
--  latency, A/V sync clock, SRT/WebVTT subtitles, lossless PNG frame grab,
--  CCL RPC ops, and Alloy UI screenshot rendering.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Image;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with CuBit.Video;
with CuBit.Video.Codecs;
with Video_CCL;
with Video_Model;
with Video_View;

procedure Video_Tests is
   package CV  renames CuBit.Video;
   package VM  renames Video_Model;
   package VV  renames Video_View;
   package UI  renames CuBit.UI;
   package SIO renames Ada.Streams.Stream_IO;
   use type CV.Container_Format, CV.Sync_Decision, VV.Host_Action, Ada.Streams.Stream_Element_Offset;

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

   function Read_Bytes_File (Path : String) return CV.Byte_Array is
      F   : SIO.File_Type;
      Len : Natural;
   begin
      SIO.Open (F, SIO.In_File, Path);
      Len := Natural (SIO.Size (F));
      declare
         Buf : CV.Byte_Array (1 .. Len);
         S   : constant SIO.Stream_Access := SIO.Stream (F);
      begin
         for I in 1 .. Len loop
            CV.Byte'Read (S, Buf (I));
         end loop;
         SIO.Close (F);
         return Buf;
      end;
   end Read_Bytes_File;

   procedure Write_Bytes_File (Path : String; Data : CV.Byte_Array) is
      F : SIO.File_Type;
      S : SIO.Stream_Access;
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      for B of Data loop
         CV.Byte'Write (S, B);
      end loop;
      SIO.Close (F);
   end Write_Bytes_File;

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
   NARROW_W : constant Positive := 720;
   NARROW_H : constant Positive := 500;
   type Pixel_Buf_Ptr is access Pixel_Array (0 .. W * H - 1);
   Pixels : constant Pixel_Buf_Ptr := new Pixel_Array (0 .. W * H - 1);
   Canvas : constant UI.Canvas :=
     (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4,
      clipEnabled => False, clip => (0, 0, W, H), others => <>);
   Colors : constant UI.Theme := UI.Current_Theme;

   V      : aliased VV.View_State;
   UI_St  : UI.State.UI_State;
   Map    : UI.Controls.Control_Map;
   Act    : VV.Host_Action := VV.Action_None;

   procedure Audit_And_Capture
     (AW, AH   : Positive;
      Theme    : UI.Theme;
      Label    : String;
      PPM_Path : String := "")
   is
      type Dyn_Buf_Ptr is access Pixel_Array (0 .. AW * AH - 1);
      Buf   : constant Dyn_Buf_Ptr := new Pixel_Array (0 .. AW * AH - 1);
      C     : constant UI.Canvas :=
        (addr => Buf.all'Address, width => AW, height => AH, pitch => AW * 4,
         clipEnabled => False, clip => (0, 0, AW, AH), others => <>);
      R     : constant UI.Rect := (0, 0, AW, AH);
      A_UI  : UI.State.UI_State;
      A_Map : UI.Controls.Control_Map;
      Tree  : aliased UI.Accessibility.Snapshot;
      A_Act : VV.Host_Action := VV.Action_None;
      Aud   : UI.Test_Audit.Layout_Audit_Result;
   begin
      Buf.all := [others => 16#FF00_0000#];
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (A_Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (A_UI);
      UI.Controls.Clear (A_Map);
      VV.Render (V, C, A_UI, A_Map, R, R, Theme, A_Act);
      UI.State.Finish_Frame (A_UI);
      pragma Unreferenced (A_Act);
      Aud := UI.Test_Audit.Audit_Layout (V.Layout, A_Map, Tree);
      Check
        (UI.Test_Audit.Healthy (Aud),
         "Layout_Healthy " & Label & " (" & UI.Test_Audit.Layout_Audit_Summary (Aud) & ")");
      if PPM_Path'Length > 0 then
         Write_PPM (PPM_Path, AW, AH, Buf.all);
      end if;
   end Audit_And_Capture;
begin
   Put_Line ("=== Ultra-Low-Latency Video Player (video.app, APP-010.14) Hosted Tests ===");

   --  0. Clean default state (no video loaded, paused, valid control map, Ctrl+O -> Action_Open_File)
   VV.Initialize (V, Seed_Demo => False);
   Check (VV.All_Icons_Loaded (V), "All cached CuBit Isometric CVIF icons loaded once at Initialize");
   Check (V.Model.CBV_Len = 0 and then not V.Model.Playing,
          "Clean default Video Player opens empty with 0 fake playback");
   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Empty Light 1120x700", "build/video-empty.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Empty Dark 720x500");
   VM.Toggle_Play (V.Model);
   Check (not V.Model.Playing, "Toggle_Play when no media loaded stays paused safely");
   UI.Controls.Clear (Map);
   VV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
   Check (UI.Controls.Is_Valid (Map), "Empty Video Player control map valid (zero ID conflicts)");
   declare
      Ctrl_M : CuBit.Keys.Modifier_Set := CuBit.Keys.No_Modifiers;
      Hand   : Boolean := False;
      KAct   : VV.Host_Action := VV.Action_None;
   begin
      Ctrl_M (CuBit.Keys.Ctrl) := True;
      VV.Handle_Key (V, CuBit.Keys.O, Ctrl_M, Hand, KAct);
      Check (Hand and then KAct = VV.Action_Open_File,
             "Ctrl+O emits Action_Open_File to open native File_Browser dialog");
      VV.Handle_Key (V, CuBit.Keys.Q, Ctrl_M, Hand, KAct);
      Check (Hand and then KAct = VV.Action_Close, "Ctrl+Q emits Action_Close cleanly");
   end;

   --  1. Initialize player fixture + CBV1 SPARK QOI-Video multi-frame stream + SRT subtitles
   VV.Initialize (V, Seed_Demo => True);
   Check (V.Model.Probe.Valid and then V.Model.Probe.Format = CV.Fmt_CBV1_QOI
          and then V.Model.Chapter_Count = 5 and then V.Model.Subtitles.Count = 4,
          "Player initialized (CBV1 SPARK QOI-Video, 5 chapters, 4 SRT subtitle cues)");
   Check (Contains (VM.Active_Subtitle_Text (V.Model), "SPARK-bounded worker"),
          "SRT subtitle cue active at 14:22 and HTML tags stripped");

   --  2. Benchmark single SPARK QOI-Video frame decode latency (Decker-class <1ms check!)
   declare
      use Ada.Real_Time;
      T0, T1 : Time;
      Avg_Us : Natural;
   begin
      T0 := Clock;
      for I in 1 .. 10 loop
         V.Model.Current_Frame := 1 + (I mod VM.DEMO_FRAMES);
         VM.Decode_Current_Frame (V.Model);
      end loop;
      T1 := Clock;
      Avg_Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0 / 10.0);
      Put_Line ("  [BENCH] Average SPARK QOI-Video 384x216 frame decode:" & Natural'Image (Avg_Us) & " us");
      Check (Avg_Us < 1500, "CBV1 QOI-Video keyframe decode ultra-fast (<1.5 ms)");
   end;

   --  3. Screenshot 1 & Full HIG Layout_Healthy Matrix (Default/Narrow x Light/Dark + Tabs + Modals)
   V.Model.Current_Frame := 3;
   VM.Decode_Current_Frame (V.Model);
   UI.Controls.Clear (Map);
   VV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
   Check (UI.Controls.Is_Valid (Map), "Populated Video Player control map valid");

   Audit_And_Capture (W, H, UI.CuBit_Alloy, "Playing Light 1120x700", "build/video-playing.ppm");
   Audit_And_Capture (W, H, UI.CuBit_Alloy_Dark, "Playing Dark 1120x700", "build/video-playing-dark.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Playing Light 720x500", "build/video-playing-narrow.ppm");
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Playing Dark 720x500");

   V.Model.Sidebar_Tab := VM.Side_Subtitles;
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Subtitles Tab Light 720x500");
   V.Model.Sidebar_Tab := VM.Side_Stats;
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Stats Tab Dark 720x500");
   V.Model.Sidebar_Tab := VM.Side_Chapters;

   --  Exception badges (Muted + Paused) + Cinema mode (sidebar hidden)
   V.Model.Muted := True;
   V.Model.Playing := False;
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy, "Exception Badges (Muted/Paused) Light 720x500");
   V.Model.Sidebar_Open := False;
   V.Model.Cinema_Mode := True;
   Audit_And_Capture (NARROW_W, NARROW_H, UI.CuBit_Alloy_Dark, "Cinema Mode Dark 720x500");
   V.Model.Sidebar_Open := True;
   V.Model.Cinema_Mode := False;
   V.Model.Muted := False;
   V.Model.Playing := True;

   --  Contextual Help Modal open (Map cleared before modal -> zero overlap in Audit_Layout)
   declare
      Hand : Boolean := False;
      KAct : VV.Host_Action := VV.Action_None;
   begin
      VV.Handle_Key (V, CuBit.Keys.F1, CuBit.Keys.No_Modifiers, Hand, KAct);
      Check (Hand and then KAct = VV.Action_None, "F1 schedules contextual help modal activation");
      Audit_And_Capture (W, H, UI.CuBit_Alloy, "Help Modal Light 1120x700", "build/video-help-modal.ppm");
      Check (UI.Message_Dialogs.Is_Open (V.Help_Dialog), "Help dialog opens cleanly via Boxes Context_Help");
      declare
         Ans : UI.Message_Dialogs.Answer;
         pragma Warnings (Off, Ans);
      begin
         UI.Message_Dialogs.Handle_Key (V.Help_Dialog, CuBit.Keys."+" (CuBit.Keys.Escape), Ans);
      end;
      Check (not UI.Message_Dialogs.Is_Open (V.Help_Dialog), "Escape dismisses Help dialog cleanly");
   end;

   --  Stop playback resets cleanly to 00:00 and pauses
   VM.Stop_Playback (V.Model);
   Check (not V.Model.Playing and then V.Model.Clock.Audio_Clock_Ms = 0,
          "Stop_Playback pauses and rewinds playback clock to 00:00");
   VV.Initialize (V, Seed_Demo => True);
   V.Model.Current_Frame := 3;
   VM.Decode_Current_Frame (V.Model);

   --  4. ISO BMFF / MP4 & WebM container probe + hostile truncated refusal
   declare
      MP4_Data : constant CV.Byte_Array := Read_Bytes_File ("build/sample_avc1.mp4");
      WebM_B   : constant CV.Byte_Array :=
        [16#1A#, 16#45#, 16#DF#, 16#A3#, 16#93#, 16#42#, 16#82#, 16#84#,
         Character'Pos ('w'), Character'Pos ('e'), Character'Pos ('b'), Character'Pos ('m')];
      Bad_MP4  : constant CV.Byte_Array :=
        [0, 0, 0, 12, Character'Pos ('f'), Character'Pos ('t'), Character'Pos ('y'), Character'Pos ('p'),
         0, 0, 0, 0, 0, 0, 0, 0]; -- zero-size box loop attack!
      Info : CV.Media_Probe;
      Ok   : Boolean := False;
   begin
      CV.Probe_Container (MP4_Data, Info, Ok);
      Check (Ok and then Info.Format = CV.Fmt_MP4 and then CV.Codec_Name (Info) = "avc1"
             and then Info.Width = 1920 and then Info.Height = 1080
             and then Info.Keyframe_Count = 3 and then CV.Nearest_Keyframe (Info, 75) = 61,
             "MP4 ISO-BMFF prober extracts avc1 1920x1080, duration & O(log N) keyframe table");

      CV.Probe_Container (WebM_B, Info, Ok);
      Check (Ok and then Info.Format = CV.Fmt_MKV_WebM and then CV.Codec_Name (Info) = "vp09",
             "EBML prober detects WebM / VP9 container cleanly");

      CV.Probe_Container (Bad_MP4, Info, Ok);
      Check (not Ok, "Hostile zero-size / truncated MP4 refused safely without infinite loop");
   end;

   --  4b. Real Pure-Rust AV1 (rav1d, BSD-2) & H.264 (rusty_h264, BSD-2) Codec Tests!
   Check (CuBit.Video.Codecs.Has_AV1_Decoder and then CuBit.Video.Codecs.Has_H264_Decoder,
          "Compiled-in pure-Rust AV1 (rav1d) and H.264 (rusty_h264) decoders active");
   declare
      use Ada.Real_Time;
      type Decode_Buf_Ptr is access CuBit.Image.Pixel_Buffer (0 .. VM.MAX_PIXELS - 1);
      Buf_A   : constant Decode_Buf_Ptr := new CuBit.Image.Pixel_Buffer (0 .. VM.MAX_PIXELS - 1);
      Buf_B   : constant Decode_Buf_Ptr := new CuBit.Image.Pixel_Buffer (0 .. VM.MAX_PIXELS - 1);
      IVF_B   : constant CV.Byte_Array := Read_Bytes_File ("build/sample_av1.ivf");
      AV1_MP4 : constant CV.Byte_Array := Read_Bytes_File ("build/sample_av1.mp4");
      H264_B  : constant CV.Byte_Array := Read_Bytes_File ("build/sample_h264.h264");
      H264_MP : constant CV.Byte_Array := Read_Bytes_File ("build/sample_h264_real.mp4");
      Info    : CV.Media_Probe;
      Ok      : Boolean := False;
      W1, H1  : Natural := 0;
      W2, H2  : Natural := 0;
      T0, T1  : Time;
      Us      : Natural;
   begin
      --  (a) Real AV1 IVF (.ivf) probe + rav1d decode + latency benchmark
      CV.Probe_Container (IVF_B, Info, Ok);
      Check (Ok and then Info.Format = CV.Fmt_IVF_AV1 and then CV.Codec_Name (Info) = "av01"
             and then Contains (CV.Decoder_Backend_Name (Info), "rav1d"),
             "IVF/AV1 container probed cleanly with rav1d backend attribution");

      T0 := Clock;
      CV.Decode_Video_Frame (IVF_B, 1, Buf_A.all, W1, H1, Ok);
      T1 := Clock;
      Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0);
      Put_Line ("  [BENCH] Real rav1d AV1" & Natural'Image (W1) & "x" & Natural'Image (H1)
                & " keyframe decode:" & Natural'Image (Us) & " us");
      Check (Ok and then W1 = Info.Width and then H1 = Info.Height,
             "Real rav1d AV1 decoder decoded SVT-AV1 IVF keyframe cleanly");

      --  Verify decoded AV1 pixels (zenith blue > red, horizon warm red > blue)
      declare
         Top_Px : constant Unsigned_32 := Buf_A.all ((H1 / 8) * W1 + (W1 / 2));
         Top_R  : constant Unsigned_32 := Shift_Right (Top_Px, 16) and 16#FF#;
         Top_B  : constant Unsigned_32 := Top_Px and 16#FF#;
         Mid_Px : constant Unsigned_32 := Buf_A.all (((H1 * 36) / 100) * W1 + (W1 / 2));
         Mid_R  : constant Unsigned_32 := Shift_Right (Mid_Px, 16) and 16#FF#;
         Mid_B  : constant Unsigned_32 := Mid_Px and 16#FF#;
      begin
         Check (Top_B > Top_R + 20 and then Mid_R > Mid_B + 20,
                "Real rav1d AV1 YUV->ARGB color fidelity verified (twilight blue + amber glow)");
      end;

      --  (b) Real AV1-in-MP4 (av01) sample extraction + rav1d decode -> pixel-exact match!
      CV.Decode_Video_Frame (AV1_MP4, 1, Buf_B.all, W2, H2, Ok);
      declare
         Exact : Boolean := Ok and then W1 = W2 and then H1 = H2;
      begin
         if Exact then
            for I in 0 .. W1 * H1 - 1 loop
               if Buf_A.all (I) /= Buf_B.all (I) then
                  Exact := False;
                  exit;
               end if;
            end loop;
         end if;
         Check (Exact, "Real AV1-in-MP4 (av01 stco/stsz) decodes pixel-identically to IVF via rav1d");
      end;

      --  (c) Real H.264 Annex-B (.h264) decode via rusty_h264 + latency benchmark
      T0 := Clock;
      CV.Decode_Video_Frame (H264_B, 1, Buf_A.all, W1, H1, Ok);
      T1 := Clock;
      Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0);
      Put_Line ("  [BENCH] Real rusty_h264 H.264" & Natural'Image (W1) & "x" & Natural'Image (H1)
                & " keyframe decode:" & Natural'Image (Us) & " us");
      Check (Ok and then W1 = 384 and then H1 = 216,
             "Real rusty_h264 decoder decoded 384x216 H.264 Annex-B keyframe cleanly");

      --  (d) Real H.264-in-MP4 (avc1 + avcC SPS/PPS + AVCC->Annex-B!) -> pixel-exact match!
      CV.Decode_Video_Frame (H264_MP, 1, Buf_B.all, W2, H2, Ok);
      declare
         Exact : Boolean := Ok and then W1 = W2 and then H1 = H2;
      begin
         if Exact then
            for I in 0 .. W1 * H1 - 1 loop
               if Buf_A.all (I) /= Buf_B.all (I) then
                  Exact := False;
                  exit;
               end if;
            end loop;
         end if;
         Check (Exact, "Real H.264-in-MP4 (avc1/avcC AVCC->Annex-B) decodes pixel-identically via rusty_h264");
      end;
   end;

   --  5. Audio-Master A/V Sync Clock verification
   declare
      Clk : CV.AV_Clock;
      Dec : CV.Sync_Decision;
   begin
      CV.Reset_Clock (Clk, Speed_Pct => 100);
      CV.Step_Audio_Clock (Clk, Wall_Dt_Ms => 16, Frame_Dt_Ms => 17, Decision => Dec);
      Check (Dec = CV.Sync_Present and then abs Clk.Drift_Ms <= 15,
             "A/V clock locks within +/- 15 ms under steady 60 fps playback");
      --  Push audio clock 40 ms ahead -> video lags -> Sync_Drop
      CV.Step_Audio_Clock (Clk, Wall_Dt_Ms => 40, Frame_Dt_Ms => 17, Decision => Dec);
      Check (Dec = CV.Sync_Drop and then Clk.Dropped_Frames = 1,
             "A/V clock detects >15 ms lag and drops frame to resync");
   end;

   --  6. Lossless PNG frame snapshot (independently verified by Pillow in run.sh!)
   declare
      type PNG_Ptr is access CV.Byte_Array (1 .. 524_288);
      Buf : constant PNG_Ptr := new CV.Byte_Array (1 .. 524_288);
      Len : Natural := 0;
      Ok  : Boolean := False;
   begin
      VM.Grab_Snapshot_PNG (V.Model, Buf.all, Len, Ok);
      Check (Ok and then Len > 1000, "Enterprise frame-grab exports lossless PNG snapshot");
      if Ok then
         Write_Bytes_File ("build/extracted_frame.png", Buf.all (1 .. Len));
      end if;
   end;

   --  7. Screenshot 2: Live rav1d-decoded AV1 clip in video.app + Stats tab (showing rav1d & rusty_h264 credits!)
   declare
      IVF_B   : constant CV.Byte_Array := Read_Bytes_File ("build/sample_av1.ivf");
      Load_Ok : Boolean := False;
      type PNG_Ptr is access CV.Byte_Array (1 .. 524_288);
      PBuf    : constant PNG_Ptr := new CV.Byte_Array (1 .. 524_288);
      PLen    : Natural := 0;
      POk     : Boolean := False;
   begin
      VM.Load_Media_Buffer (V.Model, "pacific-sunset-av1.ivf", IVF_B, Load_Ok);
      Check (Load_Ok and then V.Model.Probe.Format = CV.Fmt_IVF_AV1,
             "Video_Model loads real SVT-AV1 IVF clip live via rav1d");
      V.Model.Sidebar_Tab := VM.Side_Stats;
      UI.Controls.Clear (Map);
      VV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
      Write_PPM ("build/video-stats-sidebar.ppm", W, H, Pixels.all);

      VM.Grab_Snapshot_PNG (V.Model, PBuf.all, PLen, POk);
      Check (POk and then PLen > 1000, "Lossless PNG extracted from live rav1d-decoded AV1 frame");
      if POk then
         Write_Bytes_File ("build/extracted_av1_frame.png", PBuf.all (1 .. PLen));
      end if;
   end;

   --  8. CCL RPC operations (Playback + Enterprise ffprobe / extract-frame / WebVTT)
   declare
      Resp : String (1 .. 2048);
      Len  : Natural := 0;
      Chg  : Boolean := False;
   begin
      Video_CCL.Dispatch (V.Model, "video.probe", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "codec=av01") and then Contains (Resp (1 .. Len), "rav1d"),
             "RPC video.probe reports real AV1 codec and rav1d decoder attribution");

      --  Restore CBV1 timeline for seek/chapter/WebVTT RPC checks
      VV.Initialize (V, Seed_Demo => True);

      Video_CCL.Dispatch (V.Model, "video.subtitles-export", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "WEBVTT") and then Contains (Resp (1 .. Len), "00:14:00.000 -->"),
             "RPC video.subtitles-export converts SRT cues cleanly to WebVTT");

      Video_CCL.Dispatch (V.Model, "video.speed 1.5x", Resp, Len, Chg);
      Check (Chg and then VM.Speed_Pct (V.Model.Speed) = 150, "RPC video.speed sets 1.5x");

      Video_CCL.Dispatch (V.Model, "video.seek 495", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "08:15"), "RPC video.seek jumps to 08:15");

      Video_CCL.Dispatch (V.Model, "video.step", Resp, Len, Chg);
      Check (Chg and then not V.Model.Playing, "RPC video.step pauses and advances single frame");

      Video_CCL.Dispatch (V.Model, "video.extract-frame", Resp, Len, Chg);
      Check (Chg and then Contains (Resp (1 .. Len), "ok png_bytes="),
             "RPC video.extract-frame extracts lossless PNG frame");

      Video_CCL.Dispatch (V.Model, "video.status", Resp, Len, Chg);
      Check (Contains (Resp (1 .. Len), "speed=1.5x") and then Contains (Resp (1 .. Len), "drift_ms="),
             "RPC video.status emits com.cubit-os.video.playback telemetry");
   end;

   --  8b. Partial-damage playback stage tick preserves toolbar pixels identically (zero jitter!)
   declare
      Full     : constant UI.Rect := (0, 0, W, H);
      Stage_R  : UI.Rect;
      Top_Pre  : Unsigned_64 := 0;
      Top_Post : Unsigned_64 := 0;
   begin
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      VV.Render (V, Canvas, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      Stage_R := V.Stage_Area;
      for Y in 0 .. 38 loop
         for X in 0 .. W - 1 loop
            Top_Pre := Top_Pre + Unsigned_64 (Pixels (Y * W + X));
         end loop;
      end loop;
      --  Simulate 30 Hz playback tick clipped strictly to Stage_Area!
      VM.Tick_Playback (V.Model, 33);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      VV.Render (V, UI.With_Repair_Clip (Canvas, Stage_R), UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      for Y in 0 .. 38 loop
         for X in 0 .. W - 1 loop
            Top_Post := Top_Post + Unsigned_64 (Pixels (Y * W + X));
         end loop;
      end loop;
      Check (not UI.Is_Empty (Stage_R)
             and then Stage_R.w < Full.w and then Stage_R.h < Full.h
             and then Top_Post = Top_Pre,
             "30 Hz playback tick clips cleanly to Stage_Area without redrawing toolbar/sidebar");
   end;

   --  9. Full 1120x700 Alloy + Direct Scanline Video Blit benchmark (20 frames)
   V.Model.Sidebar_Tab := VM.Side_Chapters;
   declare
      use Ada.Real_Time;
      T0, T1 : Time;
      Avg_Us : Natural;
   begin
      T0 := Clock;
      for Frame in 1 .. 20 loop
         UI.Controls.Clear (Map);
         VV.Render (V, Canvas, UI_St, Map, (0, 0, W, H), (0, 0, W, H), Colors, Act);
      end loop;
      T1 := Clock;
      Avg_Us := Natural (Float (To_Duration (T1 - T0)) * 1_000_000.0 / 20.0);
      Put_Line ("  [BENCH] Average 1120x700 Video Player full render + frame blit:" & Natural'Image (Avg_Us) & " us");
      Check (Avg_Us < 3000, "Render + scanline video blit latency under 3000 us (hosted software)");
   end;

   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "Video Player hosted tests failed";
   end if;
end Video_Tests;
