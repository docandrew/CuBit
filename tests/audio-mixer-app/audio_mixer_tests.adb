------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests for Studio Recorder & Live Audio Mixer (audio-mixer.app,
--  APP-010.9): High-Pass 80 Hz & Noise Gate DSP, -5s Retake punch-in, Chapter
--  Markers, lossless 48 kHz WAV export (round-trip via CuBit.Audio_Codecs &
--  Python wave), 10 CCL RPC ops, CuBit.UI.Test_Audit.Layout_Healthy across
--  default & narrow sizes in Light & Dark themes, latency benchmark, and
--  Machined Alloy PNG screenshots.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Audio_Codecs;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Mixer_CCL;
with Mixer_Model;
with Mixer_View;

procedure Audio_Mixer_Tests is
   package UI  renames CuBit.UI;
   package MM  renames Mixer_Model;
   package MV  renames Mixer_View;
   package MC  renames Mixer_CCL;
   package AC  renames CuBit.Audio_Codecs;
   package SIO renames Ada.Streams.Stream_IO;
   package RT  renames Ada.Real_Time;
   package TA  renames CuBit.UI.Test_Audit;

   use type MM.Transport_State, AC.Codec_Status, RT.Time;
   use type Ada.Streams.Stream_Element_Offset;

   Max_W : constant Positive := 1120;
   Max_H : constant Positive := 700;

   type Frame_Buf is array (0 .. Max_W * Max_H - 1) of Unsigned_32;
   type Frame_Buf_Access is access Frame_Buf;
   FB : constant Frame_Buf_Access := new Frame_Buf'(others => 16#FF00_0000#);

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; Cond : Boolean) is
   begin
      if Cond then
         Passed := Passed + 1;
         Ada.Text_IO.Put_Line ("  [PASS] " & Name);
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("  [FAIL] " & Name);
      end if;
   end Check;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Make_Canvas (W, H : Positive) return UI.Canvas is
     ((addr        => FB.all (0)'Address,
       width       => W,
       height      => H,
       pitch       => W * 4,
       clipEnabled => False,
       clip        => (0, 0, W, H),
       others      => <>));

   procedure Save_PPM (Path : String; W, H : Positive) is
      F      : SIO.File_Type;
      S      : SIO.Stream_Access;
      Header : constant String :=
        "P6" & ASCII.LF & Trim_Nat (W) & " " & Trim_Nat (H) & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      for Ch of Header loop
         Ada.Streams.Stream_Element'Write (S, Ada.Streams.Stream_Element (Character'Pos (Ch)));
      end loop;
      for Y in 0 .. H - 1 loop
         declare
            O : Ada.Streams.Stream_Element_Offset := 1;
         begin
            for X in 0 .. W - 1 loop
               declare
                  P : constant Unsigned_32 := FB (Y * W + X);
               begin
                  Row (O)     := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
                  Row (O + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
                  Row (O + 2) := Ada.Streams.Stream_Element (P and 16#FF#);
                  O := O + 3;
               end;
            end loop;
            SIO.Write (F, Row);
         end;
      end loop;
      SIO.Close (F);
   end Save_PPM;

   procedure Save_Bytes (Path : String; Buf : AC.Byte_Array; Len : Natural) is
      F     : SIO.File_Type;
      Chunk : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Len));
   begin
      for I in 1 .. Len loop
         Chunk (Ada.Streams.Stream_Element_Offset (I)) :=
           Ada.Streams.Stream_Element (Buf (Buf'First + I - 1));
      end loop;
      SIO.Create (F, SIO.Out_File, Path);
      SIO.Write (F, Chunk);
      SIO.Close (F);
   end Save_Bytes;

   procedure Render_And_Audit
     (V        : aliased in out MV.View_State;
      W, H     : Positive;
      Colors   : UI.Theme;
      Label    : String;
      Act      : out MV.Host_Action;
      Do_Audit : Boolean := True)
   is
      C      : constant UI.Canvas := Make_Canvas (W, H);
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Tree   : aliased UI.Accessibility.Snapshot;
      Full   : constant UI.Rect := (0, 0, W, H);
      Aud    : TA.Layout_Audit_Result;
   begin
      V.Split_Sized := False;
      UI.Accessibility.Reset (Tree);
      UI.Controls.Attach_Accessibility (Map, Tree'Unchecked_Access);
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      MV.Render (V, C, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      if Do_Audit then
         Aud := TA.Audit_Layout (V.Layout, Map, Tree);
         Check
           ("Layout_Healthy " & Label & " (" & TA.Layout_Audit_Summary (Aud) & ")",
            TA.Healthy (Aud));
      end if;
   end Render_And_Audit;

   function Contains (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         if Haystack (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   type WAV_Buf_Access is access AC.Byte_Array (1 .. 2_097_152);
   WAV_Out : constant WAV_Buf_Access := new AC.Byte_Array (1 .. 2_097_152);
   Dec_PCM : constant MM.PCM_Buf_Access := new AC.PCM_Buffer (0 .. MM.Max_Rec_Frames * 2 - 1);

   M    : MM.Model_State;
   V    : aliased MV.View_State;
   Act  : MV.Host_Action;
   Res  : MC.RPC_Result;
   WLen : Natural := 0;
   WOK  : Boolean := False;
begin
   Ada.Text_IO.Put_Line ("=== Studio Recorder & Mixer (audio-mixer.app, APP-010.9) Hosted Tests ===");

   --  0. Clean startup (Seed_Demo => False): MUST be Rec_Idle, 0 elapsed, 0 VU, valid layout + icons!
   MV.Initialize (V, Seed_Demo => False);
   Check ("Clean default Mixer starts Rec_Idle (NEVER auto-records on launch)",
          V.Model.State = MM.Rec_Idle and then V.Model.Elapsed_Ds = 0
          and then not V.Model.Live_Monitor and then V.Model.Take_Count = 0
          and then V.Model.Channels (1).Peak_Pct = 0
          and then V.Model.Channels (2).Peak_Pct = 0);
   declare
      All_Icons : Boolean := UI.Icons.Is_Loaded (V.Empty_Icon);
   begin
      for K in MV.Small_Icon_Kind loop
         if not UI.Icons.Is_Loaded (V.Small_Icons (K)) then
            All_Icons := False;
         end if;
      end loop;
      for K in MV.Medium_Icon_Kind loop
         if not UI.Icons.Is_Loaded (V.Medium_Icons (K)) then
            All_Icons := False;
         end if;
      end loop;
      Check ("Cached CuBit Isometric icons loaded once at Initialize", All_Icons);
   end;
   MM.Retake_Back_5s (V.Model);
   Check ("Retake_Back_5s while idle/empty stays Rec_Idle (no accidental recording)",
          V.Model.State = MM.Rec_Idle and then V.Model.Elapsed_Ds = 0);

   --  Audit clean idle empty state across Light/Dark & default/narrow sizes
   Render_And_Audit (V, 960, 640, UI.CuBit_Alloy,      "Idle Light 960x640", Act);
   Save_PPM ("build/mixer-idle.ppm", 960, 640);
   Render_And_Audit (V, 960, 640, UI.CuBit_Alloy_Dark, "Idle Dark 960x640", Act);
   Render_And_Audit (V, 720, 480, UI.CuBit_Alloy,      "Idle Light 720x480", Act);
   Render_And_Audit (V, 720, 480, UI.CuBit_Alloy_Dark, "Idle Dark 720x480", Act);

   --  1. Studio initialization
   MM.Initialize (M, Seed_Demo => True);
   Check ("Studio initialized (4 mixer strips, 5 takes, 2 chapter markers, 48 kHz PCM)",
          M.Take_Count = 5 and then M.Marker_Count = 2 and then M.Rec_Frames = 48000 * 3);

   --  2. Voice Cleanup DSP: High-Pass 80 Hz removes DC & Noise Gate silences quiet floor
   declare
      DC_Buf : AC.PCM_Buffer (0 .. 1023) := [others => 4000];
      Quiet  : AC.PCM_Buffer (0 .. 1023) := [others => 80]; -- below -42 dBFS gate floor
   begin
      M.High_Pass_80 := True; M.Noise_Gate := False;
      MM.Apply_Voice_DSP (M, DC_Buf, 512);
      Check ("High-Pass 80 Hz strips DC offset cleanly (<200 from 4000)",
             abs Integer (DC_Buf (1022)) < 200);

      M.High_Pass_80 := False; M.Noise_Gate := True;
      MM.Apply_Voice_DSP (M, Quiet, 512);
      Check ("Noise Gate attenuates quiet room hum below -42 dBFS",
             abs Integer (Quiet (1022)) < 20);
   end;

   --  3. Audiobook Chapter Markers & -5s Retake Punch-In
   MM.Initialize (M, Seed_Demo => True);
   MM.Add_Marker (M, "Ch 3: Hearthfire");
   Check ("Add_Marker appends chapter marker on timeline",
          M.Marker_Count = 3 and then AC.Image (M.Markers (3).Label) = "Ch 3: Hearthfire");
   MM.Retake_Back_5s (M);
   Check ("Retake_Back_5s rewinds 5.0s and trims marker past punch-in cursor",
          M.Elapsed_Ds = 376 and then M.Marker_Count = 2 and then M.State = MM.Rec_Recording);

   --  4. Lossless 48 kHz 16-bit PCM WAV export & CuBit.Audio_Codecs round-trip!
   MM.Initialize (M, Seed_Demo => True);
   MM.Encode_WAV (M, WAV_Out.all, WLen, WOK);
   Check ("Encode_WAV emits valid 48 kHz stereo PCM WAV",
          WOK and then WLen > 192_000);
   Save_Bytes ("build/exported_chapter.wav", WAV_Out.all, WLen);
   declare
      Frames : Natural := 0;
      Info   : AC.Track_Info;
   begin
      AC.Decode_PCM (WAV_Out (1 .. WLen), Dec_PCM.all, Frames, Info);
      Check ("Exported WAV decodes cleanly via CuBit.Audio_Codecs (48000 Hz, 2ch, 144000 frames)",
             Info.Status = AC.OK and then Info.Sample_Rate = 48000
             and then Info.Channels = 2 and then Frames = 48000 * 3
             and then Contains (AC.Image (Info.Title), "Chapter 3"));
   end;

   --  5. CCL RPC Suite (10 ops + typed levels outlet)
   MM.Initialize (M, Seed_Demo => True);
   MC.Dispatch (M, "audio-mixer.list-streams", "", Res);
   Check ("RPC list-streams lists all 4 channels", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "App Audio"));
   MC.Dispatch (M, "audio-mixer.set-volume", "2|92", Res);
   Check ("RPC set-volume updates Mic In to 92%", Res.OK and then M.Channels (2).Volume_Pct = 92);
   MC.Dispatch (M, "audio-mixer.set-mute", "4|off", Res);
   Check ("RPC set-mute unmutes CuBit Amp", Res.OK and then not M.Channels (4).Muted);
   MC.Dispatch (M, "audio-mixer.record-pause", "", Res);
   Check ("RPC record-pause pauses cleanly", Res.OK and then M.State = MM.Rec_Paused);
   MC.Dispatch (M, "audio-mixer.record-start", "", Res);
   Check ("RPC record-start resumes recording", Res.OK and then M.State = MM.Rec_Recording);
   MC.Dispatch (M, "audio-mixer.add-marker", "Ch 3: Fireplace", Res);
   Check ("RPC add-marker drops named marker", Res.OK and then M.Marker_Count = 3);
   MC.Dispatch (M, "audio-mixer.retake", "", Res);
   Check ("RPC retake rewinds 5s", Res.OK and then M.Elapsed_Ds = 376);
   MC.Dispatch (M, "audio-mixer.export-wav", "", Res);
   Check ("RPC export-wav encodes WAV", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "EXPORTED|WAV|48000Hz"));
   MC.Dispatch (M, "audio-mixer.record-stop", "", Res);
   Check ("RPC record-stop stops cleanly", Res.OK and then M.State = MM.Rec_Idle);
   MC.Dispatch (M, "audio-mixer.status", "", Res);
   Check ("RPC status returns levels telemetry", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "MIXER|IDLE|"));

   --  6. Real CuBit.UI Boxes Rendering + Layout_Healthy Audit (Light & Dark, Default & Narrow) + Screenshots
   MV.Initialize (V, Seed_Demo => True);
   Render_And_Audit (V, 1120, 700, UI.CuBit_Alloy,      "Recording Light 1120x700", Act);
   Save_PPM ("build/mixer-recording.ppm", 1120, 700);

   Render_And_Audit (V, 1120, 700, UI.CuBit_Alloy_Dark, "Recording Dark 1120x700", Act);
   Save_PPM ("build/mixer-recording-dark.ppm", 1120, 700);

   Render_And_Audit (V, 960, 640, UI.CuBit_Alloy,       "Recording Light 960x640", Act);
   Render_And_Audit (V, 960, 640, UI.CuBit_Alloy_Dark,  "Recording Dark 960x640", Act);

   Render_And_Audit (V, 720, 480, UI.CuBit_Alloy,       "Recording Light 720x480", Act);
   Save_PPM ("build/mixer-narrow.ppm", 720, 480);
   Render_And_Audit (V, 720, 480, UI.CuBit_Alloy_Dark,  "Recording Dark 720x480", Act);

   --  Mouse wheel over Master channel strip adjusts volume
   declare
      Prev_Vol : constant Natural := V.Model.Channels (1).Volume_Pct;
      SR       : constant UI.Rect := V.Strip_Bounds (1);
      Handled  : Boolean := False;
   begin
      MV.Handle_Wheel (V, SR.x + SR.w / 2, SR.y + SR.h / 2, 1, Handled, Act);
      Check ("Mouse wheel over channel strip adjusts fader level",
             Handled and then V.Model.Channels (1).Volume_Pct = Natural'Min (100, Prev_Vol + 5));
   end;

   --  Retake -5s + new marker + switched to CCL Stream<Audio48k> inlet + Clipping alert check
   MV.Initialize (V, Seed_Demo => True);
   V.Model.Input_Src := MM.Src_CCL_Inlet;
   MM.Retake_Back_5s (V.Model);
   MM.Add_Marker (V.Model, "Ch 3: Punch-In");
   MV.Set_Status (V, "Punched back 5s · Marker: Ch 3: Punch-In");
   Render_And_Audit (V, 1120, 700, UI.CuBit_Alloy, "Retake Light 1120x700", Act);
   Save_PPM ("build/mixer-retake.ppm", 1120, 700);

   --  Benchmark 20 full 1120x700 Alloy frames
   MV.Initialize (V, Seed_Demo => True);
   Render_And_Audit (V, 1120, 700, UI.CuBit_Alloy, "Benchmark warmup", Act, Do_Audit => False);
   declare
      T0     : constant RT.Time := RT.Clock;
      T1     : RT.Time;
      Avg_Us : Natural;
   begin
      for I in 1 .. 20 loop
         Render_And_Audit (V, 1120, 700, UI.CuBit_Alloy, "Bench", Act, Do_Audit => False);
      end loop;
      T1 := RT.Clock;
      Avg_Us := Natural (RT.To_Duration (T1 - T0) * 1_000_000.0) / 20;
      Ada.Text_IO.Put_Line
        ("  [BENCH] Average 1120x700 Studio Recorder & Mixer render:" & Natural'Image (Avg_Us) & " us");
      Check ("Render latency under 3000 us (hosted software)", Avg_Us < 3000);
   end;

   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "audio_mixer_tests failed";
   end if;
end Audio_Mixer_Tests;
