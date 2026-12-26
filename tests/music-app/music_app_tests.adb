------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests for CuBit.UI.Widgets.Vertical_Slider and CuBit Amp
--  (music.app, APP-010.11): transport, EQ DSP, Internet Radio + ICY metadata,
--  .m3u export, 11 CCL RPC ops, WinAmp hotkeys, render latency benchmark, and
--  real CuBit.UI Alloy PNG screenshots.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Audio_Codecs;
with CuBit.Audio_Codecs.MP3;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Accessibility;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with CuBit.UI.Widgets;
with Music_CCL;
with Music_Model;
with Music_PCM_Ring;
with Music_View;

procedure Music_App_Tests is
   package UI  renames CuBit.UI;
   package MM  renames Music_Model;
   package MPR renames Music_PCM_Ring;
   package MV  renames Music_View;
   package MC  renames Music_CCL;
   package AC  renames CuBit.Audio_Codecs;
   package RT  renames Ada.Real_Time;

   use type MV.Host_Action, MM.Play_Status, AC.Audio_Format, AC.EQ_Preset,
            MPR.Gate_State, RT.Time;
   use type Ada.Streams.Stream_Element_Offset;

   W : constant Positive := 1080;
   H : constant Positive := 710;

   type Frame_Buf is array (0 .. W * H - 1) of Unsigned_32;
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

   function Make_Canvas return UI.Canvas is
     ((addr        => FB.all (0)'Address,
       width       => W,
       height      => H,
       pitch       => W * 4,
       clipEnabled => False,
       clip        => (0, 0, W, H),
       others      => <>));

   procedure Save_PPM_Sized (Path : String; Out_W, Out_H : Positive) is
      package SIO renames Ada.Streams.Stream_IO;
      F      : SIO.File_Type;
      S      : SIO.Stream_Access;
      W_Img  : constant String := Positive'Image (Out_W);
      H_Img  : constant String := Positive'Image (Out_H);
      Header : constant String :=
        "P6" & ASCII.LF
        & W_Img (W_Img'First + 1 .. W_Img'Last) & " "
        & H_Img (H_Img'First + 1 .. H_Img'Last) & ASCII.LF & "255" & ASCII.LF;
      Row    : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Out_W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      S := SIO.Stream (F);
      for Ch of Header loop
         Ada.Streams.Stream_Element'Write (S, Ada.Streams.Stream_Element (Character'Pos (Ch)));
      end loop;
      for Y in 0 .. Out_H - 1 loop
         declare
            O : Ada.Streams.Stream_Element_Offset := 1;
         begin
            for X in 0 .. Out_W - 1 loop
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
   end Save_PPM_Sized;

   procedure Save_PPM (Path : String) is
   begin
      Save_PPM_Sized (Path, W, H);
   end Save_PPM;

   procedure Render_Sized
     (V      : aliased in out MV.View_State;
      RW, RH : Positive;
      Act    : out MV.Host_Action;
      Colors : UI.Theme := UI.Current_Theme)
   is
      C      : constant UI.Canvas :=
        (addr        => FB.all (0)'Address,
         width       => RW,
         height      => RH,
         pitch       => W * 4,
         clipEnabled => False,
         clip        => (0, 0, RW, RH),
         others      => <>);
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Full   : constant UI.Rect := (0, 0, RW, RH);
   begin
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      MV.Render (V, C, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
   end Render_Sized;

   procedure Render_Once
     (V      : aliased in out MV.View_State;
      Act    : out MV.Host_Action;
      Colors : UI.Theme := UI.Current_Theme)
   is
   begin
      Render_Sized (V, W, H, Act, Colors);
   end Render_Once;

   procedure Audit_View
     (V         : aliased in out MV.View_State;
      RW, RH    : Positive;
      Colors    : UI.Theme;
      Tag       : String;
      Use_Modal : Boolean := False)
   is
      C      : constant UI.Canvas :=
        (addr        => FB.all (0)'Address,
         width       => RW,
         height      => RH,
         pitch       => W * 4,
         clipEnabled => False,
         clip        => (0, 0, RW, RH),
         others      => <>);
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      A11y   : aliased UI.Accessibility.Snapshot;
      Full   : constant UI.Rect := (0, 0, RW, RH);
      Act    : MV.Host_Action;
      Res    : UI.Test_Audit.Layout_Audit_Result;
      pragma Warnings (Off, Act);
   begin
      UI.Accessibility.Reset (A11y);
      Map.a11y := A11y'Unchecked_Access;
      UI.Reset_Truncation_Audit (Enable => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      MV.Render (V, C, UI_St, Map, Full, Full, Colors, Act);
      UI.State.Finish_Frame (UI_St);
      if Use_Modal then
         Res := UI.Test_Audit.Audit_Layout (V.Modal_Layout, Map, A11y);
      else
         Res := UI.Test_Audit.Audit_Layout (V.Layout, Map, A11y);
      end if;
      Map.a11y := null;
      Ada.Text_IO.Put_Line
        ("  [AUDIT] Music " & Tag & ": " & UI.Test_Audit.Layout_Audit_Summary (Res));
      UI.Reset_Truncation_Audit (Enable => False);
      Check ("Layout_Healthy " & Tag & " (" & UI.Test_Audit.Layout_Audit_Summary (Res) & ")",
             UI.Test_Audit.Healthy (Res));
   end Audit_View;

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

   M      : MM.Model_State;
   V      : aliased MV.View_State;
   Act    : MV.Host_Action;
   Res    : MC.RPC_Result;
   PCM    : AC.PCM_Buffer (0 .. 1023);
   Frames : Natural := 0;
begin
   Ada.Text_IO.Put_Line ("=== CuBit Amp (music.app, APP-010.11) & Vertical_Slider Hosted Tests ===");

   --  1. Toolkit widget test: CuBit.UI.Widgets.Vertical_Slider pointer drag
   declare
      C      : constant UI.Canvas := Make_Canvas;
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Colors : constant UI.Theme := UI.Current_Theme;
      Box    : constant UI.Rect := (100, 100, 24, 120);
      Val    : Natural := 12;
      WR     : UI.Widget_Result;
   begin
      --  Press near top of vertical slider -> value approaches max (24)
      UI.State.Set_Pointer (UI_St, 112, 106, Down => True, Pressed => True, Released => False);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      UI.Widgets.Vertical_Slider (C, UI_St, Map, 1, Box, Box, Colors, 0, 24, Val, WR);
      UI.State.Finish_Frame (UI_St);
      Check ("Toolkit Vertical_Slider drag near top sets near-max value", Val >= 22);

      --  Drag near bottom of vertical slider -> value approaches min (0)
      UI.State.Set_Pointer (UI_St, 112, 214, Down => True, Pressed => False, Released => False);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      UI.Widgets.Vertical_Slider (C, UI_St, Map, 1, Box, Box, Colors, 0, 24, Val, WR);
      UI.State.Finish_Frame (UI_St);
      Check ("Toolkit Vertical_Slider drag near bottom sets near-min value", Val <= 2);
   end;

   --  2. Model init, playlist, transport, and real-time audio/spectrum step
   MM.Initialize (M, Seed_Demo => True);
   Check ("Demo playlist loaded (12 tracks, 4 Radio Paradise FLAC stations, Veridis Quo active)",
          M.Track_Count = 12 and then M.Station_Count = 4 and then M.Active_Track = 3
          and then AC.Image (M.Tracks (3).Title) = "Veridis Quo");
   MM.Step_Audio (M, 33, PCM, Frames);
   Check ("Step_Audio synthesizes EQ-processed PCM & populates 16-band spectrum",
          Frames > 0 and then M.Spectrum.Peak_L > 0 and then M.Spectrum.Bars (1) > 0);
   MM.Pause (M);
   Check ("Pause transitions cleanly", M.Status = MM.State_Paused);
   MM.Stop (M);
   Check ("Stop resets position to 00:00", M.Status = MM.State_Stopped and then M.Position_Ms = 0);
   MM.Play (M);
   MM.Next_Track (M);
   Check ("Next_Track advances to #4", M.Active_Track = 4);
   MM.Prev_Track (M);
   Check ("Prev_Track returns to #3", M.Active_Track = 3);
   MM.Seek_To_Sec (M, 120);
   Check ("Seek_To_Sec jumps to 02:00", M.Position_Ms = 120_000);

   --  3. Internet Radio tuning + ICY/VorbisComment metadata + .m3u export
   MM.Tune_Station (M, 1);
   Check ("Tune_Station tunes Radio Paradise Main Mix (LIVE FLAC)",
          M.ICY_Connected and then M.Tracks (M.Active_Track).Is_Stream);
   MM.Apply_ICY_Update (M, "StreamTitle='Four Tet - Two Thousand and Seventeen';");
   Check ("Apply_ICY_Update updates live Artist & Title",
          AC.Image (M.Tracks (M.Active_Track).Artist) = "Four Tet"
          and then AC.Image (M.Tracks (M.Active_Track).Title) = "Two Thousand and Seventeen");
   MM.Apply_Stream_Metadata (M, "Khruangbin", "Time (You and I)");
   Check ("Apply_Stream_Metadata updates live VorbisComment Artist & Title",
          AC.Image (M.Tracks (M.Active_Track).Artist) = "Khruangbin"
          and then AC.Image (M.Tracks (M.Active_Track).Title) = "Time (You and I)");
   declare
      M3U : String (1 .. 2048);
      Len : Natural := 0;
   begin
      MM.Export_M3U (M, M3U, Len);
      Check ("Export_M3U emits valid #EXTM3U playlist",
             Len > 60 and then Contains (M3U (1 .. Len), "#EXTM3U")
             and then Contains (M3U (1 .. Len), "radioparadise.com"));
   end;

   --  4. CCL RPC Suite (11 operations + typed outlet)
   MM.Initialize (M, Seed_Demo => True);
   MC.Dispatch (M, "music.now-playing", "", Res);
   Check ("RPC music.now-playing returns active track", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Veridis Quo"));
   MC.Dispatch (M, "music.pause", "", Res);
   Check ("RPC music.pause works", Res.OK and then M.Status = MM.State_Paused);
   MC.Dispatch (M, "music.play", "5", Res);
   Check ("RPC music.play selects #5 (Justice - Genesis)", Res.OK and then M.Active_Track = 5);
   MC.Dispatch (M, "music.next", "", Res);
   Check ("RPC music.next advances to #6", Res.OK and then M.Active_Track = 6);
   MC.Dispatch (M, "music.prev", "", Res);
   Check ("RPC music.prev returns to #5", Res.OK and then M.Active_Track = 5);
   MC.Dispatch (M, "music.seek", "90", Res);
   Check ("RPC music.seek seeks cleanly", Res.OK and then M.Position_Ms = 90_000);
   MC.Dispatch (M, "music.volume", "65", Res);
   Check ("RPC music.volume updates volume", Res.OK and then M.Volume_Pct = 65);
   MC.Dispatch (M, "music.eq", "preset electronic", Res);
   Check ("RPC music.eq loads Electronic preset", Res.OK and then M.EQ.Preset = AC.Preset_Electronic);
   MC.Dispatch (M, "music.stream", "1", Res);
   Check ("RPC music.stream tunes Radio Paradise", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Radio Paradise"));
   MC.Dispatch (M, "music.stream", "icy:StreamTitle='Bonobo - Kiara';", Res);
   Check ("RPC music.stream icy updates live track", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "Bonobo - Kiara"));
   MC.Dispatch (M, "music.playlist", "m3u", Res);
   Check ("RPC music.playlist m3u exports playlist", Res.OK and then Contains (Res.Body_Text (1 .. Res.Body_Len), "#EXTM3U"));
   MC.Dispatch (M, "music.stop", "", Res);
   Check ("RPC music.stop stops playback", Res.OK and then M.Status = MM.State_Stopped);

   --  5. Real CuBit.UI Alloy Rendering + HIG Layout_Healthy Audits + Screenshots
   MV.Initialize (V, Seed_Demo => True);
   declare
      All_Icons : Boolean := True;
   begin
      for K in MV.Small_Icon_Kind loop
         if not UI.Icons.Is_Loaded (V.Small_Icons (K)) then
            All_Icons := False;
         end if;
      end loop;
      for K in MV.Hero_Icon_Kind loop
         if not UI.Icons.Is_Loaded (V.Hero_Icons (K)) then
            All_Icons := False;
         end if;
      end loop;
      Check ("All cached CuBit Isometric stock icons loaded once at Initialize", All_Icons);
   end;
   Audit_View (V, W, H, UI.CuBit_Alloy, "default 1080x710 Light");
   Save_PPM ("build/music-playing.ppm");

   Audit_View (V, W, H, UI.CuBit_Alloy_Dark, "default 1080x710 Dark");
   Save_PPM ("build/music-dark.ppm");

   --  Narrow viewport audit (Light & Dark)
   V.Split_Sized := False;
   Audit_View (V, 740, 520, UI.CuBit_Alloy, "narrow 740x520 Light");
   Save_PPM_Sized ("build/music-narrow.ppm", 740, 520);
   Audit_View (V, 740, 520, UI.CuBit_Alloy_Dark, "narrow 740x520 Dark");

   --  Local Library tab audit (Light default & Dark narrow)
   V.Model.Active_Tab := MM.Tab_Local_Library;
   V.Split_Sized := False;
   Audit_View (V, W, H, UI.CuBit_Alloy, "local-library 1080x710 Light");
   V.Split_Sized := False;
   Audit_View (V, 760, 560, UI.CuBit_Alloy_Dark, "local-library 760x560 Dark");

   --  Muted exception badge audit
   MV.Initialize (V, Seed_Demo => True);
   V.Model.Muted := True;
   Audit_View (V, W, H, UI.CuBit_Alloy, "muted-badge 1080x710 Light");

   --  Live Internet Radio screenshot (Radio Paradise Main Mix + Electronic EQ + LIVE FLAC)
   MV.Initialize (V, Seed_Demo => True);
   MM.Tune_Station (V.Model, 1);
   V.Model.Stream_Live := True;
   MM.Apply_Stream_Metadata (V.Model, "Khruangbin", "Time (You and I)");
   AC.Load_Preset (V.Model.EQ, AC.Preset_Electronic);
   for K in 1 .. 4 loop
      MM.Step_Audio (V.Model, 33, PCM, Frames);
   end loop;
   Audit_View (V, W, H, UI.CuBit_Alloy, "radio-live 1080x710 Light");
   Save_PPM ("build/music-radio.ppm");

   --  WinAmp hotkeys 'E', 'P', and 'W' (Windowshade / Mini Player)!
   MV.Initialize (V, Seed_Demo => True);
   declare
      Hnd  : Boolean := False;
      KAct : MV.Host_Action := MV.Action_None;
   begin
      MV.Handle_Key (V, CuBit.Keys.E, CuBit.Keys.No_Modifiers, Hnd, KAct);
      Check ("WinAmp hotkey 'E' toggles EQ panel cleanly",
             Hnd and then not V.Model.Show_EQ and then V.Model.Show_Playlist
             and then KAct = MV.Action_Layout_Changed);
      Audit_View (V, W, H, UI.CuBit_Alloy, "compact-no-eq 1080x710 Light");
      Save_PPM ("build/music-compact.ppm");

      --  Toggle Playlist off too -> WinAmp Mini Player (900x274)!
      MV.Handle_Key (V, CuBit.Keys.P, CuBit.Keys.No_Modifiers, Hnd, KAct);
      Check ("WinAmp hotkey 'P' toggles Playlist off for Mini Player mode",
             Hnd and then not V.Model.Show_EQ and then not V.Model.Show_Playlist
             and then KAct = MV.Action_Layout_Changed);
      Audit_View (V, MV.MINI_WIDTH, MV.MINI_HEIGHT, UI.CuBit_Alloy, "mini 560x240 Light");
      Save_PPM_Sized ("build/music-mini.ppm", MV.MINI_WIDTH, MV.MINI_HEIGHT);
      Audit_View (V, MV.MINI_WIDTH, MV.MINI_HEIGHT, UI.CuBit_Alloy_Dark, "mini 560x240 Dark");

      --  Volume=100% and Muted must stay on ONE single transport row in Mini Mode
      --  and keep the entire Status Bar inside MINI_HEIGHT (zero wrap or clipping).
      V.Model.Volume_Pct := 100;
      Audit_View (V, MV.MINI_WIDTH, MV.MINI_HEIGHT, UI.CuBit_Alloy, "mini-100pct 560x240 Light");
      declare
         Play_R : constant UI.Rect := CuBit.UI.Boxes.Bounds (V.Layout, 12);
         Vol_R  : constant UI.Rect := CuBit.UI.Boxes.Bounds (V.Layout, 19);
         Stat_R : constant UI.Rect := CuBit.UI.Boxes.Bounds (V.Layout, 28);
      begin
         Check ("Mini Mode Volume=100% keeps sliders on single transport row",
                abs (Integer (Vol_R.y) - Integer (Play_R.y)) <= 6);
         Check ("Mini Mode Status Bar fits fully inside MINI_HEIGHT with zero clipping",
                Stat_R.h >= 20 and then Stat_R.y + Stat_R.h <= MV.MINI_HEIGHT);
      end;
      V.Model.Muted := True;
      Audit_View (V, MV.MINI_WIDTH, MV.MINI_HEIGHT, UI.CuBit_Alloy, "mini-muted 560x240 Light");
      V.Model.Muted := False;
      V.Model.Volume_Pct := 82;

      --  Hotkey 'W' expands right back from Mini Player to full deck!
      MV.Handle_Key (V, CuBit.Keys.W, CuBit.Keys.No_Modifiers, Hnd, KAct);
      Check ("WinAmp hotkey 'W' restores full deck from Mini Player",
             Hnd and then V.Model.Show_EQ and then V.Model.Show_Playlist
             and then KAct = MV.Action_Layout_Changed);
      --  Hotkey 'W' again collapses both EQ & Playlist in one keypress!
      MV.Handle_Key (V, CuBit.Keys.W, CuBit.Keys.No_Modifiers, Hnd, KAct);
      Check ("WinAmp hotkey 'W' collapses directly to Mini Player",
             Hnd and then not V.Model.Show_EQ and then not V.Model.Show_Playlist);
   end;

   --  5b. Warm 48 kHz synth PCM buffer sizing (33 ms tick -> 1584 stereo frames, non-zero amplitude)
   declare
      Big_PCM  : AC.PCM_Buffer (0 .. 4095);
      F_Out    : Natural := 0;
      Non_Zero : Natural := 0;
   begin
      MM.Initialize (M, Seed_Demo => True);
      MM.Step_Audio (M, 33, Big_PCM, F_Out);
      for I in 0 .. F_Out * 2 - 1 loop
         if Big_PCM (I) /= 0 then
            Non_Zero := Non_Zero + 1;
         end if;
      end loop;
      Check ("33 ms Step_Audio emits full 1584 stereo frames (48 kHz) with live audio",
             F_Out = 1584 and then Non_Zero > 1000);
   end;

   --  5c. Phase-continuous 44.1 kHz -> 48.0 kHz Stream_Resampler continuity test
   declare
      RS      : AC.Stream_Resampler;
      Src_PCM : AC.PCM_Buffer (0 .. 881);   -- 441 stereo frames = 10 ms @ 44.1 kHz
      Out_PCM : AC.PCM_Buffer (0 .. 1023);
      Out_F   : Natural := 0;
   begin
      AC.Resampler_Reset (RS);
      for F in 0 .. 440 loop
         Src_PCM (F * 2)     := Integer_16 (F * 20);
         Src_PCM (F * 2 + 1) := Integer_16 (-(F * 20));
      end loop;
      AC.Resample_Stereo_Stream (RS, Src_PCM, 441, 44_100, Out_PCM, 48_000, Out_F);
      Check ("Stream_Resampler 44.1k->48k produces expected ~480 stereo frames cleanly",
             Out_F in 478 .. 482 and then Out_PCM (0) = 0 and then Out_PCM ((Out_F - 1) * 2) > 8000);
   end;

   --  5d. Pure-Rust nanomp3-core MP3 decoder + CCL Radio Asset + Config round-trip + Add Modal!
   Check ("Pure-Rust #![no_std] MP3 decoder (nanomp3-core) linked and active",
          AC.MP3.Has_MP3_Decoder);
   declare
      Junk   : constant AC.Byte_Array (1 .. 256) := [others => 16#55#];
      MP_PCM : AC.PCM_Buffer (0 .. AC.MP3.Max_Frame_Samples - 1);
      Used, Fr, Ch, SR, BR : Natural := 0;
   begin
      AC.MP3.Reset;
      AC.MP3.Decode_Frame (Junk, MP_PCM, Used, Fr, Ch, SR, BR);
      Check ("MP3 Decode_Frame handles non-MP3 input safely (0 frames, bounded consume)",
             Fr = 0 and then Used <= Junk'Length);
   end;

   declare
      package SIO renames Ada.Streams.Stream_IO;
      F      : SIO.File_Type;
      Len    : Natural := 0;
      Loaded : Natural := 0;
      FLAC_N : Natural := 0;
      MP3_N  : Natural := 0;
      CCL_Out : String (1 .. 4096);
      CCL_Len : Natural := 0;
      RT_Cnt  : Natural := 0;
      Added, Removed : Boolean := False;
      Imp_N   : Natural := 0;
   begin
      SIO.Open (F, SIO.In_File, "../../assets/radio/stations.ccl");
      Len := Natural (SIO.Size (F));
      declare
         Raw : String (1 .. Len);
         S   : constant SIO.Stream_Access := SIO.Stream (F);
      begin
         for I in Raw'Range loop
            Character'Read (S, Raw (I));
         end loop;
         SIO.Close (F);
         MM.Initialize (M, Seed_Demo => False);
         Check ("Clean default model has 0 hardcoded stations (loaded from Config / CCL asset)",
                M.Station_Count = 0);
         MM.Parse_Stations_CCL (M, Raw, Replace => True, Loaded_Count => Loaded);
      end;
      for I in 1 .. M.Station_Count loop
         if M.Stations (I).Format = AC.Fmt_FLAC then
            FLAC_N := FLAC_N + 1;
         elsif M.Stations (I).Format = AC.Fmt_MP3 then
            MP3_N := MP3_N + 1;
         end if;
      end loop;
      Check ("assets/radio/stations.ccl parsed cleanly (11 stations: 5 FLAC + 6 SomaFM MP3)",
             Loaded = 11 and then M.Station_Count = 11 and then FLAC_N = 5 and then MP3_N = 6);

      MM.Format_Stations_CCL (M, CCL_Out, CCL_Len);
      Check ("Format_Stations_CCL fits cleanly inside 4096-byte Config value",
             CCL_Len > 400 and then CCL_Len <= 4096);
      MM.Parse_Stations_CCL (M, CCL_Out (1 .. CCL_Len), Replace => True, Loaded_Count => RT_Cnt);
      Check ("Config CCL round-trip preserves all 11 stations losslessly",
             RT_Cnt = 11 and then M.Station_Count = 11);

      MM.Add_Custom_Station (M, "Bad HTTP", "Test", "http://insecure.example/stream.mp3", Added);
      Check ("Add_Custom_Station rejects non-HTTPS URLs fail-closed", not Added);
      MM.Add_Custom_Station (M, "SomaFM - Lush", "Dream Pop", "https://ice1.somafm.com/lush-128-mp3", Added);
      Check ("Add_Custom_Station adds valid HTTPS MP3 station",
             Added and then M.Station_Count = 12 and then M.Stations (12).Format = AC.Fmt_MP3);
      MM.Add_Custom_Station (M, "Dup Lush", "Dream Pop", "https://ice1.somafm.com/lush-128-mp3", Added);
      Check ("Add_Custom_Station deduplicates identical URLs", not Added and then M.Station_Count = 12);

      MM.Remove_Station (M, 12, Removed);
      Check ("Remove_Station removes custom station cleanly", Removed and then M.Station_Count = 11);

      MM.Import_Stations_Text
        (M,
         "#EXTM3U" & ASCII.LF &
         "#EXTINF:-1,SomaFM - Cliqhop" & ASCII.LF &
         "https://ice1.somafm.com/cliqhop-256-mp3" & ASCII.LF,
         Imp_N);
      Check ("Import_Stations_Text imports .m3u stations cleanly",
             Imp_N = 1 and then M.Station_Count = 12);
   end;

   --  5e. Add Radio Station modal functional & control-map validity test
   declare
      C      : constant UI.Canvas := Make_Canvas;
      UI_St  : UI.State.UI_State;
      Map    : UI.Controls.Control_Map;
      Full   : constant UI.Rect := (0, 0, W, H);
      Colors : constant UI.Theme := UI.Current_Theme;
      Hnd    : Boolean := False;
      MAct   : MV.Host_Action := MV.Action_None;
   begin
      MV.Initialize (V, Seed_Demo => True);
      V.Add_Open := True;
      V.Add_Focus := MV.Field_Name;
      Audit_View (V, W, H, UI.CuBit_Alloy, "add-station-modal 1080x710 Light", Use_Modal => True);
      Save_PPM ("build/music-add-station.ppm");
      Audit_View (V, 760, 560, UI.CuBit_Alloy_Dark, "add-station-modal 760x560 Dark", Use_Modal => True);

      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Map);
      MV.Render (V, C, UI_St, Map, Full, Full, Colors, MAct);
      UI.State.Finish_Frame (UI_St);
      Check ("Add Radio Station modal renders with valid control map (zero ID conflicts)",
             UI.Controls.Is_Valid (Map));

      MV.Handle_Text (V, "SomaFM - Lush", Hnd, MAct);
      MV.Handle_Key (V, CuBit.Keys.Tab, CuBit.Keys.No_Modifiers, Hnd, MAct);
      MV.Handle_Text (V, "Sensuous Vocals", Hnd, MAct);
      MV.Handle_Key (V, CuBit.Keys.Tab, CuBit.Keys.No_Modifiers, Hnd, MAct);
      MV.Handle_Text (V, "ice1.somafm.com/lush-128-mp3", Hnd, MAct);
      MV.Handle_Key (V, CuBit.Keys.Enter, CuBit.Keys.No_Modifiers, Hnd, MAct);
      Check ("Add Radio Station modal accepts Tab/text/Enter and emits Action_Stations_Changed",
             not V.Add_Open and then MAct = MV.Action_Stations_Changed
             and then V.Model.Station_Count = 5);
   end;

   --  5f. R3 Pre-Buffer Gate, Stall Tolerance, Ring Capacity & Wraparound (Music_PCM_Ring)
   declare
      type Ring_Access is access MPR.Ring_Buffer;
      Ring    : constant Ring_Access := new MPR.Ring_Buffer;
      In_Buf  : MPR.Sample_Array (0 .. 4_096 * 2 - 1) := [others => 0];
      Out_Buf : MPR.Sample_Array (0 .. 4_096 * 2 - 1) := [others => 0];
      Pushed  : MPR.Frame_Count := 0;
      Popped  : MPR.Frame_Count := 0;

      function Expected_L (Seq : Unsigned_32) return Integer_16 is
        (Integer_16 (Integer (Seq mod 30_000) - 15_000));

      function Expected_R (Seq : Unsigned_32) return Integer_16 is
        (Integer_16 (15_000 - Integer (Seq mod 30_000)));

      procedure Fill_Batch (Start_Seq : Unsigned_32; Count : Natural) is
      begin
         for K in 0 .. Count - 1 loop
            declare
               S : constant Unsigned_32 := Start_Seq + Unsigned_32 (K);
            begin
               In_Buf (K * 2)     := Expected_L (S);
               In_Buf (K * 2 + 1) := Expected_R (S);
            end;
         end loop;
      end Fill_Batch;

      function Verify_Batch
        (Buf       : MPR.Sample_Array;
         Start_Seq : Unsigned_32;
         Count     : Natural) return Boolean
      is
      begin
         for K in 0 .. Count - 1 loop
            declare
               S : constant Unsigned_32 := Start_Seq + Unsigned_32 (K);
            begin
               if Buf (K * 2) /= Expected_L (S)
                 or else Buf (K * 2 + 1) /= Expected_R (S)
               then
                  return False;
               end if;
            end;
         end loop;
         return True;
      end Verify_Batch;

      Seq_Write  : Unsigned_32 := 0;
      Seq_Read   : Unsigned_32 := 0;
      Gate_OK    : Boolean := True;
      Stall_OK   : Boolean := True;
      Wrap_OK    : Boolean := True;
      U32_Wrap_OK : Boolean := True;
   begin
      MPR.Reset (Ring.all, New_Gen => 1);
      Check ("Music_PCM_Ring configures 262,144-frame ring (~5.461 s) and 72,000-frame prebuffer (1.500 s)",
             MPR.Free_Frames (Ring.all) = 262_144
             and then MPR.Slot_For (MPR.PCM_RING_FRAMES) = 0
             and then MPR.Slot_For (MPR.PREBUFFER_FRAMES) = 72_000
             and then MPR.Frames_To_Ms (MPR.PREBUFFER_FRAMES) = 1_500
             and then MPR.Frames_To_Ms (MPR.PCM_RING_FRAMES) = 5_461);

      --  (a) Pre-buffer gate: stays Buffering (< 72,000) with 0 frames emitted
      for I in 1 .. 71 loop
         Fill_Batch (Seq_Write, 1_000);
         MPR.Push (Ring.all, In_Buf, 1_000, Pushed);
         Seq_Write := Seq_Write + Unsigned_32 (Pushed);
         MPR.Pop (Ring.all, Out_Buf, 512, Popped);
         if Pushed /= 1_000 or else Popped /= 0 or else MPR.Gate (Ring.all) /= MPR.Buffering then
            Gate_OK := False;
         end if;
      end loop;
      Fill_Batch (Seq_Write, 999);
      MPR.Push (Ring.all, In_Buf, 999, Pushed);
      Seq_Write := Seq_Write + Unsigned_32 (Pushed);
      MPR.Pop (Ring.all, Out_Buf, 512, Popped);
      Check ("Pre-buffer gate keeps consumer in Buffering (0 emitted, 0 underruns) at 71,999 frames",
             Gate_OK and then Popped = 0 and then MPR.Gate (Ring.all) = MPR.Buffering
             and then MPR.Buffered_Frames (Ring.all) = 71_999
             and then MPR.Underruns (Ring.all) = 0);

      --  Push final 1 frame -> reaches 72,000 (1,500 ms) and opens Live gate
      Fill_Batch (Seq_Write, 1);
      MPR.Push (Ring.all, In_Buf, 1, Pushed);
      Seq_Write := Seq_Write + Unsigned_32 (Pushed);
      Check ("Pre-buffer gate opens Live state at exact 72,000-frame (1,500 ms) watermark",
             Pushed = 1 and then MPR.Gate (Ring.all) = MPR.Live
             and then MPR.Buffered_Frames (Ring.all) = 72_000
             and then MPR.Buffered_Ms (Ring.all) = 1_500);
      MPR.Pop (Ring.all, Out_Buf, 512, Popped);
      Seq_Read := Seq_Read + Unsigned_32 (Popped);
      Check ("Consumer pops valid PCM frames immediately once Live gate opens",
             Popped = 512 and then Seq_Read = 512
             and then Verify_Batch (Out_Buf, 0, 512));

      --  (b) Transient stall tolerance: >= 1,200 ms (60,000 frames @ 48 kHz) producer pause
      MPR.Reset (Ring.all, New_Gen => 2);
      Seq_Write := 0;
      Seq_Read  := 0;
      for I in 1 .. 18 loop
         Fill_Batch (Seq_Write, 4_000);
         MPR.Push (Ring.all, In_Buf, 4_000, Pushed);
         Seq_Write := Seq_Write + Unsigned_32 (Pushed);
      end loop;
      --  Producer pauses for 1,250 ms = 125 ticks x 480 frames (60,000 frames >= 57,600)
      for Tick in 1 .. 125 loop
         MPR.Pop (Ring.all, Out_Buf, 480, Popped);
         if Popped /= 480
           or else MPR.Gate (Ring.all) /= MPR.Live
           or else MPR.Underruns (Ring.all) /= 0
           or else not Verify_Batch (Out_Buf, Seq_Read, 480)
         then
            Stall_OK := False;
            exit;
         end if;
         Seq_Read := Seq_Read + 480;
      end loop;
      Check ("Transient stall tolerance: 1,250 ms (60,000 frames) producer pause has 0 underruns and intact PCM",
             Stall_OK and then MPR.Buffered_Frames (Ring.all) = 12_000
             and then MPR.Buffered_Ms (Ring.all) = 250
             and then MPR.Gate (Ring.all) = MPR.Live
             and then MPR.Underruns (Ring.all) = 0);

      --  Draining past empty triggers clean underrun & re-enters Buffering
      for Tick in 1 .. 25 loop
         MPR.Pop (Ring.all, Out_Buf, 480, Popped);
         if Popped /= 480 or else not Verify_Batch (Out_Buf, Seq_Read, 480) then
            Stall_OK := False;
         end if;
         Seq_Read := Seq_Read + 480;
      end loop;
      MPR.Pop (Ring.all, Out_Buf, 480, Popped);
      Check ("Exhausting ring records underrun cleanly and re-enters Buffering (0 emitted)",
             Stall_OK and then Popped = 0 and then MPR.Gate (Ring.all) = MPR.Buffering
             and then MPR.Underruns (Ring.all) = 1);

      --  (c) Full 262,144-frame capacity, overflow backpressure, and multi-wraparound
      MPR.Reset (Ring.all, New_Gen => 3);
      Seq_Write := 0;
      Seq_Read  := 0;
      for I in 1 .. 64 loop
         Fill_Batch (Seq_Write, 4_096);
         MPR.Push (Ring.all, In_Buf, 4_096, Pushed);
         Seq_Write := Seq_Write + Unsigned_32 (Pushed);
         if Pushed /= 4_096 then
            Wrap_OK := False;
         end if;
      end loop;
      Check ("Ring fills to exact 262,144-frame capacity and reports 5,461 ms",
             Wrap_OK and then MPR.Buffered_Frames (Ring.all) = 262_144
             and then MPR.Free_Frames (Ring.all) = 0
             and then MPR.Buffered_Ms (Ring.all) = 5_461);

      Fill_Batch (Seq_Write, 1_000);
      MPR.Push (Ring.all, In_Buf, 1_000, Pushed);
      Check ("Push saturates at 0 frames when full without overwriting unread audio",
             Pushed = 0 and then MPR.Buffered_Frames (Ring.all) = 262_144);

      --  Drain half, then push/pop > 3x capacity (800,000+ frames) across multiple wraparounds
      for I in 1 .. 32 loop
         MPR.Pop (Ring.all, Out_Buf, 4_096, Popped);
         if Popped /= 4_096 or else not Verify_Batch (Out_Buf, Seq_Read, 4_096) then
            Wrap_OK := False;
         end if;
         Seq_Read := Seq_Read + 4_096;
      end loop;
      for Cycle in 1 .. 400 loop
         Fill_Batch (Seq_Write, 2_048);
         MPR.Push (Ring.all, In_Buf, 2_048, Pushed);
         if Pushed /= 2_048 then
            Wrap_OK := False;
         end if;
         Seq_Write := Seq_Write + 2_048;

         MPR.Pop (Ring.all, Out_Buf, 2_048, Popped);
         if Popped /= 2_048 or else not Verify_Batch (Out_Buf, Seq_Read, 2_048) then
            Wrap_OK := False;
         end if;
         Seq_Read := Seq_Read + 2_048;
      end loop;
      Check ("Multi-wraparound (> 1,000,000 frames) preserves exact stereo sample ordering with 0 underruns",
             Wrap_OK and then MPR.Buffered_Frames (Ring.all) = 131_072
             and then MPR.Underruns (Ring.all) = 0);

      --  Unsigned_32 index rollover across 2**32 boundary
      MPR.Reset (Ring.all, New_Gen => 4);
      Ring.Write_Idx := 16#FFFF_F000#;
      Ring.Read_Idx  := 16#FFFF_F000#;
      Seq_Write := 0;
      Seq_Read  := 0;
      for I in 1 .. 20 loop
         Fill_Batch (Seq_Write, 4_096);
         MPR.Push (Ring.all, In_Buf, 4_096, Pushed);
         Seq_Write := Seq_Write + Unsigned_32 (Pushed);
         if Pushed /= 4_096 then
            U32_Wrap_OK := False;
         end if;
      end loop;
      for I in 1 .. 20 loop
         MPR.Pop (Ring.all, Out_Buf, 4_096, Popped);
         if Popped /= 4_096 or else not Verify_Batch (Out_Buf, Seq_Read, 4_096) then
            U32_Wrap_OK := False;
         end if;
         Seq_Read := Seq_Read + 4_096;
      end loop;
      Check ("Unsigned_32 index rollover across 2**32 boundary preserves FIFO integrity",
             U32_Wrap_OK and then MPR.Buffered_Frames (Ring.all) = 0
             and then Ring.Write_Idx = Ring.Read_Idx
             and then MPR.Underruns (Ring.all) = 0);

      --  Generation reset clears stale buffered frames and resets gate
      Fill_Batch (0, 4_096);
      MPR.Push (Ring.all, In_Buf, 4_096, Pushed);
      MPR.Reset (Ring.all, New_Gen => 5);
      MPR.Pop (Ring.all, Out_Buf, 512, Popped);
      Check ("Generation Reset clears buffered frames, resets gate to Buffering, and bumps Gen",
             MPR.Generation (Ring.all) = 5
             and then MPR.Buffered_Frames (Ring.all) = 0
             and then MPR.Buffered_Ms (Ring.all) = 0
             and then MPR.Gate (Ring.all) = MPR.Buffering
             and then Popped = 0
             and then MPR.Underruns (Ring.all) = 0);
   end;

   --  Benchmark 20 full 1080x710 Alloy frames with 11 Vertical_Sliders + Spectrum + Table
   MV.Initialize (V, Seed_Demo => True);
   Render_Once (V, Act);
   declare
      T0 : constant RT.Time := RT.Clock;
      T1 : RT.Time;
      Avg_Us : Natural;
   begin
      for I in 1 .. 20 loop
         Render_Once (V, Act);
      end loop;
      T1 := RT.Clock;
      Avg_Us := Natural (RT.To_Duration (T1 - T0) * 1_000_000.0) / 20;
      Ada.Text_IO.Put_Line ("  [BENCH] Average 1080x710 full CuBit Amp render: " & Natural'Image (Avg_Us) & " us");
      Check ("Render latency under 3000 us (hosted software)", Avg_Us < 3000);
   end;

   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "music_app_tests failed";
   end if;
end Music_App_Tests;
