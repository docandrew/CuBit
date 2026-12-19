------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted golden WAV/FLAC/MP3/Ogg Vorbis, .m3u/.pls playlist, Icecast ICY,
--  48 kHz resampler, 10-band EQ DSP, 16-band spectrum analyzer, and hostile
--  input safety tests for userspace/lib/audio (APP-010.10).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Audio_Codecs;

procedure Audio_Codecs_Tests is
   package AC  renames CuBit.Audio_Codecs;
   package SIO renames Ada.Streams.Stream_IO;
   package RT  renames Ada.Real_Time;

   use type AC.Audio_Format, AC.Codec_Status, RT.Time;
   use type Ada.Streams.Stream_Element_Offset;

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

   type Byte_Buf_Access is access AC.Byte_Array (1 .. 512 * 1024);
   type PCM_Buf_Access  is access AC.PCM_Buffer (0 .. 131_071);

   FBuf  : constant Byte_Buf_Access := new AC.Byte_Array (1 .. 512 * 1024);
   PCM1  : constant PCM_Buf_Access  := new AC.PCM_Buffer (0 .. 131_071);
   PCM2  : constant PCM_Buf_Access  := new AC.PCM_Buffer (0 .. 131_071);

   procedure Load_File (Path : String; Len : out Natural) is
      F     : SIO.File_Type;
      Chunk : Ada.Streams.Stream_Element_Array (1 .. 32768);
      Last  : Ada.Streams.Stream_Element_Offset;
      Pos   : Natural := 0;
   begin
      SIO.Open (F, SIO.In_File, Path);
      loop
         SIO.Read (F, Chunk, Last);
         exit when Last = 0;
         for I in 1 .. Last loop
            exit when Pos >= FBuf'Last;
            Pos := Pos + 1;
            FBuf (Pos) := Unsigned_8 (Chunk (I));
         end loop;
         exit when Last < Chunk'Last;
      end loop;
      SIO.Close (F);
      Len := Pos;
   end Load_File;

   Len    : Natural := 0;
   Frames : Natural := 0;
   Out_F  : Natural := 0;
   Info   : AC.Track_Info;
   EQ     : AC.EQ_State;
   Spec   : AC.Spectrum_State;
begin
   Ada.Text_IO.Put_Line ("=== Shared Audio Codec & DSP Library (userspace/lib/audio, APP-010.10) Tests ===");

   --  1. WAV 16-bit stereo PCM exact decode + LIST/INFO metadata
   Load_File ("build/golden.wav", Len);
   AC.Decode_PCM (FBuf (1 .. Len), PCM1.all, Frames, Info);
   Check ("WAV 16-bit stereo decodes cleanly (44100 Hz, 1024 frames)",
          Info.Status = AC.OK and then Info.Format = AC.Fmt_WAV
          and then Info.Sample_Rate = 44100 and then Info.Channels = 2
          and then Frames = 1024);
   Check ("WAV LIST/INFO tags extracted (Title & Artist)",
          AC.Image (Info.Title) = "Eple" and then AC.Image (Info.Artist) = "Royksopp");
   Check ("WAV PCM sample values exact",
          PCM1 (0) = 1200 and then PCM1 (1) = -1200);

   --  2. FLAC lossless stream (STREAMINFO + VORBIS_COMMENT + FIXED/VERBATIM frame)
   Load_File ("build/golden.flac", Len);
   AC.Decode_PCM (FBuf (1 .. Len), PCM1.all, Frames, Info);
   Check ("FLAC metadata & Vorbis Comments extracted cleanly",
          Info.Status = AC.OK and then Info.Format = AC.Fmt_FLAC
          and then Info.Sample_Rate = 44100 and then Info.Channels = 2
          and then AC.Image (Info.Title) = "Veridis Quo"
          and then AC.Image (Info.Artist) = "Daft Punk");
   Check ("FLAC lossless subframe decoded exact PCM (192 frames)",
          Frames = 192 and then PCM1 (0) = 1000 and then PCM1 (1) = -1000
          and then PCM1 (20) = 1010 and then PCM1 (21) = -1010);

   --  3. MP3 ID3v2.3 + MPEG-1 Layer III frame header
   Load_File ("build/golden.mp3", Len);
   AC.Inspect (FBuf (1 .. Len), Info);
   Check ("MP3 ID3v2.3 tags & MPEG-1 Layer III header parsed (44100 Hz, 192 kbps)",
          Info.Status = AC.OK and then Info.Format = AC.Fmt_MP3
          and then Info.Sample_Rate = 44100 and then Info.Bitrate_Kbps = 192
          and then AC.Image (Info.Title) = "Genesis"
          and then AC.Image (Info.Artist) = "Justice");

   --  4. Ogg Vorbis page framing + ID + Comment header
   Load_File ("build/golden.ogg", Len);
   AC.Inspect (FBuf (1 .. Len), Info);
   Check ("Ogg Vorbis ID & Comment headers parsed (48000 Hz, Stereo)",
          Info.Status = AC.OK and then Info.Format = AC.Fmt_OGG_Vorbis
          and then Info.Sample_Rate = 48000 and then Info.Channels = 2
          and then AC.Image (Info.Title) = "Nightcall"
          and then AC.Image (Info.Artist) = "Kavinsky");

   --  5. Playlists (.m3u & .pls) + Icecast ICY headers & StreamTitle
   declare
      M3U_Text : constant String :=
        "#EXTM3U" & ASCII.LF &
        "#EXTINF:345,Daft Punk - Veridis Quo" & ASCII.LF &
        "@home/Music/veridis_quo.flac" & ASCII.LF &
        "#EXTINF:-1,SomaFM Groove Salad" & ASCII.LF &
        "https://ice1.somafm.com/groove-128-mp3" & ASCII.LF;
      PLS_Text : constant String :=
        "[playlist]" & ASCII.LF &
        "File1=https://ice1.somafm.com/defcon-128-mp3" & ASCII.LF &
        "Title1=SomaFM DEF CON Radio" & ASCII.LF &
        "Length1=-1" & ASCII.LF &
        "NumberOfEntries=1" & ASCII.LF;
      Items : AC.Playlist_Array;
      Cnt   : Natural := 0;
   begin
      AC.Parse_M3U (M3U_Text, Items, Cnt);
      Check ("Parse_M3U extracts local track & live stream",
             Cnt = 2 and then AC.Image (Items (1).Title) = "Daft Punk - Veridis Quo"
             and then Items (1).Duration_Sec = 345
             and then Items (2).Duration_Sec = -1);
      AC.Parse_PLS (PLS_Text, Items, Cnt);
      Check ("Parse_PLS extracts SHOUTcast station",
             Cnt = 1 and then AC.Image (Items (1).Title) = "SomaFM DEF CON Radio");
   end;

   declare
      ICY_Hdr : constant String :=
        "ICY 200 OK" & ASCII.CR & ASCII.LF &
        "icy-name:SomaFM Groove Salad" & ASCII.CR & ASCII.LF &
        "icy-genre:Ambient Downtempo" & ASCII.CR & ASCII.LF &
        "icy-br:128" & ASCII.CR & ASCII.LF &
        "icy-metaint:16000" & ASCII.CR & ASCII.LF &
        "content-type:audio/mpeg" & ASCII.CR & ASCII.LF;
      HInfo : AC.ICY_Header_Info;
      Art, Tit : AC.Text_64;
      Found : Boolean := False;
   begin
      AC.Parse_ICY_Headers (ICY_Hdr, HInfo);
      Check ("Parse_ICY_Headers extracts station, bitrate & metaint",
             AC.Image (HInfo.Station_Name) = "SomaFM Groove Salad"
             and then HInfo.Bitrate_Kbps = 128 and then HInfo.Meta_Int = 16000);
      AC.Parse_ICY_Stream_Title ("StreamTitle='Tycho - Awake';StreamUrl='';", Art, Tit, Found);
      Check ("Parse_ICY_Stream_Title splits Artist & Title cleanly",
             Found and then AC.Image (Art) = "Tycho" and then AC.Image (Tit) = "Awake");
   end;

   --  6. 44.1 kHz -> 48 kHz linear stereo resampler
   Load_File ("build/golden.wav", Len);
   AC.Decode_PCM (FBuf (1 .. Len), PCM1.all, Frames, Info);
   AC.Resample_Stereo (PCM1.all, Frames, 44100, PCM2.all, 48000, Out_F);
   Check ("Resample_Stereo converts 1024 frames @44.1kHz -> ~1114 frames @48kHz",
          Out_F in 1110 .. 1118);

   --  7. 10-Band EQ DSP + Volume/Balance + 16-Band Spectrum Analyzer
   declare
      Low_Wave : AC.PCM_Buffer (0 .. 1023);
      Flat_Sum : Unsigned_64 := 0;
      Bass_Sum : Unsigned_64 := 0;
   begin
      --  True bass wave (~150 Hz at 48 kHz: period = 320 samples)
      for F in 0 .. 511 loop
         declare
            P : constant Integer := (F mod 320);
            V : constant Integer_16 := Integer_16 ((if P < 160 then P * 60 - 4800 else (320 - P) * 60 - 4800));
         begin
            Low_Wave (F * 2) := V;
            Low_Wave (F * 2 + 1) := V;
         end;
      end loop;
      AC.Reset_EQ (EQ);
      PCM1.all (0 .. 1023) := Low_Wave;
      AC.Process_EQ_And_Gain (EQ, PCM1.all, 512, Volume_Pct => 100, Balance => 50);
      for I in 0 .. 1023 loop
         Flat_Sum := Flat_Sum + Unsigned_64 (abs Integer_32 (PCM1 (I)));
      end loop;

      AC.Reset_EQ (EQ);
      AC.Load_Preset (EQ, AC.Preset_Bass_Boost);
      PCM2.all (0 .. 1023) := Low_Wave;
      AC.Process_EQ_And_Gain (EQ, PCM2.all, 512, Volume_Pct => 100, Balance => 50);
      for I in 0 .. 1023 loop
         Bass_Sum := Bass_Sum + Unsigned_64 (abs Integer_32 (PCM2 (I)));
      end loop;
      Check ("EQ Bass Boost measurably amplifies low-frequency audio vs Flat",
             Bass_Sum > (Flat_Sum * 15) / 10);

      AC.Analyze_Spectrum (Spec, PCM2.all, 512);
      Check ("16-Band Spectrum Analyzer detects live energy & peak hold",
             Spec.Peak_L > 10 and then Spec.Bars (1) > 5 and then Spec.Peaks (1) >= Spec.Bars (1));
   end;

   --  8. Hostile / truncated input safety
   declare
      Junk : constant AC.Byte_Array (1 .. 12) := [16#66#, 16#4C#, 16#61#, 16#43#, 0, 0, 0, 5, 1, 2, 3, 4];
      Bad  : AC.Track_Info;
   begin
      AC.Decode_PCM (Junk, PCM1.all, Frames, Bad);
      Check ("Hostile/truncated FLAC rejected safely with 0 frames",
             Bad.Status /= AC.OK and then Frames = 0);
   end;

   --  9. Real-time DSP benchmark (1024 stereo frames = 21.3 ms audio budget!)
   declare
      T0 : constant RT.Time := RT.Clock;
      T1 : RT.Time;
      Avg_Us : Natural;
   begin
      for K in 1 .. 50 loop
         AC.Process_EQ_And_Gain (EQ, PCM1.all, 1024, 82, 50);
         AC.Analyze_Spectrum (Spec, PCM1.all, 512);
      end loop;
      T1 := RT.Clock;
      Avg_Us := Natural (RT.To_Duration (T1 - T0) * 1_000_000.0) / 50;
      Ada.Text_IO.Put_Line ("  [BENCH] 1024-frame EQ + 16-band Spectrum DSP: " & Natural'Image (Avg_Us) & " us");
      Check ("Real-time audio DSP well under 2000 us (<10% of 21.3 ms frame budget)", Avg_Us < 2000);
   end;

   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error with "audio_codecs_tests failed";
   end if;
end Audio_Codecs_Tests;
