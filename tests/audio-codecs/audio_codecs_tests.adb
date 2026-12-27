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

   --  8b. Embedded album artwork (ID3v2.3 APIC + UTF-16 TIT2, and FLAC PICTURE)
   declare
      --  ID3v2.3 header (10) + UTF-16LE TIT2 "Hi" (10 + 7 = 17) + APIC JPEG (10 + 18 = 28) = 55 bytes
      --  Tag size = 45 (0x2D)
      ID3 : constant AC.Byte_Array (1 .. 59) :=
        [Character'Pos ('I'), Character'Pos ('D'), Character'Pos ('3'), 3, 0, 0, 0, 0, 0, 45,
         --  TIT2 frame: len=7, enc=1 (UTF-16 BOM FF FE), 'H', 0, 'i', 0
         Character'Pos ('T'), Character'Pos ('I'), Character'Pos ('T'), Character'Pos ('2'),
         0, 0, 0, 7, 0, 0, 1, 16#FF#, 16#FE#, Character'Pos ('H'), 0, Character'Pos ('i'), 0,
         --  APIC frame: len=18, enc=0 (1), "image/jpeg\0" (11), type=3 (1), desc="\0" (1), JPEG magic (4)
         Character'Pos ('A'), Character'Pos ('P'), Character'Pos ('I'), Character'Pos ('C'),
         0, 0, 0, 18, 0, 0, 0,
         Character'Pos ('i'), Character'Pos ('m'), Character'Pos ('a'), Character'Pos ('g'),
         Character'Pos ('e'), Character'Pos ('/'), Character'Pos ('j'), Character'Pos ('p'),
         Character'Pos ('e'), Character'Pos ('g'), 0, 3, 0,
         16#FF#, 16#D8#, 16#FF#, 16#E0#,
         --  4-byte MPEG-1 L3 frame header after tag (44100 Hz, 128 kbps)
         16#FF#, 16#FB#, 16#90#, 16#00#];
      TInfo : AC.Track_Info;
      Img_S, Img_L : Natural;
      Found : Boolean;

      --  FLAC METADATA_BLOCK_PICTURE (type 6, last=1): len = 4+4+9+4+0+16+4+8 = 49
      FLAC_Pic : constant AC.Byte_Array (1 .. 57) :=
        [Character'Pos ('f'), Character'Pos ('L'), Character'Pos ('a'), Character'Pos ('C'),
         16#86#, 0, 0, 49,
         0, 0, 0, 3, -- front cover
         0, 0, 0, 9, -- mime "image/png"
         Character'Pos ('i'), Character'Pos ('m'), Character'Pos ('a'), Character'Pos ('g'),
         Character'Pos ('e'), Character'Pos ('/'), Character'Pos ('p'), Character'Pos ('n'),
         Character'Pos ('g'),
         0, 0, 0, 0, -- empty desc
         0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 24, 0, 0, 0, 0, -- 1x1x24
         0, 0, 0, 8, -- 8-byte PNG header
         16#89#, 16#50#, 16#4E#, 16#47#, 16#0D#, 16#0A#, 16#1A#, 16#0A#];
   begin
      Check ("ID3v2_Tag_Bytes reports exact 55-byte tag size", AC.ID3v2_Tag_Bytes (ID3) = 55);
      AC.Inspect (ID3, TInfo);
      Check ("ID3v2.3 UTF-16LE TIT2 decoded cleanly", AC.Image (TInfo.Title) = "Hi");
      AC.Extract_Artwork (ID3, Img_S, Img_L, Found);
      Check ("ID3v2.3 APIC JPEG extracted cleanly",
             Found and then Img_L = 4 and then ID3 (Img_S) = 16#FF# and then ID3 (Img_S + 1) = 16#D8#);
      AC.Extract_Artwork (FLAC_Pic, Img_S, Img_L, Found);
      Check ("FLAC METADATA_BLOCK_PICTURE PNG extracted cleanly",
             Found and then Img_L = 8 and then FLAC_Pic (Img_S) = 16#89# and then FLAC_Pic (Img_S + 1) = 16#50#);

      --  Inspect_MP3_Frames CBR (128 kbps, 3,200,000 bytes -> 200 sec) and Xing VBR (7650 frames @ 44.1 kHz -> 199 sec)
      declare
         CBR_Fr : constant AC.Byte_Array (1 .. 4) := [16#FF#, 16#FB#, 16#90#, 16#00#];
         VBR_Fr : AC.Byte_Array (1 .. 64) := [others => 0];
         SR, Ch, BR, Dur : Natural := 0;
         OK_M : Boolean := False;
      begin
         AC.Inspect_MP3_Frames (CBR_Fr, 3_200_000, SR, Ch, BR, Dur, OK_M);
         Check ("Inspect_MP3_Frames computes CBR duration (200s @ 128 kbps)",
                OK_M and then SR = 44_100 and then BR = 128 and then Dur = 200);
         VBR_Fr (1 .. 4) := [16#FF#, 16#FB#, 16#90#, 16#00#];
         --  Xing at offset 1 + 4 + 32 = 37 (MPEG-1 stereo)
         VBR_Fr (37 .. 40) := [Character'Pos ('X'), Character'Pos ('i'), Character'Pos ('n'), Character'Pos ('g')];
         VBR_Fr (44) := 1; -- frames flag
         VBR_Fr (45 .. 48) := [0, 0, 16#1D#, 16#E2#]; -- 7650 frames * 1152 / 44100 = 199 s
         AC.Inspect_MP3_Frames (VBR_Fr, 4_000_000, SR, Ch, BR, Dur, OK_M);
         Check ("Inspect_MP3_Frames parses Xing VBR duration (199s)",
                OK_M and then SR = 44_100 and then Ch = 2 and then Dur = 199);
      end;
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
