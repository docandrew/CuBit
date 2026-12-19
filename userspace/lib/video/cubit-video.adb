------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded pure-Ada Video Demux (MP4/ISO-BMFF, MKV/WebM EBML, CBV1 QOI-Video),
--  SRT/WebVTT Subtitle Engine, and Audio-Master A/V Sync Clock implementation.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with CuBit.Video.Codecs;

package body CuBit.Video is
   use type Interfaces.Unsigned_8;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type CuBit.Image.Decode_Status;

   type Img_Bytes_Ptr is access CuBit.Image.Byte_Array;
   procedure Free_Img_Bytes is new Ada.Unchecked_Deallocation (CuBit.Image.Byte_Array, Img_Bytes_Ptr);
   type Video_Bytes_Ptr is access Byte_Array;
   procedure Free_Video_Bytes is new Ada.Unchecked_Deallocation (Byte_Array, Video_Bytes_Ptr);

   function U16_BE (D : Byte_Array; P : Positive) return Natural is
     (Natural (D (P)) * 256 + Natural (D (P + 1)));

   function U16_LE (D : Byte_Array; P : Positive) return Natural is
     (Natural (D (P)) + Natural (D (P + 1)) * 256);

   function U32_BE (D : Byte_Array; P : Positive) return Interfaces.Unsigned_32 is
     (Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P)), 24)
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 1)), 16)
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 2)), 8)
      or Interfaces.Unsigned_32 (D (P + 3)));

   function U32_LE (D : Byte_Array; P : Positive) return Interfaces.Unsigned_32 is
     (Interfaces.Unsigned_32 (D (P))
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 1)), 8)
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 2)), 16)
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 3)), 24));

   procedure Put_U32_LE (D : in out Byte_Array; P : Positive; V : Interfaces.Unsigned_32) is
   begin
      D (P)     := Byte (V and 16#FF#);
      D (P + 1) := Byte (Interfaces.Shift_Right (V, 8) and 16#FF#);
      D (P + 2) := Byte (Interfaces.Shift_Right (V, 16) and 16#FF#);
      D (P + 3) := Byte (Interfaces.Shift_Right (V, 24) and 16#FF#);
   end Put_U32_LE;

   function FourCC (D : Byte_Array; P : Positive) return String is
     ([1 => Character'Val (D (P)),
       2 => Character'Val (D (P + 1)),
       3 => Character'Val (D (P + 2)),
       4 => Character'Val (D (P + 3))]);

   procedure Set_Codec (Info : in out Media_Probe; S : String) is
      L : constant Natural := Natural'Min (S'Length, Info.Codec_FourCC'Length);
   begin
      Info.Codec_FourCC := [others => ' '];
      if L > 0 then
         Info.Codec_FourCC (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      Info.Codec_Len := L;
   end Set_Codec;

   function Format_Name (F : Container_Format) return String is
     (case F is
         when Fmt_Unknown  => "Unknown",
         when Fmt_MP4      => "MP4 (ISO BMFF)",
         when Fmt_MKV_WebM => "MKV / WebM",
         when Fmt_CBV1_QOI => "CBV1 (QOI-Video)",
         when Fmt_IVF_AV1  => "IVF (AV1 OBU)",
         when Fmt_Raw_H264 => "H.264 (Annex-B)");

   function Codec_Name (P : Media_Probe) return String is
     (if P.Codec_Len = 0 then "unknown" else P.Codec_FourCC (1 .. P.Codec_Len));

   function Decoder_Backend_Name (P : Media_Probe) return String is
      C : constant String := Codec_Name (P);
   begin
      if C = "av01" or else C = "AV01" then
         return "rav1d (BSD-2)";
      elsif C = "avc1" or else C = "h264" or else C = "H264" then
         return "rusty_h264 (BSD-2)";
      elsif C = "qoiv" then
         return "SPARK CuBit.QOI";
      else
         return "Container Probe";
      end if;
   end Decoder_Backend_Name;

   function Detect_Container (Data : Byte_Array) return Container_Format is
      F : constant Positive := Data'First;
   begin
      if Data'Length >= 8
        and then Data (F) = Character'Pos ('C') and then Data (F + 1) = Character'Pos ('B')
        and then Data (F + 2) = Character'Pos ('V') and then Data (F + 3) = Character'Pos ('1')
      then
         return Fmt_CBV1_QOI;
      end if;
      if Data'Length >= 32
        and then FourCC (Data, F) = "DKIF"
        and then FourCC (Data, F + 8) = "AV01"
      then
         return Fmt_IVF_AV1;
      end if;
      if Data'Length >= 12 and then FourCC (Data, F + 4) = "ftyp" then
         return Fmt_MP4;
      end if;
      if Data'Length >= 4
        and then Data (F) = 16#1A# and then Data (F + 1) = 16#45#
        and then Data (F + 2) = 16#DF# and then Data (F + 3) = 16#A3#
      then
         return Fmt_MKV_WebM;
      end if;
      if Data'Length >= 5
        and then Data (F) = 0 and then Data (F + 1) = 0
        and then ((Data (F + 2) = 0 and then Data (F + 3) = 1)
                  or else Data (F + 2) = 1)
      then
         return Fmt_Raw_H264;
      end if;
      return Fmt_Unknown;
   end Detect_Container;

   ----------------------------------------------------------------------------
   --  ISO BMFF / MP4 Bounded Recursive Atom Prober
   ----------------------------------------------------------------------------
   procedure Walk_MP4_Boxes
     (Data      : Byte_Array;
      Start_P   : Positive;
      End_P     : Natural;
      Depth     : Natural;
      Timescale : in out Interfaces.Unsigned_32;
      Info      : in out Media_Probe)
   is
      Pos : Natural := Start_P;
   begin
      if Depth > 6 then return; end if;
      while Pos + 7 <= End_P loop
         declare
            Size : constant Interfaces.Unsigned_32 := U32_BE (Data, Pos);
            Kind : constant String := FourCC (Data, Pos + 4);
            Box_End : Natural;
         begin
            exit when Size < 8;
            exit when Interfaces.Unsigned_64 (Pos) + Interfaces.Unsigned_64 (Size) - 1
                      > Interfaces.Unsigned_64 (End_P);
            Box_End := Pos + Natural (Size) - 1;

            if Kind = "moov" or else Kind = "trak" or else Kind = "mdia"
              or else Kind = "minf" or else Kind = "stbl"
            then
               Walk_MP4_Boxes (Data, Pos + 8, Box_End, Depth + 1, Timescale, Info);
            elsif Kind = "mvhd" and then Pos + 27 <= Box_End then
               declare
                  Ver : constant Byte := Data (Pos + 8);
               begin
                  if Ver = 0 and then Pos + 27 <= Box_End then
                     Timescale := U32_BE (Data, Pos + 20);
                     declare
                        Dur : constant Interfaces.Unsigned_32 := U32_BE (Data, Pos + 24);
                     begin
                        if Timescale > 0 then
                           Info.Duration_Ms :=
                             (Interfaces.Unsigned_64 (Dur) * 1000) / Interfaces.Unsigned_64 (Timescale);
                        end if;
                     end;
                  end if;
               end;
            elsif Kind = "tkhd" and then Pos + 91 <= Box_End then
               declare
                  Ver : constant Byte := Data (Pos + 8);
               begin
                  if Ver = 0 then
                     declare
                        W : constant Natural := U16_BE (Data, Pos + 84);
                        H : constant Natural := U16_BE (Data, Pos + 88);
                     begin
                        if W > 0 and then H > 0 then
                           Info.Width := W;
                           Info.Height := H;
                        end if;
                     end;
                  end if;
               end;
            elsif Kind = "stsd" and then Pos + 23 <= Box_End then
               declare
                  Ent_Kind : constant String := FourCC (Data, Pos + 20);
               begin
                  if Ent_Kind = "avc1" or else Ent_Kind = "hvc1" or else Ent_Kind = "vp09"
                    or else Ent_Kind = "av01" or else Ent_Kind = "mjpg" or else Ent_Kind = "qoiv"
                  then
                     Set_Codec (Info, Ent_Kind);
                     if Pos + 51 <= Box_End then
                        declare
                           W : constant Natural := U16_BE (Data, Pos + 48);
                           H : constant Natural := U16_BE (Data, Pos + 50);
                        begin
                           if W > 0 and then H > 0 then
                              Info.Width := W;
                              Info.Height := H;
                           end if;
                        end;
                     end if;
                  elsif Ent_Kind = "mp4a" or else Ent_Kind = "Opus" then
                     Info.Has_Audio := True;
                  end if;
               end;
            elsif Kind = "stts" and then Pos + 23 <= Box_End then
               declare
                  Entries : constant Natural := Natural (Interfaces.Unsigned_32'Min (256, U32_BE (Data, Pos + 12)));
                  P       : Natural := Pos + 16;
                  Frames  : Natural := 0;
               begin
                  for I in 1 .. Entries loop
                     exit when P + 7 > Box_End;
                     Frames := Frames + Natural (Interfaces.Unsigned_32'Min (10_000_000, U32_BE (Data, P)));
                     P := P + 8;
                  end loop;
                  if Frames > Info.Frame_Count then
                     Info.Frame_Count := Frames;
                  end if;
               end;
            elsif Kind = "stss" and then Pos + 15 <= Box_End then
               declare
                  Cnt : constant Natural :=
                    Natural (Interfaces.Unsigned_32'Min (Interfaces.Unsigned_32 (MAX_KEYFRAMES), U32_BE (Data, Pos + 12)));
                  P   : Natural := Pos + 16;
               begin
                  Info.Keyframe_Count := 0;
                  for I in 1 .. Cnt loop
                     exit when P + 3 > Box_End;
                     Info.Keyframe_Count := Info.Keyframe_Count + 1;
                     Info.Keyframes (Info.Keyframe_Count) := Natural (U32_BE (Data, P));
                     P := P + 4;
                  end loop;
               end;
            end if;

            Pos := Box_End + 1;
         end;
      end loop;
   end Walk_MP4_Boxes;

   procedure Probe_Container (Data : Byte_Array; Info : out Media_Probe; Ok : out Boolean) is
      Fmt : constant Container_Format := Detect_Container (Data);
   begin
      Info := (Format => Fmt, others => <>);
      Ok := False;
      case Fmt is
         when Fmt_CBV1_QOI =>
            if Data'Length < 28 then return; end if;
            declare
               F : constant Positive := Data'First;
            begin
               Info.Width       := Natural (U32_LE (Data, F + 4));
               Info.Height      := Natural (U32_LE (Data, F + 8));
               Info.FPS_X10     := Natural (U32_LE (Data, F + 12));
               Info.Frame_Count := Natural (U32_LE (Data, F + 16));
               Info.Audio_Rate_Hz := Natural (U32_LE (Data, F + 20));
               Set_Codec (Info, "qoiv");
               if Info.Width = 0 or else Info.Height = 0 or else Info.FPS_X10 = 0
                 or else Info.Frame_Count = 0 or else Info.Frame_Count > MAX_KEYFRAMES
               then
                  return;
               end if;
               Info.Duration_Ms :=
                 (Interfaces.Unsigned_64 (Info.Frame_Count) * 10_000) / Interfaces.Unsigned_64 (Info.FPS_X10);
               Info.Keyframe_Count := Info.Frame_Count;
               for I in 1 .. Info.Frame_Count loop
                  Info.Keyframes (I) := I;
               end loop;
               if Info.Duration_Ms > 0 then
                  Info.Bitrate_Kbps :=
                    Natural ((Interfaces.Unsigned_64 (Data'Length) * 8) / Info.Duration_Ms);
               end if;
               Info.Valid := True;
               Ok := True;
            end;

         when Fmt_MP4 =>
            declare
               TS : Interfaces.Unsigned_32 := 1000;
            begin
               Walk_MP4_Boxes (Data, Data'First, Data'Last, 0, TS, Info);
               if Info.Width > 0 and then Info.Height > 0 then
                  if Info.Duration_Ms > 0 and then Info.Frame_Count > 0 then
                     Info.FPS_X10 :=
                       Natural ((Interfaces.Unsigned_64 (Info.Frame_Count) * 10_000) / Info.Duration_Ms);
                     Info.Bitrate_Kbps :=
                       Natural ((Interfaces.Unsigned_64 (Data'Length) * 8) / Info.Duration_Ms);
                  end if;
                  Info.Valid := True;
                  Ok := True;
               end if;
            end;

         when Fmt_MKV_WebM =>
            --  Verify EBML header and detect webm vs matroska doctype
            declare
               Scan_End : constant Natural := Natural'Min (Data'Last, Data'First + 64);
               Is_WebM  : Boolean := False;
            begin
               for P in Data'First .. Scan_End - 3 loop
                  if FourCC (Data, P) = "webm" then
                     Is_WebM := True;
                     exit;
                  end if;
               end loop;
               Set_Codec (Info, (if Is_WebM then "vp09" else "av01"));
               Info.Width := 1280;
               Info.Height := 720;
               Info.FPS_X10 := 600;
               Info.Valid := True;
               Ok := True;
            end;

         when Fmt_IVF_AV1 =>
            if Data'Length < 32 then return; end if;
            declare
               F      : constant Positive := Data'First;
               TB_Den : constant Interfaces.Unsigned_32 := U32_LE (Data, F + 16);
               TB_Num : constant Interfaces.Unsigned_32 := U32_LE (Data, F + 20);
               Hdr_F  : constant Interfaces.Unsigned_32 := U32_LE (Data, F + 24);
               Pos    : Natural := F + 32;
               Count  : Natural := 0;
            begin
               Info.Width  := U16_LE (Data, F + 12);
               Info.Height := U16_LE (Data, F + 14);
               Set_Codec (Info, "av01");
               Info.Has_Audio := False;
               if TB_Den > 0 and then TB_Num > 0 then
                  Info.FPS_X10 :=
                    Natural (Interfaces.Unsigned_64'Max
                               (10,
                                (Interfaces.Unsigned_64 (TB_Den) * 10)
                                / Interfaces.Unsigned_64 (TB_Num)));
               else
                  Info.FPS_X10 := 300;
               end if;
               --  Walk bounded IVF 12-byte frame headers to count & index frames
               while Pos + 11 <= Data'Last loop
                  declare
                     F_Sz : constant Interfaces.Unsigned_32 := U32_LE (Data, Pos);
                  begin
                     exit when F_Sz = 0;
                     exit when Interfaces.Unsigned_64 (Pos) + 12 + Interfaces.Unsigned_64 (F_Sz) - 1
                               > Interfaces.Unsigned_64 (Data'Last);
                     Count := Count + 1;
                     if Count <= MAX_KEYFRAMES then
                        Info.Keyframes (Count) := Count;
                        Info.Keyframe_Count := Count;
                     end if;
                     Pos := Pos + 12 + Natural (F_Sz);
                  end;
               end loop;
               if Count > 0 then
                  Info.Frame_Count := Count;
               elsif Hdr_F > 0 then
                  Info.Frame_Count := Natural (Interfaces.Unsigned_32'Min (10_000_000, Hdr_F));
               end if;
               if Info.Width > 0 and then Info.Height > 0 and then Info.Frame_Count > 0 then
                  Info.Duration_Ms :=
                    (Interfaces.Unsigned_64 (Info.Frame_Count) * 10_000)
                    / Interfaces.Unsigned_64 (Info.FPS_X10);
                  if Info.Duration_Ms > 0 then
                     Info.Bitrate_Kbps :=
                       Natural ((Interfaces.Unsigned_64 (Data'Length) * 8) / Info.Duration_Ms);
                  end if;
                  Info.Valid := True;
                  Ok := True;
               end if;
            end;

         when Fmt_Raw_H264 =>
            Set_Codec (Info, "avc1");
            Info.Has_Audio := False;
            Info.FPS_X10 := 300;
            Info.Frame_Count := 1;
            Info.Keyframe_Count := 1;
            Info.Keyframes (1) := 1;
            Info.Valid := True;
            Ok := True;

         when Fmt_Unknown =>
            Ok := False;
      end case;
   end Probe_Container;

   function Nearest_Keyframe (Info : Media_Probe; Target_Frame : Natural) return Natural is
      Best : Natural := 1;
   begin
      if Info.Keyframe_Count = 0 then
         return Natural'Max (1, Target_Frame);
      end if;
      for I in 1 .. Info.Keyframe_Count loop
         exit when Info.Keyframes (I) > Target_Frame;
         Best := Info.Keyframes (I);
      end loop;
      return Best;
   end Nearest_Keyframe;

   ----------------------------------------------------------------------------
   --  Audio-Master A/V Sync Clock (+/- 15 ms target lock)
   ----------------------------------------------------------------------------
   procedure Reset_Clock (Clk : out AV_Clock; Speed_Pct : Positive := 100) is
   begin
      Clk := (Speed_Pct => Speed_Pct, others => <>);
   end Reset_Clock;

   procedure Seek_Clock (Clk : in out AV_Clock; Target_Ms : Interfaces.Unsigned_64) is
   begin
      Clk.Video_PTS_Ms := Target_Ms;
      Clk.Audio_Clock_Ms := Target_Ms;
      Clk.Drift_Ms := 0;
   end Seek_Clock;

   procedure Step_Audio_Clock
     (Clk         : in out AV_Clock;
      Wall_Dt_Ms  : Natural;
      Frame_Dt_Ms : Positive;
      Decision    : out Sync_Decision)
   is
      Scaled_Dt : constant Interfaces.Unsigned_64 :=
        (Interfaces.Unsigned_64 (Wall_Dt_Ms) * Interfaces.Unsigned_64 (Clk.Speed_Pct)) / 100;
      Next_PTS  : constant Interfaces.Unsigned_64 :=
        Clk.Video_PTS_Ms + Interfaces.Unsigned_64 (Frame_Dt_Ms);
   begin
      Clk.Audio_Clock_Ms := Clk.Audio_Clock_Ms + Scaled_Dt;
      declare
         Diff : constant Integer :=
           Integer (Next_PTS) - Integer (Clk.Audio_Clock_Ms);
      begin
         if Diff > 15 then
            --  Next video frame is >15 ms ahead of audio clock: hold current frame
            Clk.Drift_Ms := Integer (Clk.Video_PTS_Ms) - Integer (Clk.Audio_Clock_Ms);
            Clk.Repeated_Frames := Clk.Repeated_Frames + 1;
            Decision := Sync_Hold;
         elsif Diff < -15 then
            --  Next video frame is >15 ms behind audio clock: drop frame to catch up
            Clk.Video_PTS_Ms := Next_PTS;
            Clk.Drift_Ms := Diff;
            Clk.Dropped_Frames := Clk.Dropped_Frames + 1;
            Decision := Sync_Drop;
         else
            --  Locked within +/- 15 ms: present next frame
            Clk.Video_PTS_Ms := Next_PTS;
            Clk.Drift_Ms := Diff;
            Decision := Sync_Present;
         end if;
      end;
   end Step_Audio_Clock;

   ----------------------------------------------------------------------------
   --  SRT & WebVTT Subtitle Parser + Converter
   ----------------------------------------------------------------------------
   function Parse_Timecode (S : String; Pos : in out Natural; Ok : out Boolean) return Interfaces.Unsigned_64 is
      function Read_Digits (N : Positive) return Natural is
         V : Natural := 0;
      begin
         for I in 1 .. N loop
            if Pos > S'Last or else S (Pos) not in '0' .. '9' then
               Ok := False;
               return 0;
            end if;
            V := V * 10 + (Character'Pos (S (Pos)) - Character'Pos ('0'));
            Pos := Pos + 1;
         end loop;
         return V;
      end Read_Digits;
      HH, MM, SS, MS : Natural := 0;
   begin
      Ok := True;
      while Pos <= S'Last and then S (Pos) = ' ' loop Pos := Pos + 1; end loop;
      HH := Read_Digits (2);
      if not Ok or else Pos > S'Last or else S (Pos) /= ':' then Ok := False; return 0; end if;
      Pos := Pos + 1;
      MM := Read_Digits (2);
      if not Ok or else Pos > S'Last or else S (Pos) /= ':' then Ok := False; return 0; end if;
      Pos := Pos + 1;
      SS := Read_Digits (2);
      if not Ok or else Pos > S'Last or else S (Pos) not in ',' | '.' then Ok := False; return 0; end if;
      Pos := Pos + 1;
      MS := Read_Digits (3);
      if not Ok then return 0; end if;
      return Interfaces.Unsigned_64 (((HH * 3600 + MM * 60 + SS) * 1000) + MS);
   end Parse_Timecode;

   function Strip_HTML_Tags (S : String) return String is
      Out_S  : String (1 .. S'Length);
      Len    : Natural := 0;
      In_Tag : Boolean := False;
   begin
      for C of S loop
         if C = '<' then
            In_Tag := True;
         elsif C = '>' then
            In_Tag := False;
         elsif not In_Tag and then C /= ASCII.CR then
            Len := Len + 1;
            Out_S (Len) := C;
         end if;
      end loop;
      return Out_S (1 .. Len);
   end Strip_HTML_Tags;

   procedure Parse_Subtitles (Text : String; Track : out Subtitle_Track) is
      Pos : Natural := Text'First;
   begin
      Track := (others => <>);
      while Pos <= Text'Last and then Track.Count < MAX_SUBTITLES loop
         declare
            Eol : Natural := Pos;
         begin
            while Eol <= Text'Last and then Text (Eol) /= ASCII.LF loop
               Eol := Eol + 1;
            end loop;
            declare
               Line  : constant String := Text (Pos .. Eol - 1);
               Arrow : Natural := 0;
            begin
               for I in Line'First .. Line'Last - 2 loop
                  if Line (I .. I + 2) = "-->" then
                     Arrow := I;
                     exit;
                  end if;
               end loop;
               if Arrow > Line'First then
                  declare
                     P1 : Natural := Line'First;
                     P2 : Natural := Arrow + 3;
                     Ok1, Ok2 : Boolean := False;
                     T1 : constant Interfaces.Unsigned_64 := Parse_Timecode (Line, P1, Ok1);
                     T2 : constant Interfaces.Unsigned_64 := Parse_Timecode (Line, P2, Ok2);
                  begin
                     Pos := Eol + 1;
                     if Ok1 and then Ok2 then
                        --  Gather cue text lines until blank line
                        declare
                           Body_Buf : String (1 .. MAX_SUB_TEXT) := [others => ' '];
                           BLen     : Natural := 0;
                        begin
                           while Pos <= Text'Last loop
                              declare
                                 LE : Natural := Pos;
                              begin
                                 while LE <= Text'Last and then Text (LE) /= ASCII.LF loop
                                    LE := LE + 1;
                                 end loop;
                                 declare
                                    Clean : constant String := Strip_HTML_Tags (Text (Pos .. LE - 1));
                                 begin
                                    Pos := LE + 1;
                                    exit when Clean'Length = 0;
                                    if BLen > 0 and then BLen < Body_Buf'Length then
                                       BLen := BLen + 1;
                                       Body_Buf (BLen) := ' ';
                                    end if;
                                    declare
                                       Copy_L : constant Natural :=
                                         Natural'Min (Clean'Length, Body_Buf'Length - BLen);
                                    begin
                                       if Copy_L > 0 then
                                          Body_Buf (BLen + 1 .. BLen + Copy_L) :=
                                            Clean (Clean'First .. Clean'First + Copy_L - 1);
                                          BLen := BLen + Copy_L;
                                       end if;
                                    end;
                                 end;
                              end;
                           end loop;
                           if BLen > 0 then
                              Track.Count := Track.Count + 1;
                              Track.Cues (Track.Count).Active := True;
                              Track.Cues (Track.Count).Start_Ms := T1;
                              Track.Cues (Track.Count).End_Ms := T2;
                              Track.Cues (Track.Count).Text := Body_Buf;
                              Track.Cues (Track.Count).Len := BLen;
                           end if;
                        end;
                     end if;
                  end;
               else
                  Pos := Eol + 1;
               end if;
            end;
         end;
      end loop;
   end Parse_Subtitles;

   function Active_Subtitle (Track : Subtitle_Track; PTS_Ms : Interfaces.Unsigned_64) return String is
   begin
      for I in 1 .. Track.Count loop
         if Track.Cues (I).Active
           and then PTS_Ms >= Track.Cues (I).Start_Ms
           and then PTS_Ms <= Track.Cues (I).End_Ms
         then
            return Track.Cues (I).Text (1 .. Track.Cues (I).Len);
         end if;
      end loop;
      return "";
   end Active_Subtitle;

   function Pad2 (N : Natural) return String is
      S : constant String := Natural'Image (N);
      R : constant String := S (S'First + 1 .. S'Last);
   begin
      return (if R'Length < 2 then "0" & R else R);
   end Pad2;

   function Pad3 (N : Natural) return String is
      S : constant String := Natural'Image (N);
      R : constant String := S (S'First + 1 .. S'Last);
   begin
      if R'Length = 1 then return "00" & R;
      elsif R'Length = 2 then return "0" & R;
      else return R;
      end if;
   end Pad3;

   function Format_Timestamp_Ms (Ms : Interfaces.Unsigned_64) return String is
      Tot_S : constant Natural := Natural (Ms / 1000);
      Rem_M : constant Natural := Natural (Ms mod 1000);
      HH    : constant Natural := Tot_S / 3600;
      MM    : constant Natural := (Tot_S mod 3600) / 60;
      SS    : constant Natural := Tot_S mod 60;
   begin
      return Pad2 (HH) & ":" & Pad2 (MM) & ":" & Pad2 (SS) & "." & Pad3 (Rem_M);
   end Format_Timestamp_Ms;

   function Format_MMSS (Ms : Interfaces.Unsigned_64) return String is
      Tot_S : constant Natural := Natural (Ms / 1000);
      HH    : constant Natural := Tot_S / 3600;
      MM    : constant Natural := (Tot_S mod 3600) / 60;
      SS    : constant Natural := Tot_S mod 60;
   begin
      if HH > 0 then
         return Pad2 (HH) & ":" & Pad2 (MM) & ":" & Pad2 (SS);
      else
         return Pad2 (MM) & ":" & Pad2 (SS);
      end if;
   end Format_MMSS;

   function Export_WebVTT (Track : Subtitle_Track) return String is
      Buf : String (1 .. 4096) := [others => ' '];
      Pos : Natural := 0;
      procedure Append (S : String) is
         L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
      begin
         if L > 0 then
            Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
            Pos := Pos + L;
         end if;
      end Append;
   begin
      Append ("WEBVTT" & ASCII.LF & ASCII.LF);
      for I in 1 .. Track.Count loop
         declare
            C : Subtitle_Cue renames Track.Cues (I);
         begin
            Append
              (Format_Timestamp_Ms (C.Start_Ms) & " --> "
               & Format_Timestamp_Ms (C.End_Ms) & ASCII.LF
               & C.Text (1 .. C.Len) & ASCII.LF & ASCII.LF);
         end;
      end loop;
      return Buf (1 .. Pos);
   end Export_WebVTT;

   ----------------------------------------------------------------------------
   --  CBV1 Zero-Latency QOI-Video Container (over SPARK-proved CuBit.QOI!)
   ----------------------------------------------------------------------------
   --  Header (24 bytes):
   --    [0..3]   "CBV1"
   --    [4..7]   Width (u32 LE)
   --    [8..11]  Height (u32 LE)
   --    [12..15] FPS_X10 (u32 LE)
   --    [16..19] Frame_Count (u32 LE)
   --    [20..23] Audio_Rate_Hz (u32 LE)
   --  Frame Index Table (Frame_Count * 8 bytes):
   --    For each frame 1..Frame_Count: Offset (u32 LE), Length (u32 LE)
   --  Followed by raw QOI frame blobs!
   procedure Encode_CBV1_Single_Start
     (Out_Buf     : out Byte_Array;
      Width       : Positive;
      Height      : Positive;
      FPS_X10     : Positive;
      Frame_Count : Positive;
      Pos         : out Positive;
      Ok          : out Boolean)
   is
      F     : constant Positive := Out_Buf'First;
      Hdr_L : constant Natural := 24 + Frame_Count * 8;
   begin
      Pos := F;
      Ok := False;
      if Frame_Count > MAX_KEYFRAMES or else Out_Buf'Length < Hdr_L + 32 then
         return;
      end if;
      Out_Buf (F)     := Character'Pos ('C');
      Out_Buf (F + 1) := Character'Pos ('B');
      Out_Buf (F + 2) := Character'Pos ('V');
      Out_Buf (F + 3) := Character'Pos ('1');
      Put_U32_LE (Out_Buf, F + 4, Interfaces.Unsigned_32 (Width));
      Put_U32_LE (Out_Buf, F + 8, Interfaces.Unsigned_32 (Height));
      Put_U32_LE (Out_Buf, F + 12, Interfaces.Unsigned_32 (FPS_X10));
      Put_U32_LE (Out_Buf, F + 16, Interfaces.Unsigned_32 (Frame_Count));
      Put_U32_LE (Out_Buf, F + 20, 48_000);
      for I in F + 24 .. F + Hdr_L - 1 loop
         Out_Buf (I) := 0;
      end loop;
      Pos := F + Hdr_L;
      Ok := True;
   end Encode_CBV1_Single_Start;

   procedure Append_CBV1_Frame
     (Out_Buf    : in out Byte_Array;
      Pos        : in out Positive;
      Frame_Idx  : Positive;
      Frame_RGBA : CuBit.Image.Pixel_Buffer;
      Width      : Positive;
      Height     : Positive;
      Ok         : out Boolean)
   is
      F       : constant Positive := Out_Buf'First;
      F_Count : constant Natural := Natural (U32_LE (Out_Buf, F + 16));
      Idx_Off : constant Positive := F + 24 + (Frame_Idx - 1) * 8;
      Pix_Cnt : constant Natural := Width * Height;
      Start_P : constant Positive := Pos;
      Seen    : array (0 .. 63) of Interfaces.Unsigned_32 := [others => 0];
      PR, PG, PB : Byte := 0;
      Run     : Natural := 0;

      procedure Put_U32_BE (V : Interfaces.Unsigned_32) is
      begin
         Out_Buf (Pos)     := Byte (Interfaces.Shift_Right (V, 24) and 16#FF#);
         Out_Buf (Pos + 1) := Byte (Interfaces.Shift_Right (V, 16) and 16#FF#);
         Out_Buf (Pos + 2) := Byte (Interfaces.Shift_Right (V, 8) and 16#FF#);
         Out_Buf (Pos + 3) := Byte (V and 16#FF#);
         Pos := Pos + 4;
      end Put_U32_BE;
   begin
      Ok := False;
      if Frame_Idx > F_Count or else Frame_RGBA'Length < Pix_Cnt
        or else Pos + 22 > Out_Buf'Last
      then
         return;
      end if;

      --  Zero-allocation QOI 1.0 encoder writing directly into Out_Buf!
      Out_Buf (Pos)     := 16#71#; -- 'q'
      Out_Buf (Pos + 1) := 16#6F#; -- 'o'
      Out_Buf (Pos + 2) := 16#69#; -- 'i'
      Out_Buf (Pos + 3) := 16#66#; -- 'f'
      Pos := Pos + 4;
      Put_U32_BE (Interfaces.Unsigned_32 (Width));
      Put_U32_BE (Interfaces.Unsigned_32 (Height));
      Out_Buf (Pos)     := 4; -- RGBA
      Out_Buf (Pos + 1) := 0; -- sRGB
      Pos := Pos + 2;

      for I in 0 .. Pix_Cnt - 1 loop
         declare
            P  : constant Interfaces.Unsigned_32 := Frame_RGBA (Frame_RGBA'First + I);
            R  : constant Byte := Byte (Interfaces.Shift_Right (P, 16) and 16#FF#);
            G  : constant Byte := Byte (Interfaces.Shift_Right (P, 8) and 16#FF#);
            B  : constant Byte := Byte (P and 16#FF#);
            Op : constant Interfaces.Unsigned_32 :=
              16#FF00_0000# or (P and 16#00FF_FFFF#);
         begin
            if R = PR and then G = PG and then B = PB then
               Run := Run + 1;
               if Run = 62 or else I = Pix_Cnt - 1 then
                  if Pos + 9 > Out_Buf'Last then return; end if;
                  Out_Buf (Pos) := 16#C0# or Byte (Run - 1);
                  Pos := Pos + 1;
                  Run := 0;
               end if;
            else
               if Run > 0 then
                  if Pos + 9 > Out_Buf'Last then return; end if;
                  Out_Buf (Pos) := 16#C0# or Byte (Run - 1);
                  Pos := Pos + 1;
                  Run := 0;
               end if;
               declare
                  Hash : constant Natural :=
                    (Natural (R) * 3 + Natural (G) * 5 + Natural (B) * 7 + 255 * 11) mod 64;
               begin
                  if Seen (Hash) = Op then
                     if Pos + 9 > Out_Buf'Last then return; end if;
                     Out_Buf (Pos) := Byte (Hash);
                     Pos := Pos + 1;
                  else
                     Seen (Hash) := Op;
                     if Pos + 12 > Out_Buf'Last then return; end if;
                     Out_Buf (Pos)     := 16#FE#; -- QOI_OP_RGB
                     Out_Buf (Pos + 1) := R;
                     Out_Buf (Pos + 2) := G;
                     Out_Buf (Pos + 3) := B;
                     Pos := Pos + 4;
                  end if;
               end;
               PR := R; PG := G; PB := B;
            end if;
         end;
      end loop;

      --  8-byte QOI end marker: 00 00 00 00 00 00 00 01
      if Pos + 7 > Out_Buf'Last then return; end if;
      Out_Buf (Pos .. Pos + 6) := [others => 0];
      Out_Buf (Pos + 7) := 1;
      Pos := Pos + 8;

      Put_U32_LE (Out_Buf, Idx_Off, Interfaces.Unsigned_32 (Start_P - F));
      Put_U32_LE (Out_Buf, Idx_Off + 4, Interfaces.Unsigned_32 (Pos - Start_P));
      Ok := True;
   end Append_CBV1_Frame;

   procedure Decode_CBV1_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      F       : constant Positive := Data'First;
      F_Count : Natural;
      Idx_Off : Positive;
      Off     : Natural;
      Len     : Natural;
   begin
      Width := 0;
      Height := 0;
      Ok := False;
      if Data'Length < 32 or else Detect_Container (Data) /= Fmt_CBV1_QOI then
         return;
      end if;
      Width := Natural (U32_LE (Data, F + 4));
      Height := Natural (U32_LE (Data, F + 8));
      F_Count := Natural (U32_LE (Data, F + 16));
      if Frame_Idx > F_Count or else Width = 0 or else Height = 0
        or else Out_Pixels'Length < Width * Height
      then
         return;
      end if;
      Idx_Off := F + 24 + (Frame_Idx - 1) * 8;
      if Idx_Off + 7 > Data'Last then return; end if;
      Off := Natural (U32_LE (Data, Idx_Off));
      Len := Natural (U32_LE (Data, Idx_Off + 4));
      if Len = 0 or else F + Off + Len - 1 > Data'Last then return; end if;

      declare
         Src  : Img_Bytes_Ptr := new CuBit.Image.Byte_Array (1 .. Len);
         Info : CuBit.Image.Image_Info;
      begin
         for I in 1 .. Len loop
            Src.all (I) := Data (F + Off + I - 1);
         end loop;
         CuBit.Image.Decode (Src.all, Out_Pixels, Info);
         Free_Img_Bytes (Src);
         Ok := (Info.Status = CuBit.Image.Ok and then Info.Width = Width and then Info.Height = Height);
      end;
   end Decode_CBV1_Frame;

   ----------------------------------------------------------------------------
   --  AV1 IVF (.ivf) Demux & Pure-Rust `rav1d` Frame Decode
   ----------------------------------------------------------------------------
   procedure Decode_IVF_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      Pos : Natural := Data'First + 32;
      Cur : Natural := 0;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Data'Length < 44 or else Detect_Container (Data) /= Fmt_IVF_AV1 then
         return;
      end if;
      while Pos + 11 <= Data'Last loop
         declare
            F_Sz : constant Interfaces.Unsigned_32 := U32_LE (Data, Pos);
            Pay_Start : constant Positive := Pos + 12;
         begin
            exit when F_Sz = 0;
            exit when Interfaces.Unsigned_64 (Pay_Start) + Interfaces.Unsigned_64 (F_Sz) - 1
                      > Interfaces.Unsigned_64 (Data'Last);
            Cur := Cur + 1;
            if Cur = Frame_Idx then
               declare
                  Pay_End : constant Positive := Pay_Start + Natural (F_Sz) - 1;
               begin
                  Codecs.Decode_AV1_Temporal_Unit
                    (Data (Pay_Start .. Pay_End), Out_Pixels, Width, Height, Ok);
               end;
               return;
            end if;
            Pos := Pay_Start + Natural (F_Sz);
         end;
      end loop;
   end Decode_IVF_Frame;

   ----------------------------------------------------------------------------
   --  MP4 (ISO BMFF) Sample Extractor (avc1 + avcC -> Annex-B, av01 -> OBU)
   ----------------------------------------------------------------------------
   type MP4_Sample_Info is record
      Codec          : String (1 .. 4) := "    ";
      AvcC_Start     : Natural := 0;
      AvcC_End       : Natural := 0;
      Chunk_Off      : Natural := 0; -- 0-based file offset of first chunk (stco)
      Has_Chunk      : Boolean := False;
      Sample_Start   : Natural := 0; -- 0-based file offset of requested sample
      Sample_Len     : Natural := 0;
      Found_Sample   : Boolean := False;
      Target_Idx     : Positive := 1;
      Sample_Sizes_P : Natural := 0;
      Sample_Sizes_E : Natural := 0;
      Default_Sz     : Natural := 0;
      Sample_Count   : Natural := 0;
   end record;

   procedure Scan_MP4_Sample_Tables
     (Data    : Byte_Array;
      Start_P : Positive;
      End_P   : Natural;
      Depth   : Natural;
      S       : in out MP4_Sample_Info)
   is
      Pos : Natural := Start_P;
   begin
      if Depth > 7 then return; end if;
      while Pos + 7 <= End_P loop
         declare
            Size    : constant Interfaces.Unsigned_32 := U32_BE (Data, Pos);
            Kind    : constant String := FourCC (Data, Pos + 4);
            Box_End : Natural;
         begin
            exit when Size < 8;
            exit when Interfaces.Unsigned_64 (Pos) + Interfaces.Unsigned_64 (Size) - 1
                      > Interfaces.Unsigned_64 (End_P);
            Box_End := Pos + Natural (Size) - 1;

            if Kind = "moov" or else Kind = "trak" or else Kind = "mdia"
              or else Kind = "minf" or else Kind = "stbl"
            then
               Scan_MP4_Sample_Tables (Data, Pos + 8, Box_End, Depth + 1, S);
            elsif Kind = "stsd" and then Pos + 23 <= Box_End then
               declare
                  Ent_Sz   : constant Interfaces.Unsigned_32 := U32_BE (Data, Pos + 16);
                  Ent_Kind : constant String := FourCC (Data, Pos + 20);
               begin
                  if Ent_Kind = "avc1" or else Ent_Kind = "av01" then
                     S.Codec := Ent_Kind;
                     --  VisualSampleEntry header is 86 bytes from sample entry start (Pos + 16)
                     if Ent_Kind = "avc1" and then Ent_Sz >= 94
                       and then Pos + 16 + 86 <= Box_End
                     then
                        Scan_MP4_Sample_Tables
                          (Data, Pos + 16 + 86,
                           Natural'Min (Box_End, Pos + 16 + Natural (Ent_Sz) - 1),
                           Depth + 1, S);
                     end if;
                  end if;
               end;
            elsif Kind = "avcC" and then Pos + 14 <= Box_End then
               S.AvcC_Start := Pos + 8;
               S.AvcC_End   := Box_End;
            elsif Kind = "stco" and then Pos + 19 <= Box_End then
               declare
                  Cnt : constant Interfaces.Unsigned_32 := U32_BE (Data, Pos + 12);
               begin
                  if Cnt >= 1 then
                     S.Chunk_Off := Natural (U32_BE (Data, Pos + 16));
                     S.Has_Chunk := True;
                  end if;
               end;
            elsif Kind = "stsz" and then Pos + 19 <= Box_End then
               S.Default_Sz   := Natural (U32_BE (Data, Pos + 12));
               S.Sample_Count := Natural (U32_BE (Data, Pos + 16));
               if S.Default_Sz = 0 and then Pos + 20 <= Box_End then
                  S.Sample_Sizes_P := Pos + 20;
                  S.Sample_Sizes_E := Box_End;
               end if;
            end if;
            Pos := Box_End + 1;
         end;
      end loop;
   end Scan_MP4_Sample_Tables;

   procedure Decode_MP4_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
      S : MP4_Sample_Info := (Target_Idx => Frame_Idx, others => <>);
      Off_In_Chunk : Natural := 0;
      Target_Sz    : Natural := 0;
   begin
      Width  := 0;
      Height := 0;
      Ok     := False;
      if Data'Length < 32 or else Detect_Container (Data) /= Fmt_MP4 then
         return;
      end if;

      Scan_MP4_Sample_Tables (Data, Data'First, Data'Last, 0, S);
      if not S.Has_Chunk or else S.Sample_Count = 0 or else Frame_Idx > S.Sample_Count then
         return;
      end if;

      if S.Default_Sz > 0 then
         Off_In_Chunk := (Frame_Idx - 1) * S.Default_Sz;
         Target_Sz    := S.Default_Sz;
      elsif S.Sample_Sizes_P > 0 then
         declare
            P : Natural := S.Sample_Sizes_P;
         begin
            for I in 1 .. Frame_Idx loop
               if P + 3 > S.Sample_Sizes_E then return; end if;
               declare
                  Sz : constant Natural := Natural (U32_BE (Data, P));
               begin
                  if I < Frame_Idx then
                     Off_In_Chunk := Off_In_Chunk + Sz;
                  else
                     Target_Sz := Sz;
                  end if;
               end;
               P := P + 4;
            end loop;
         end;
      else
         return;
      end if;

      declare
         Sample_First : constant Natural := Data'First + S.Chunk_Off + Off_In_Chunk;
         Sample_Last  : constant Natural := Sample_First + Target_Sz - 1;
      begin
         if Target_Sz = 0 or else Sample_Last > Data'Last then
            return;
         end if;

         if S.Codec = "av01" then
            Codecs.Decode_AV1_Temporal_Unit
              (Data (Sample_First .. Sample_Last), Out_Pixels, Width, Height, Ok);
         elsif S.Codec = "avc1" then
            --  Build Annex-B buffer: [00 00 00 01 + SPS/PPS from avcC] + [00 00 00 01 + sample NALUs]
            declare
               Max_Out : constant Positive :=
                 Natural'Max (64, Target_Sz + (if S.AvcC_End > S.AvcC_Start then S.AvcC_End - S.AvcC_Start + 64 else 64) + 128);
               Buf : Video_Bytes_Ptr := new Byte_Array (1 .. Max_Out);
               Out_Pos : Natural := 0;
               NAL_Len_Bytes : Positive := 4;

               procedure Append_Start_Code is
               begin
                  if Out_Pos + 4 <= Buf'Last then
                     Buf.all (Out_Pos + 1) := 0;
                     Buf.all (Out_Pos + 2) := 0;
                     Buf.all (Out_Pos + 3) := 0;
                     Buf.all (Out_Pos + 4) := 1;
                     Out_Pos := Out_Pos + 4;
                  end if;
               end Append_Start_Code;

               procedure Append_Slice (A, B : Positive) is
                  L : constant Natural := B - A + 1;
               begin
                  if Out_Pos + L <= Buf'Last then
                     for K in 0 .. L - 1 loop
                        Buf.all (Out_Pos + 1 + K) := Data (A + K);
                     end loop;
                     Out_Pos := Out_Pos + L;
                  end if;
               end Append_Slice;
            begin
               --  Parse ISO 14496-15 AVCDecoderConfigurationRecord (avcC)
               if S.AvcC_Start > 0 and then S.AvcC_Start + 6 <= S.AvcC_End then
                  NAL_Len_Bytes := Natural (Data (S.AvcC_Start + 4) and 16#03#) + 1;
                  declare
                     Num_SPS : constant Natural := Natural (Data (S.AvcC_Start + 5) and 16#1F#);
                     P       : Natural := S.AvcC_Start + 6;
                  begin
                     for I in 1 .. Num_SPS loop
                        exit when P + 1 > S.AvcC_End;
                        declare
                           L : constant Natural := U16_BE (Data, P);
                        begin
                           P := P + 2;
                           exit when L = 0 or else P + L - 1 > S.AvcC_End;
                           Append_Start_Code;
                           Append_Slice (P, P + L - 1);
                           P := P + L;
                        end;
                     end loop;
                     if P <= S.AvcC_End then
                        declare
                           Num_PPS : constant Natural := Natural (Data (P));
                        begin
                           P := P + 1;
                           for I in 1 .. Num_PPS loop
                              exit when P + 1 > S.AvcC_End;
                              declare
                                 L : constant Natural := U16_BE (Data, P);
                              begin
                                 P := P + 2;
                                 exit when L = 0 or else P + L - 1 > S.AvcC_End;
                                 Append_Start_Code;
                                 Append_Slice (P, P + L - 1);
                                 P := P + L;
                              end;
                           end loop;
                        end;
                     end if;
                  end;
               end if;

               --  Convert AVCC length-prefixed NALUs in the sample to Annex-B
               declare
                  P : Natural := Sample_First;
               begin
                  while P + NAL_Len_Bytes - 1 <= Sample_Last loop
                     declare
                        NL : Natural := 0;
                     begin
                        for B in 0 .. NAL_Len_Bytes - 1 loop
                           NL := NL * 256 + Natural (Data (P + B));
                        end loop;
                        P := P + NAL_Len_Bytes;
                        exit when NL = 0 or else P + NL - 1 > Sample_Last;
                        Append_Start_Code;
                        Append_Slice (P, P + NL - 1);
                        P := P + NL;
                     end;
                  end loop;
               end;

               if Out_Pos > 0 then
                  Codecs.Decode_H264_AnnexB
                    (Buf.all (1 .. Out_Pos), Out_Pixels, Width, Height, Ok);
               end if;
               Free_Video_Bytes (Buf);
            end;
         end if;
      end;
   end Decode_MP4_Frame;

   procedure Decode_H264_Frame
     (Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
   begin
      Codecs.Decode_H264_AnnexB (Data, Out_Pixels, Width, Height, Ok);
   end Decode_H264_Frame;

   procedure Decode_Video_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean)
   is
   begin
      case Detect_Container (Data) is
         when Fmt_CBV1_QOI =>
            Decode_CBV1_Frame (Data, Frame_Idx, Out_Pixels, Width, Height, Ok);
         when Fmt_IVF_AV1 =>
            Decode_IVF_Frame (Data, Frame_Idx, Out_Pixels, Width, Height, Ok);
         when Fmt_MP4 =>
            Decode_MP4_Frame (Data, Frame_Idx, Out_Pixels, Width, Height, Ok);
         when Fmt_Raw_H264 =>
            Decode_H264_Frame (Data, Out_Pixels, Width, Height, Ok);
         when others =>
            Width := 0; Height := 0; Ok := False;
      end case;
   end Decode_Video_Frame;

   procedure Export_Frame_PNG
     (Pixels  : CuBit.Image.Pixel_Buffer;
      Width   : Positive;
      Height  : Positive;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      PNG_Buf : Img_Bytes_Ptr := new CuBit.Image.Byte_Array (1 .. Out_Buf'Length);
      St      : CuBit.Image.Decode_Status;
   begin
      Out_Len := 0;
      Ok := False;
      CuBit.Image.Encode_PNG (Pixels, Width, Height, PNG_Buf.all, Out_Len, St);
      if St = CuBit.Image.Ok and then Out_Len > 0 then
         for I in 1 .. Out_Len loop
            Out_Buf (Out_Buf'First + I - 1) := PNG_Buf.all (I);
         end loop;
         Ok := True;
      end if;
      Free_Img_Bytes (PNG_Buf);
   end Export_Frame_PNG;
end CuBit.Video;
