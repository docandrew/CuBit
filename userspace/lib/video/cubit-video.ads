------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded, memory-safe pure-Ada Video Demux, Zero-Latency QOI-Video (CBV1)
--  Codec, SRT/WebVTT Subtitle Engine, and Audio-Master A/V Sync Clock
--  (userspace/lib/video/, APP-010.14).
--
--  @description
--  Performs zero filesystem or network I/O by construction so untrusted video
--  containers (MP4/ISO-BMFF, Matroska/WebM EBML, CBV1) execute inside a
--  strictly bounded memory-safe engine (safe enterprise alternative to
--  monolithic C ffmpeg/ffprobe pipelines via CCL RPC & typed streams).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Image;

package CuBit.Video is
   subtype Byte is Interfaces.Unsigned_8;
   type Byte_Array is array (Positive range <>) of Byte;

   MAX_CHAPTERS    : constant := 32;
   MAX_SUBTITLES   : constant := 128;
   MAX_KEYFRAMES   : constant := 256;
   MAX_SUB_TEXT    : constant := 128;
   MAX_CHAP_TITLE  : constant := 64;

   type Container_Format is
     (Fmt_Unknown,
      Fmt_MP4,
      Fmt_MKV_WebM,
      Fmt_CBV1_QOI,
      Fmt_IVF_AV1,
      Fmt_Raw_H264);

   type Sync_Decision is (Sync_Present, Sync_Hold, Sync_Drop);

   type Keyframe_Array is array (1 .. MAX_KEYFRAMES) of Natural;

   type Media_Probe is record
      Valid          : Boolean := False;
      Format         : Container_Format := Fmt_Unknown;
      Codec_FourCC   : String (1 .. 8) := "unknown ";
      Codec_Len      : Natural := 7;
      Width          : Natural := 0;
      Height         : Natural := 0;
      FPS_X10        : Natural := 600; -- e.g., 600 = 60.0 fps
      Duration_Ms    : Interfaces.Unsigned_64 := 0;
      Frame_Count    : Natural := 0;
      Keyframe_Count : Natural := 0;
      Audio_Rate_Hz  : Natural := 48_000;
      Audio_Channels : Natural := 2;
      Bitrate_Kbps   : Natural := 0;
      Has_Audio      : Boolean := True;
      Keyframes      : Keyframe_Array := [others => 0];
   end record;

   type Chapter_Entry is record
      Active   : Boolean := False;
      Start_Ms : Interfaces.Unsigned_64 := 0;
      Title    : String (1 .. MAX_CHAP_TITLE) := [others => ' '];
      Len      : Natural := 0;
   end record;

   type Chapter_Array is array (1 .. MAX_CHAPTERS) of Chapter_Entry;

   type Subtitle_Cue is record
      Active   : Boolean := False;
      Start_Ms : Interfaces.Unsigned_64 := 0;
      End_Ms   : Interfaces.Unsigned_64 := 0;
      Text     : String (1 .. MAX_SUB_TEXT) := [others => ' '];
      Len      : Natural := 0;
   end record;

   type Subtitle_Array is array (1 .. MAX_SUBTITLES) of Subtitle_Cue;

   type Subtitle_Track is record
      Count : Natural := 0;
      Cues  : Subtitle_Array;
   end record;

   --  Audio-master A/V synchronization clock (targets +/- 15 ms lock)
   type AV_Clock is record
      Video_PTS_Ms   : Interfaces.Unsigned_64 := 0;
      Audio_Clock_Ms : Interfaces.Unsigned_64 := 0;
      Drift_Ms       : Integer := 0; -- Video_PTS - Audio_Clock (signed ms)
      Speed_Pct      : Positive := 100; -- 50 .. 200
      Dropped_Frames : Natural := 0;
      Repeated_Frames : Natural := 0;
   end record;

   --  Format detection & ffprobe-style container inspection
   --  (MP4/avc1/av01, IVF/AV1, Raw Annex-B H.264, MKV/WebM, CBV1)
   function Detect_Container (Data : Byte_Array) return Container_Format;
   function Format_Name (F : Container_Format) return String;
   function Codec_Name (P : Media_Probe) return String;
   function Decoder_Backend_Name (P : Media_Probe) return String;

   procedure Probe_Container (Data : Byte_Array; Info : out Media_Probe; Ok : out Boolean);

   --  Nearest keyframe lookup <= Target_Frame (instant O(log N) keyframe seek)
   function Nearest_Keyframe (Info : Media_Probe; Target_Frame : Natural) return Natural;

   --  A/V Sync Clock operations
   procedure Reset_Clock (Clk : out AV_Clock; Speed_Pct : Positive := 100);
   procedure Seek_Clock (Clk : in out AV_Clock; Target_Ms : Interfaces.Unsigned_64);
   procedure Step_Audio_Clock
     (Clk         : in out AV_Clock;
      Wall_Dt_Ms  : Natural;
      Frame_Dt_Ms : Positive;
      Decision    : out Sync_Decision);

   --  SRT & WebVTT subtitle parsing, lookup, and SRT -> WebVTT export
   procedure Parse_Subtitles (Text : String; Track : out Subtitle_Track);
   function Active_Subtitle (Track : Subtitle_Track; PTS_Ms : Interfaces.Unsigned_64) return String;
   function Export_WebVTT (Track : Subtitle_Track) return String;

   --  CuBit Zero-Latency Video (CBV1) — multi-frame QOI container over SPARK CuBit.QOI
   --  with O(1) frame index table for <1 ms seek & decode!
   procedure Encode_CBV1_Single_Start
     (Out_Buf     : out Byte_Array;
      Width       : Positive;
      Height      : Positive;
      FPS_X10     : Positive;
      Frame_Count : Positive;
      Pos         : out Positive;
      Ok          : out Boolean);

   procedure Append_CBV1_Frame
     (Out_Buf    : in out Byte_Array;
      Pos        : in out Positive;
      Frame_Idx  : Positive;
      Frame_RGBA : CuBit.Image.Pixel_Buffer;
      Width      : Positive;
      Height     : Positive;
      Ok         : out Boolean);

   procedure Decode_CBV1_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   --  AV1 IVF (.ivf) demux & pure-Rust `rav1d` (BSD-2) frame decode
   procedure Decode_IVF_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   --  MP4 (ISO BMFF) sample demux & decode:
   --    * avc1 -> avcC SPS/PPS + AVCC-to-Annex-B -> `rusty_h264` (BSD-2)
   --    * av01 -> OBU sample                     -> `rav1d` (BSD-2)
   procedure Decode_MP4_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   --  Raw H.264 Annex-B (.h264/.264) frame decode via `rusty_h264` (BSD-2)
   procedure Decode_H264_Frame
     (Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   --  Auto-dispatch frame decoder across CBV1, IVF/AV1, MP4 (avc1/av01), and raw H.264
   procedure Decode_Video_Frame
     (Data       : Byte_Array;
      Frame_Idx  : Positive;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   --  Extract a decoded frame directly to lossless PNG (enterprise ffmpeg-style frame grab)
   procedure Export_Frame_PNG
     (Pixels  : CuBit.Image.Pixel_Buffer;
      Width   : Positive;
      Height  : Positive;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   function Format_Timestamp_Ms (Ms : Interfaces.Unsigned_64) return String;
   function Format_MMSS (Ms : Interfaces.Unsigned_64) return String;
end CuBit.Video;
