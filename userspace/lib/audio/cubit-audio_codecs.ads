------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared Streaming Audio Codec, Tag/Metadata, Playlist (.m3u/.pls), Icecast
--  ICY Stream Metadata, 48 kHz Resampler, 10-Band WinAmp Graphic EQ DSP, and
--  16-Band Spectrum Analyzer library (userspace/lib/audio, APP-010.10).
--
--  Pure Ada 2022, zero libm, zero per-frame heap allocation; suitable for
--  CuBit bare-metal userspace and mixer.svc's 48 kHz S16LE ring buffers.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Audio_Codecs is
   type Byte_Array is array (Positive range <>) of Unsigned_8;
   type PCM_Buffer is array (Natural range <>) of Integer_16; -- interleaved stereo L, R

   type Audio_Format is
     (Fmt_Unknown,
      Fmt_WAV,
      Fmt_FLAC,
      Fmt_MP3,
      Fmt_OGG_Vorbis,
      Fmt_ICY_Stream);

   type Codec_Status is
     (OK,
      Unknown_Format,
      Corrupt_Data,
      Unsupported_Feature,
      Truncated,
      Buffer_Too_Small);

   type Text_64 is record
      Data : String (1 .. 64) := [others => ' '];
      Len  : Natural range 0 .. 64 := 0;
   end record;

   type Text_128 is record
      Data : String (1 .. 128) := [others => ' '];
      Len  : Natural range 0 .. 128 := 0;
   end record;

   function Image (T : Text_64) return String is (T.Data (1 .. T.Len));
   function Image (T : Text_128) return String is (T.Data (1 .. T.Len));
   procedure Set_Text (T : out Text_64; S : String);
   procedure Set_Text (T : out Text_128; S : String);

   type Track_Info is record
      Status        : Codec_Status := Unknown_Format;
      Format        : Audio_Format := Fmt_Unknown;
      Sample_Rate   : Natural := 0;
      Channels      : Natural := 0;
      Bits_Per_Samp : Natural := 0;
      Bitrate_Kbps  : Natural := 0;
      Total_Frames  : Unsigned_64 := 0;
      Duration_Sec  : Natural := 0;
      Title         : Text_64;
      Artist        : Text_64;
      Album         : Text_64;
      Genre         : Text_64;
   end record;

   function Format_Tag (F : Audio_Format) return String;
   function Detect_Format (Data : Byte_Array) return Audio_Format;

   --  Inspect audio headers & embedded tags (WAV/INFO, FLAC/VorbisComment,
   --  MP3/ID3v2/ID3v1, Ogg Vorbis ID+Comments) safely on untrusted input.
   procedure Inspect
     (Data : Byte_Array;
      Info : out Track_Info);

   --  Return the total byte size of a leading ID3v2 tag (10 + synchsafe size,
   --  plus optional 10-byte footer), or 0 if Data does not start with "ID3".
   function ID3v2_Tag_Bytes (Data : Byte_Array) return Natural;

   --  Inspect an MP3 audio-frame buffer (e.g. 4 KiB read right after the
   --  ID3v2 tag) together with total Audio_Bytes = File_Size - ID3v2_Tag_Bytes.
   --  Supports Xing/Info VBR headers as well as CBR bitrate calculation.
   procedure Inspect_MP3_Frames
     (Frame_Buf    : Byte_Array;
      Audio_Bytes  : Unsigned_64;
      Sample_Rate  : out Natural;
      Channels     : out Natural;
      Bitrate_Kbps : out Natural;
      Duration_Sec : out Natural;
      OK           : out Boolean);

   --  Extract embedded album cover artwork (ID3v2.3/2.4 APIC, ID3v2.2 PIC,
   --  or FLAC METADATA_BLOCK_PICTURE) from an audio file header/buffer.
   --  Returns slice indices Img_Start .. Img_Start + Img_Len - 1 into Data.
   procedure Extract_Artwork
     (Data      : Byte_Array;
      Img_Start : out Natural;
      Img_Len   : out Natural;
      Found     : out Boolean);

   --  Decode WAV (8/16/24-bit PCM) or FLAC (lossless Constant/Verbatim/Fixed/LPC
   --  with Rice residuals) into interleaved stereo S16LE frames (Frames_Out =
   --  stereo frame count, so 2 * Frames_Out samples written to Out_PCM).
   procedure Decode_PCM
     (Data       : Byte_Array;
      Out_PCM    : out PCM_Buffer;
      Frames_Out : out Natural;
      Info       : out Track_Info);

   ----------------------------------------------------------------------------
   --  Zero-Allocation Streaming FLAC & Ogg-FLAC Decoder (Live Internet Radio)
   ----------------------------------------------------------------------------
   FLAC_Max_Block : constant Positive := 8192;
   type FLAC_Subframe_Buf is array (0 .. FLAC_Max_Block - 1) of Integer_64;

   type FLAC_Workspace is record
      Ch0 : FLAC_Subframe_Buf := [others => 0];
      Ch1 : FLAC_Subframe_Buf := [others => 0];
   end record;

   --  Decode a single raw FLAC frame (starting at 0xFF 0xF8 / 0xFF 0xF9) into
   --  interleaved stereo S16LE PCM with zero heap allocations.
   procedure Decode_FLAC_Frame
     (Work         : in out FLAC_Workspace;
      Frame        : Byte_Array;
      Default_Rate : Positive;
      Default_BPS  : Positive;
      Out_PCM      : out PCM_Buffer;
      Frames_Out   : out Natural;
      Sample_Rate  : out Natural;
      OK           : out Boolean);

   Ogg_Max_Packet : constant Positive := 49_152;

   type Ogg_Stage is (Ogg_Sync, Ogg_Header, Ogg_Lace, Ogg_Body);

   type Ogg_FLAC_Demuxer is record
      Stage         : Ogg_Stage := Ogg_Sync;
      Sync_Match    : Natural range 0 .. 4 := 0;
      Hdr           : Byte_Array (1 .. 27) := [others => 0];
      Hdr_Pos       : Natural range 0 .. 27 := 0;
      Seg_Count     : Natural range 0 .. 255 := 0;
      Seg_Table     : Byte_Array (1 .. 255) := [others => 0];
      Seg_Pos       : Natural range 0 .. 255 := 0;
      Cur_Seg       : Natural range 0 .. 255 := 0;
      Cur_Seg_Left  : Natural range 0 .. 255 := 0;
      Packet        : Byte_Array (1 .. Ogg_Max_Packet) := [others => 0];
      Packet_Len    : Natural range 0 .. Ogg_Max_Packet := 0;
      Packet_Drop   : Boolean := False;
      Packet_Done   : Boolean := False;

      --  Parsed stream properties & live VorbisComment track metadata
      Sample_Rate   : Positive := 44_100;
      Channels      : Positive := 2;
      Bits_Per_Samp : Positive := 16;
      Artist        : Text_64;
      Title         : Text_64;
      Meta_Changed  : Boolean := False;
      Frames_Decoded : Unsigned_64 := 0;
   end record;

   procedure Ogg_Reset (D : out Ogg_FLAC_Demuxer);

   --  Feed one byte into the Ogg-FLAC demuxer. When Packet_Ready is True,
   --  D.Packet (1 .. D.Packet_Len) holds one complete Ogg packet; if it is a
   --  FLAC header or VorbisComment, D's metadata is already updated, and
   --  Is_Audio_Frame is True when D.Packet holds a raw FLAC audio frame ready
   --  for Decode_FLAC_Frame.
   procedure Ogg_Feed_Byte
     (D              : in out Ogg_FLAC_Demuxer;
      B              : Unsigned_8;
      Packet_Ready   : out Boolean;
      Is_Audio_Frame : out Boolean);

   --  Phase-continuous linear stereo resampler across consecutive frames
   --  (zero boundary clicks when streaming 44.1 kHz -> 48.0 kHz).
   type Stream_Resampler is record
      Has_Prev  : Boolean := False;
      Prev_L    : Integer_16 := 0;
      Prev_R    : Integer_16 := 0;
      Frac_Acc  : Unsigned_64 := 0; -- fixed-point [0 .. Dst_Rate - 1]
   end record;

   procedure Resampler_Reset (R : out Stream_Resampler);

   procedure Resample_Stereo_Stream
     (R          : in out Stream_Resampler;
      Src        : PCM_Buffer;
      Src_Frames : Natural;
      Src_Rate   : Positive;
      Dst        : out PCM_Buffer;
      Dst_Rate   : Positive;
      Dst_Frames : out Natural);

   ----------------------------------------------------------------------------
   --  Playlists (.m3u / .pls) & Icecast / SHOUTcast ICY Stream Metadata
   ----------------------------------------------------------------------------
   Max_Playlist_Items : constant Positive := 64;

   type Playlist_Item is record
      Title        : Text_64;
      Location     : Text_128;
      Duration_Sec : Integer := -1; -- -1 = live stream / unknown
   end record;

   type Playlist_Array is array (1 .. Max_Playlist_Items) of Playlist_Item;

   procedure Parse_M3U
     (Text  : String;
      Items : out Playlist_Array;
      Count : out Natural);

   procedure Parse_PLS
     (Text  : String;
      Items : out Playlist_Array;
      Count : out Natural);

   type ICY_Header_Info is record
      Station_Name : Text_64;
      Genre        : Text_64;
      Content_Type : Text_64;
      Bitrate_Kbps : Natural := 0;
      Meta_Int     : Natural := 0; -- icy-metaint byte interval
   end record;

   procedure Parse_ICY_Headers
     (Headers : String;
      Info    : out ICY_Header_Info);

   --  Parse inline Icecast StreamTitle='Artist - Title'; payload cleanly.
   procedure Parse_ICY_Stream_Title
     (Payload : String;
      Artist  : out Text_64;
      Title   : out Text_64;
      Found   : out Boolean);

   ----------------------------------------------------------------------------
   --  Real-Time Zero-Allocation DSP: Resampler, 10-Band EQ & 16-Band Spectrum
   ----------------------------------------------------------------------------

   --  Linear stereo sample-rate converter (e.g. 44100 Hz -> 48000 Hz mixer rate).
   procedure Resample_Stereo
     (Src        : PCM_Buffer;
      Src_Frames : Natural;
      Src_Rate   : Positive;
      Dst        : out PCM_Buffer;
      Dst_Rate   : Positive;
      Dst_Frames : out Natural);

   --  Classic WinAmp 10-band Graphic Equalizer (-12 .. +12 dB, stored 0 .. 24
   --  for slider convenience where 12 = 0 dB flat).
   EQ_Band_Count : constant Positive := 10;
   subtype EQ_Band_Index is Positive range 1 .. EQ_Band_Count;
   subtype EQ_Slider_Level is Natural range 0 .. 24; -- 0 = -12 dB, 12 = 0 dB, 24 = +12 dB
   type EQ_Band_Array is array (EQ_Band_Index) of EQ_Slider_Level;

   type EQ_Preset is
     (Preset_Flat,
      Preset_Rock,
      Preset_Electronic,
      Preset_Jazz,
      Preset_Classical,
      Preset_Bass_Boost);

   function Preset_Name (P : EQ_Preset) return String;
   function Preset_Bands (P : EQ_Preset) return EQ_Band_Array;
   function Band_Label (B : EQ_Band_Index) return String;

   type EQ_Filter_Mem is array (1 .. 3, 1 .. 2) of Integer_32; -- 3-way split LP/BP/HP L&R

   type EQ_State is record
      Enabled : Boolean := True;
      Preamp  : EQ_Slider_Level := 12; -- 0 dB
      Bands   : EQ_Band_Array := [others => 12];
      Preset  : EQ_Preset := Preset_Flat;
      Mem     : EQ_Filter_Mem := [others => [others => 0]];
   end record;

   procedure Load_Preset (EQ : in out EQ_State; P : EQ_Preset);
   procedure Reset_EQ (EQ : in out EQ_State);

   --  Apply preamp, 10-band EQ shaping, master volume (0..100), and L/R balance
   --  (0=left, 50=center, 100=right) in-place with zero heap allocation.
   procedure Process_EQ_And_Gain
     (EQ         : in out EQ_State;
      PCM        : in out PCM_Buffer;
      Frames     : Natural;
      Volume_Pct : Natural;
      Balance    : Natural);

   --  16-Band Spectrum Analyzer with smooth peak-hold caps (0 .. 100 per band).
   Spec_Band_Count : constant Positive := 16;
   subtype Spec_Band_Index is Positive range 1 .. Spec_Band_Count;
   type Spec_Level_Array is array (Spec_Band_Index) of Natural;

   type Spectrum_State is record
      Bars  : Spec_Level_Array := [others => 0];
      Peaks : Spec_Level_Array := [others => 0];
      Peak_L : Natural := 0;
      Peak_R : Natural := 0;
   end record;

   procedure Analyze_Spectrum
     (Spec   : in out Spectrum_State;
      PCM    : PCM_Buffer;
      Frames : Natural);

   procedure Decay_Spectrum (Spec : in out Spectrum_State);
end CuBit.Audio_Codecs;
