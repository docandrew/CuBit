------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Studio Voice/Audiobook Recorder & Live 48 kHz Audio Mixer model
--  (audio-mixer.app, APP-010.9):
--  4-channel live mixer (Master, Mic In, CCL In Stream<Audio48k>, CuBit Amp),
--  real High-Pass 80 Hz rumble filter & Noise Gate DSP, scrolling waveform
--  with timestamped Chapter Markers, -5s Retake punch-in, Stereo Peak/RMS dB
--  VU & Clip meter, and lossless 48 kHz 16-bit PCM WAV encoder.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio_Codecs;

package Mixer_Model is
   package AC renames CuBit.Audio_Codecs;

   Channel_Count : constant Positive := 4;
   subtype Channel_Index is Positive range 1 .. Channel_Count;

   Max_Takes     : constant Positive := 24;
   Max_Markers   : constant Positive := 24;
   Wave_Bins     : constant Positive := 180;
   Max_Rec_Frames : constant Positive := 48000 * 6; -- 6s rolling lossless PCM buffer (zero stack bloat)

   type Transport_State is (Rec_Idle, Rec_Recording, Rec_Paused, Rec_Playing);
   type Input_Source    is (Src_USB_Mic, Src_HDA_Mic, Src_CCL_Inlet);
   type Output_Device   is (Out_HDA_Stereo, Out_USB_Audio, Out_CCL_Monitor);

   type Channel_Strip is record
      Name       : AC.Text_64;
      Volume_Pct : Natural range 0 .. 100 := 80;
      Muted      : Boolean := False;
      Peak_Pct   : Natural range 0 .. 100 := 0;
      Hold_Pct   : Natural range 0 .. 100 := 0;
      Is_CCL     : Boolean := False;
   end record;
   type Channel_Array is array (Channel_Index) of Channel_Strip;

   type Chapter_Marker is record
      Active  : Boolean := False;
      Time_Ds : Natural := 0; -- deciseconds (tenths of a second)
      Bin_Pos : Natural := 0; -- waveform bin at mark time
      Label   : AC.Text_64;
   end record;
   type Marker_Array is array (1 .. Max_Markers) of Chapter_Marker;

   type Take_Entry is record
      Active       : Boolean := False;
      Id           : Natural := 0;
      Title        : AC.Text_64;
      Duration_Sec : Natural := 0;
      Peak_dB_X10  : Integer := -94; -- e.g. -94 => -9.4 dB
      Size_Bytes   : Natural := 0;
      Is_Live      : Boolean := False;
   end record;
   type Take_Array is array (1 .. Max_Takes) of Take_Entry;

   type Wave_Array is array (1 .. Wave_Bins) of Natural range 0 .. 100;
   type PCM_Buf_Access is access AC.PCM_Buffer (0 .. Max_Rec_Frames * 2 - 1);

   type Model_State is record
      Channels      : Channel_Array;
      Input_Src     : Input_Source := Src_USB_Mic;
      Output_Dev    : Output_Device := Out_HDA_Stereo;
      Live_Monitor  : Boolean := True;
      High_Pass_80  : Boolean := True;
      Noise_Gate    : Boolean := True;
      CCL_Pipe_Live : Boolean := True;

      State         : Transport_State := Rec_Recording;
      Elapsed_Ds    : Natural := 0; -- deciseconds (0.1s resolution)
      Play_Ds       : Natural := 0;

      --  Stereo Input VU / Peak / RMS & Clip indicator
      VU_L_Pct      : Natural range 0 .. 100 := 0;
      VU_R_Pct      : Natural range 0 .. 100 := 0;
      RMS_L_Pct     : Natural range 0 .. 100 := 0;
      RMS_R_Pct     : Natural range 0 .. 100 := 0;
      Peak_dB_X10   : Integer := -94;
      Clip_Latched  : Boolean := False;
      Underruns     : Natural := 0;

      --  Waveform history & Chapter Markers
      Wave_Env      : Wave_Array := [others => 0];
      Wave_Cursor   : Natural range 0 .. Wave_Bins := 0;
      Markers       : Marker_Array;
      Marker_Count  : Natural := 0;

      --  Chapters & Recorded Takes library
      Takes         : Take_Array;
      Take_Count    : Natural := 0;
      Selected_Take : Natural := 0;
      Next_Take_Id  : Natural := 1;

      --  Real captured PCM buffer + voice cleanup DSP filter state
      Rec_PCM       : PCM_Buf_Access := null;
      Rec_Frames    : Natural := 0;
      HP_Prev_In_L  : Integer_32 := 0;
      HP_Prev_Out_L : Integer_32 := 0;
      HP_Prev_In_R  : Integer_32 := 0;
      HP_Prev_Out_R : Integer_32 := 0;
      Gate_Gain_Q8  : Integer_32 := 256;
      Synth_Phase   : Unsigned_32 := 0;
      Revision      : Natural := 1;
   end record;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True);

   --  Transport & Audiobook Studio Operations
   procedure Start_Recording (M : in out Model_State);
   procedure Toggle_Pause (M : in out Model_State);
   procedure Stop_Transport (M : in out Model_State);
   procedure Play_Selected_Take (M : in out Model_State);
   procedure Retake_Back_5s (M : in out Model_State);
   procedure Add_Marker (M : in out Model_State; Label : String := "");
   procedure Delete_Selected_Take (M : in out Model_State);

   --  Voice Cleanup DSP (High-Pass 80 Hz + Noise Gate) applied in-place
   procedure Apply_Voice_DSP
     (M      : in out Model_State;
      PCM    : in out AC.PCM_Buffer;
      Frames : Natural);

   --  Process one incoming 48 kHz stereo block (from hardware mic, CCL
   --  Stream<Audio48k> inlet, or demo voice generator), updating meters,
   --  waveform, and PCM recording buffer.
   procedure Process_Input_Block
     (M        : in out Model_State;
      In_PCM   : AC.PCM_Buffer;
      Frames   : Natural;
      Delta_Ds : Natural := 1);

   --  Advance demo/live studio timer cleanly for hosted tests & idle preview.
   procedure Step_Studio (M : in out Model_State; Delta_Ms : Positive);

   --  Encode recorded PCM (or active take) as lossless 48 kHz 16-bit stereo WAV
   --  with RIFF/WAVE + LIST/INFO chapter metadata.
   procedure Encode_WAV
     (M       : Model_State;
      Out_Buf : out AC.Byte_Array;
      Out_Len : out Natural;
      OK      : out Boolean);

   --  Formatting helpers
   function Format_Time_Ds (Ds : Natural) return String;  -- "MM:SS.d"
   function Format_MMSS (Sec : Natural) return String;    -- "MM:SS"
   function Format_dB (dB_X10 : Integer) return String;   -- "-9.4 dB"
   function Format_MB (Bytes : Natural) return String;    -- "47.2 MB"
   function Input_Label (S : Input_Source) return String;
   function Output_Label (D : Output_Device) return String;
end Mixer_Model;
