------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Live lossless Ogg-FLAC HTTPS streaming client (via tls.svc) and dedicated
--  2 ms background audio feeder thread for CuBit Amp (music.app).
--
--  @description
--  Eliminates mixer ring underruns ("scratchy audio") by keeping a dedicated
--  background audio thread waking every 2 ms to keep 1,792 stereo frames
--  (~37.3 ms of the mixer's 2,048-frame ring) continuously queued, fed from
--  a lock-free 65,536-frame (~1.36 s) SPSC stereo PCM ring buffer filled by
--  the background TLS + Ogg-FLAC decode + 44.1->48 kHz resampler thread.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio;
with CuBit.Audio_Codecs;
with CuBit.Handles;

package Music_Stream is

   type Stream_State is
     (State_Idle,
      State_Connecting,
      State_Buffering,
      State_Live,
      State_Paused,
      State_Ended,
      State_Error);

   --  Spawn the background audio feeder thread and live TLS/local decode thread.
   procedure Start
     (TLS_Endpoint : CuBit.Handles.Endpoint;
      FS_Endpoint  : CuBit.Handles.Endpoint;
      Audio_Stream : CuBit.Audio.StreamHandle);

   --  Gracefully stop both threads and close any active stream/file.
   procedure Stop_All;

   --  Tune a live HTTPS Ogg-FLAC or MP3/ICY radio URL.
   procedure Tune_Live_URL (URL : String);

   --  Stream and decode a local audio file (MP3, WAV, FLAC, Ogg-FLAC) from
   --  filesystem.svc into the 48 kHz stereo PCM ring (starting at Start_Sec).
   procedure Play_Local_File
     (Path      : String;
      Start_Sec : Natural := 0;
      Dur_Sec   : Natural := 0);

   --  Seek the currently active local file to Sec seconds (flushing the ring
   --  cleanly for instant click-free response).
   procedure Seek_Local_Sec
     (Sec     : Natural;
      Dur_Sec : Natural);

   --  Pause or resume audio output without dropping an active live stream.
   procedure Set_Paused (Paused : Boolean);

   --  Stop playback and close any active live stream.
   procedure Stop_Playback;

   --  Push current EQ, volume, mute, and balance settings to the audio thread
   --  without resetting filter memory (click-free live EQ adjustment).
   procedure Sync_DSP
     (EQ         : CuBit.Audio_Codecs.EQ_State;
      Volume_Pct : Natural;
      Muted      : Boolean;
      Balance    : Natural);

   --  Non-blocking status & metadata poll called by the UI thread at 30 Hz.
   procedure Poll_Status
     (Spectrum    : out CuBit.Audio_Codecs.Spectrum_State;
      State       : out Stream_State;
      Buffered_Ms : out Natural;
      Underruns   : out Unsigned_32;
      Has_Meta    : out Boolean;
      Artist      : out CuBit.Audio_Codecs.Text_64;
      Title       : out CuBit.Audio_Codecs.Text_64;
      Err_Msg     : out CuBit.Audio_Codecs.Text_64);

end Music_Stream;
