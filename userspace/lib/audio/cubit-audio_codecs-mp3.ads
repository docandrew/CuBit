------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ada binding to CuBit's pure-Rust #![no_std] zero-allocation MP3 decoder
--  (userspace/rust/audio, powered by nanomp3-core, MIT/Apache-2.0).
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Audio_Codecs.MP3 is

   --  Minimum PCM buffer capacity in stereo samples (1152 stereo frames = 2304 i16).
   Max_Frame_Samples : constant Positive := 2_304;

   function Has_MP3_Decoder return Boolean;

   procedure Reset;

   --  Decode one MPEG Layer I/II/III frame from Data into interleaved stereo
   --  S16LE PCM in Out_PCM (mono frames are automatically duplicated to stereo).
   --  Consumed = input bytes consumed (0 means caller should supply more bytes).
   --  Frames_Out = stereo frames written (0 while priming reservoir / skipping).
   procedure Decode_Frame
     (Data         : Byte_Array;
      Out_PCM      : out PCM_Buffer;
      Consumed     : out Natural;
      Frames_Out   : out Natural;
      Channels     : out Natural;
      Sample_Rate  : out Natural;
      Bitrate_Kbps : out Natural);

end CuBit.Audio_Codecs.MP3;
