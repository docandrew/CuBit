------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  FFI bridge to pure-Rust nanomp3-core MP3 decoder (libcubit_audio_codecs.a).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces.C; use Interfaces.C;
with System;

package body CuBit.Audio_Codecs.MP3 is

   function C_MP3_Caps return Unsigned_32
     with Import, Convention => C, External_Name => "cubit_mp3_caps";

   procedure C_MP3_Reset
     with Import, Convention => C, External_Name => "cubit_mp3_reset";

   function C_MP3_Decode_Frame
     (Data            : System.Address;
      Len             : size_t;
      Out_PCM         : System.Address;
      Out_Cap_Samples : size_t;
      Out_Frames      : access Unsigned_32;
      Out_Channels    : access Unsigned_32;
      Out_Sample_Rate : access Unsigned_32;
      Out_Bitrate     : access Unsigned_32) return size_t
     with Import, Convention => C, External_Name => "cubit_mp3_decode_frame";

   function Has_MP3_Decoder return Boolean is
     ((C_MP3_Caps and 1) /= 0);

   procedure Reset is
   begin
      C_MP3_Reset;
   end Reset;

   procedure Decode_Frame
     (Data         : Byte_Array;
      Out_PCM      : out PCM_Buffer;
      Consumed     : out Natural;
      Frames_Out   : out Natural;
      Channels     : out Natural;
      Sample_Rate  : out Natural;
      Bitrate_Kbps : out Natural)
   is
      Fr : aliased Unsigned_32 := 0;
      Ch : aliased Unsigned_32 := 0;
      SR : aliased Unsigned_32 := 0;
      BR : aliased Unsigned_32 := 0;
      Used : size_t := 0;
   begin
      Consumed     := 0;
      Frames_Out   := 0;
      Channels     := 0;
      Sample_Rate  := 0;
      Bitrate_Kbps := 0;
      if Data'Length = 0 or else Out_PCM'Length < Max_Frame_Samples then
         Out_PCM := [others => 0];
         return;
      end if;
      Used := C_MP3_Decode_Frame
        (Data            => Data (Data'First)'Address,
         Len             => size_t (Data'Length),
         Out_PCM         => Out_PCM (Out_PCM'First)'Address,
         Out_Cap_Samples => size_t (Out_PCM'Length),
         Out_Frames      => Fr'Access,
         Out_Channels    => Ch'Access,
         Out_Sample_Rate => SR'Access,
         Out_Bitrate     => BR'Access);
      Consumed     := Natural (Used);
      Frames_Out   := Natural (Fr);
      Channels     := Natural (Ch);
      Sample_Rate  := Natural (SR);
      Bitrate_Kbps := Natural (BR);
   end Decode_Frame;

end CuBit.Audio_Codecs.MP3;
