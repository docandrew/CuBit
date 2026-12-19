------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ada FFI bindings to `cubit-video-codecs` (userspace/rust/video/):
--    - AV1  decoding via `rav1d` (BSD-2-Clause, pure Rust port of dav1d)
--    - H.264 decoding via `rusty_h264-decoder` (BSD-2-Clause, #![forbid(unsafe_code)])
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Image;

package CuBit.Video.Codecs is
   function Has_H264_Decoder return Boolean;
   function Has_AV1_Decoder return Boolean;

   --  One-shot decoders (decode a single keyframe / temporal unit -> 0xAARRGGBB).
   procedure Decode_H264_AnnexB
     (Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   procedure Decode_AV1_Temporal_Unit
     (Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);

   --  Stateful H.264 decoder (keeps DPB & reference frames across I/P/B frames).
   type H264_Decoder is limited private;
   procedure Open (Dec : in out H264_Decoder; Ok : out Boolean);
   procedure Decode_AU
     (Dec        : in out H264_Decoder;
      Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);
   procedure Close (Dec : in out H264_Decoder);

   --  Stateful AV1 decoder (multi-threaded frame + tile pipelining via rav1d).
   type AV1_Decoder is limited private;
   procedure Open (Dec : in out AV1_Decoder; Ok : out Boolean);
   procedure Open_MT
     (Dec             : in out AV1_Decoder;
      Threads         : Natural := 0; -- 0 = auto-detect logical CPUs
      Max_Frame_Delay : Natural := 0; -- 0 = auto frame pipelining, 1 = zero-delay
      Ok              : out Boolean);
   type Send_Status is (Send_Ok, Send_Drain_First, Send_Error);
   function Send_TU
     (Dec  : in out AV1_Decoder;
      Data : Byte_Array) return Send_Status;
   procedure Decode_TU
     (Dec        : in out AV1_Decoder;
      Data       : Byte_Array;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);
   procedure Drain
     (Dec        : in out AV1_Decoder;
      Out_Pixels : in out CuBit.Image.Pixel_Buffer;
      Width      : out Natural;
      Height     : out Natural;
      Ok         : out Boolean);
   procedure Flush (Dec : in out AV1_Decoder);
   procedure Close (Dec : in out AV1_Decoder);

private
   type H264_Decoder is record
      Handle : System.Address := System.Null_Address;
   end record;

   type AV1_Decoder is record
      Handle : System.Address := System.Null_Address;
   end record;
end CuBit.Video.Codecs;
