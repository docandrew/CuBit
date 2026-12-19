------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure Ada/SPARK 48 kHz stereo PCM ring buffer and pre-buffering gate
--  state machine for CuBit Amp (music.app).
--
--  @description
--  Configures a 262,144-frame (5.461 s @ 48 kHz; 1 MiB stereo S16LE) ring
--  buffer with a 72,000-frame (1.500 s @ 48 kHz) pre-buffer gate. Zero CuBit
--  runtime imports so it compiles and executes cleanly in both bare-metal
--  music.app and Linux-hosted unit tests.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Music_PCM_Ring with SPARK_Mode => On is

   SAMPLE_RATE_HZ   : constant := 48_000;
   PCM_RING_FRAMES  : constant := 262_144;
   PCM_RING_MASK    : constant Unsigned_32 := PCM_RING_FRAMES - 1;
   PREBUFFER_FRAMES : constant := 72_000;

   subtype Frame_Count is Natural range 0 .. PCM_RING_FRAMES;
   subtype Slot_Index  is Natural range 0 .. PCM_RING_FRAMES - 1;

   type Gate_State is (Buffering, Live);

   type Sample_Array is array (Natural range <>) of Integer_16;
   type PCM_Storage  is array (0 .. PCM_RING_FRAMES * 2 - 1) of Integer_16;

   type Ring_Buffer is record
      Samples   : PCM_Storage := [others => 0];
      Write_Idx : Unsigned_32 := 0;
      Read_Idx  : Unsigned_32 := 0;
      Gen       : Unsigned_32 := 0;
      Gate      : Gate_State  := Buffering;
      Underruns : Unsigned_32 := 0;
   end record;

   function Is_Valid (Ring : Ring_Buffer) return Boolean is
     ((Ring.Write_Idx - Ring.Read_Idx) <= Unsigned_32 (PCM_RING_FRAMES))
   with Inline;

   function Slot_For (Index : Unsigned_32) return Slot_Index is
     (Slot_Index (Index and PCM_RING_MASK))
   with Inline;

   function Buffered_Frames (W, R : Unsigned_32) return Frame_Count
   with Inline,
     Post =>
       (if (W - R) <= Unsigned_32 (PCM_RING_FRAMES)
        then Buffered_Frames'Result = Frame_Count (W - R)
        else Buffered_Frames'Result = PCM_RING_FRAMES);

   function Free_Frames (W, R : Unsigned_32) return Frame_Count
   with Inline,
     Post =>
       Free_Frames'Result = PCM_RING_FRAMES - Buffered_Frames (W, R);

   function Frames_To_Ms (Frames : Frame_Count) return Natural
   with Inline,
     Post => Frames_To_Ms'Result <= 5_461;

   procedure Write_Frame
     (Samples : in out PCM_Storage;
      Index   : Unsigned_32;
      Left    : Integer_16;
      Right   : Integer_16)
   with Inline;

   procedure Read_Frame
     (Samples : PCM_Storage;
      Index   : Unsigned_32;
      Left    : out Integer_16;
      Right   : out Integer_16)
   with Inline;

   procedure Evaluate_Gate
     (Gate         : in out Gate_State;
      Avail_Frames : Frame_Count;
      Underruns    : in out Unsigned_32;
      Can_Emit     : out Boolean)
   with Inline,
     Post =>
       (if Gate'Old = Buffering then
          (if Avail_Frames >= PREBUFFER_FRAMES
           then Gate = Live and then Can_Emit
           else Gate = Buffering and then not Can_Emit)
          and then Underruns = Underruns'Old
        else
          (if Avail_Frames = 0
           then Gate = Buffering and then not Can_Emit
           else Gate = Live and then Can_Emit));

   procedure Reset
     (Ring    : in out Ring_Buffer;
      New_Gen : Unsigned_32 := 0)
   with Post =>
     Is_Valid (Ring)
     and then Ring.Write_Idx = 0
     and then Ring.Read_Idx = 0
     and then Ring.Gen = New_Gen
     and then Ring.Gate = Buffering
     and then Ring.Underruns = 0;

   function Buffered_Frames (Ring : Ring_Buffer) return Frame_Count is
     (Buffered_Frames (Ring.Write_Idx, Ring.Read_Idx))
   with Inline;

   function Free_Frames (Ring : Ring_Buffer) return Frame_Count is
     (Free_Frames (Ring.Write_Idx, Ring.Read_Idx))
   with Inline;

   function Buffered_Ms (Ring : Ring_Buffer) return Natural is
     (Frames_To_Ms (Buffered_Frames (Ring)))
   with Inline;

   function Gate (Ring : Ring_Buffer) return Gate_State is
     (Ring.Gate)
   with Inline;

   function Underruns (Ring : Ring_Buffer) return Unsigned_32 is
     (Ring.Underruns)
   with Inline;

   function Generation (Ring : Ring_Buffer) return Unsigned_32 is
     (Ring.Gen)
   with Inline;

   procedure Push
     (Ring   : in out Ring_Buffer;
      Src    : Sample_Array;
      Frames : Natural;
      Pushed : out Frame_Count)
   with Pre =>
     Is_Valid (Ring)
     and then Frames <= PCM_RING_FRAMES
     and then (Frames = 0
               or else (Src'Last >= Frames * 2 - 1
                        and then Src'First <= Src'Last - (Frames * 2 - 1))),
     Post => Is_Valid (Ring) and then Pushed <= Frames;

   procedure Pop
     (Ring       : in out Ring_Buffer;
      Dst        : in out Sample_Array;
      Max_Frames : Natural;
      Popped     : out Frame_Count)
   with Pre =>
     Is_Valid (Ring)
     and then Max_Frames <= PCM_RING_FRAMES
     and then (Max_Frames = 0
               or else (Dst'Last >= Max_Frames * 2 - 1
                        and then Dst'First <= Dst'Last - (Max_Frames * 2 - 1))),
     Post => Is_Valid (Ring) and then Popped <= Max_Frames;

end Music_PCM_Ring;
