------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Music_PCM_Ring: 48 kHz stereo PCM ring buffer and
--  pre-buffering state machine.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Music_PCM_Ring with SPARK_Mode => On is

   function Buffered_Frames (W, R : Unsigned_32) return Frame_Count is
      Diff : constant Unsigned_32 := W - R;
   begin
      if Diff > Unsigned_32 (PCM_RING_FRAMES) then
         return PCM_RING_FRAMES;
      else
         return Frame_Count (Diff);
      end if;
   end Buffered_Frames;

   function Free_Frames (W, R : Unsigned_32) return Frame_Count is
     (PCM_RING_FRAMES - Buffered_Frames (W, R));

   function Frames_To_Ms (Frames : Frame_Count) return Natural is
     ((Frames * 1_000) / SAMPLE_RATE_HZ);

   procedure Write_Frame
     (Samples : in out PCM_Storage;
      Index   : Unsigned_32;
      Left    : Integer_16;
      Right   : Integer_16)
   is
      Slot : constant Slot_Index := Slot_For (Index);
   begin
      Samples (Slot * 2)     := Left;
      Samples (Slot * 2 + 1) := Right;
   end Write_Frame;

   procedure Read_Frame
     (Samples : PCM_Storage;
      Index   : Unsigned_32;
      Left    : out Integer_16;
      Right   : out Integer_16)
   is
      Slot : constant Slot_Index := Slot_For (Index);
   begin
      Left  := Samples (Slot * 2);
      Right := Samples (Slot * 2 + 1);
   end Read_Frame;

   procedure Evaluate_Gate
     (Gate         : in out Gate_State;
      Avail_Frames : Frame_Count;
      Underruns    : in out Unsigned_32;
      Can_Emit     : out Boolean)
   is
   begin
      if Gate = Buffering then
         if Avail_Frames >= PREBUFFER_FRAMES then
            Gate     := Live;
            Can_Emit := True;
         else
            Can_Emit := False;
         end if;
      else
         if Avail_Frames = 0 then
            Gate := Buffering;
            if Underruns < Unsigned_32'Last then
               Underruns := Underruns + 1;
            end if;
            Can_Emit := False;
         else
            Can_Emit := True;
         end if;
      end if;
   end Evaluate_Gate;

   procedure Reset
     (Ring    : in out Ring_Buffer;
      New_Gen : Unsigned_32 := 0)
   is
   begin
      Ring.Write_Idx := 0;
      Ring.Read_Idx  := 0;
      Ring.Gen       := New_Gen;
      Ring.Gate      := Buffering;
      Ring.Underruns := 0;
   end Reset;

   procedure Push
     (Ring   : in out Ring_Buffer;
      Src    : Sample_Array;
      Frames : Natural;
      Pushed : out Frame_Count)
   is
      R : constant Unsigned_32 := Ring.Read_Idx;
   begin
      Pushed := 0;
      while Pushed < Frames
        and then (Ring.Write_Idx - Ring.Read_Idx) < Unsigned_32 (PCM_RING_FRAMES)
      loop
         pragma Loop_Invariant (Is_Valid (Ring));
         pragma Loop_Invariant (Pushed < Frames);
         pragma Loop_Invariant (Ring.Read_Idx = R);
         declare
            Src_Idx : constant Natural := Src'First + Pushed * 2;
         begin
            Write_Frame
              (Ring.Samples,
               Ring.Write_Idx,
               Src (Src_Idx),
               Src (Src_Idx + 1));
         end;
         Ring.Write_Idx := Ring.Write_Idx + 1;
         Pushed := Pushed + 1;
      end loop;

      if Ring.Gate = Buffering and then Buffered_Frames (Ring) >= PREBUFFER_FRAMES then
         Ring.Gate := Live;
      end if;
   end Push;

   procedure Pop
     (Ring       : in out Ring_Buffer;
      Dst        : in out Sample_Array;
      Max_Frames : Natural;
      Popped     : out Frame_Count)
   is
      W        : constant Unsigned_32 := Ring.Write_Idx;
      Avail    : constant Frame_Count := Buffered_Frames (Ring);
      Can_Emit : Boolean;
   begin
      Popped := 0;
      if Max_Frames = 0 then
         return;
      end if;

      Evaluate_Gate (Ring.Gate, Avail, Ring.Underruns, Can_Emit);
      if not Can_Emit then
         return;
      end if;

      while Popped < Max_Frames and then (Ring.Write_Idx - Ring.Read_Idx) > 0 loop
         pragma Loop_Invariant (Is_Valid (Ring));
         pragma Loop_Invariant (Popped < Max_Frames);
         pragma Loop_Invariant (Ring.Write_Idx = W);
         declare
            Dst_Idx : constant Natural := Dst'First + Popped * 2;
            L, Rt   : Integer_16;
         begin
            Read_Frame (Ring.Samples, Ring.Read_Idx, L, Rt);
            Dst (Dst_Idx)     := L;
            Dst (Dst_Idx + 1) := Rt;
         end;
         Ring.Read_Idx := Ring.Read_Idx + 1;
         Popped := Popped + 1;
      end loop;
   end Pop;

end Music_PCM_Ring;
