------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved triple-buffered mailbox flip queue and BAR0 VRAM slot layout
--  for radeon-gpu.drv DCN 3.1.5 scanout takeover.
--  VRAM layout inside the 256 MiB BAR0 aperture:
--    [0 .. 32 MiB - 1]        : Live UEFI GOP framebuffer (untouched on boot)
--    [32 MiB .. 64 MiB - 1]   : Flip slot 0 (up to 3840x2160x4 = 31.64 MiB)
--    [64 MiB .. 96 MiB - 1]   : Flip slot 1
--    [96 MiB .. 128 MiB - 1]  : Flip slot 2
--    [128 MiB .. 128 MiB+256K]: 256x256 ARGB8888 hardware cursor buffer
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_Boot;

package Radeon_GPU_Flip_Queue with SPARK_Mode, Pure is
   subtype Buffer_Index is Natural range 0 .. 2;

   Slot_Stride_Bytes  : constant Unsigned_64 := 32 * 1_024 * 1_024; -- 32 MiB
   Cursor_VRAM_Offset : constant Unsigned_64 := 128 * 1_024 * 1_024;
   Cursor_VRAM_Bytes  : constant Unsigned_64 := 256 * 1_024;
   Max_Frame_Bytes    : constant Unsigned_64 := Slot_Stride_Bytes;

   function Slot_VRAM_Offset (Item : Buffer_Index) return Unsigned_64 is
     (Slot_Stride_Bytes * Unsigned_64 (Item + 1))
     with Post => Slot_VRAM_Offset'Result >= Slot_Stride_Bytes and then
                  Slot_VRAM_Offset'Result + Slot_Stride_Bytes <=
                    Radeon_GPU_Boot.VRAM_Aperture_Bytes;

   function Slot_MC_Address (FB_MC_Base : Unsigned_64; Item : Buffer_Index) return Unsigned_64 is
     (FB_MC_Base + Slot_VRAM_Offset (Item))
     with Pre => FB_MC_Base <= Unsigned_64'Last - Radeon_GPU_Boot.VRAM_Aperture_Bytes;

   function Cursor_MC_Address (FB_MC_Base : Unsigned_64) return Unsigned_64 is
     (FB_MC_Base + Cursor_VRAM_Offset)
     with Pre => FB_MC_Base <= Unsigned_64'Last - Radeon_GPU_Boot.VRAM_Aperture_Bytes;

   type Submit_Outcome is (Armed, Not_Ready, Buffer_Shown);

   type Queue_State is record
      Ready             : Boolean      := False;
      Has_Shown         : Boolean      := False;
      Shown             : Buffer_Index := 0;
      Owed              : Boolean      := False;
      Armed_Slot        : Buffer_Index := 0;
      Submitted_Us      : Unsigned_64  := 0;
      Total_Flips       : Unsigned_64  := 0;
      Superseded_Count  : Unsigned_64  := 0;
      IRQ_Completions   : Unsigned_64  := 0;
      Poll_Completions  : Unsigned_64  := 0;
   end record;

   procedure Activate (State : out Queue_State)
     with Post => State.Ready and then not State.Owed and then not State.Has_Shown;

   procedure Fault (State : in out Queue_State)
     with Post => not State.Ready;

   --  Arm a flip to Target. Never allows overwriting the currently scanned-out
   --  buffer (once taken over). If another flip is already armed and unlatched,
   --  mailbox-supersedes it and sets Superseded = True.
   procedure Submit
     (State      : in out Queue_State;
      Target     : Buffer_Index;
      Now_Us     : Unsigned_64;
      Outcome    : out Submit_Outcome;
      Superseded : out Boolean)
     with Post =>
       (if not State'Old.Ready then Outcome = Not_Ready and then not Superseded
        elsif State'Old.Has_Shown and then Target = State'Old.Shown
        then Outcome = Buffer_Shown and then not Superseded and then State = State'Old
        else Outcome = Armed and then State.Owed and then State.Armed_Slot = Target and then
             Superseded = State'Old.Owed);

   --  Record that hardware latched Armed_Slot (via IH IRQ or poll).
   procedure Complete
     (State    : in out Queue_State;
      From_IRQ : Boolean;
      Latched  : out Buffer_Index)
     with Pre  => State.Owed,
          Post => not State.Owed and then State.Has_Shown and then
                  State.Shown = State'Old.Armed_Slot and then
                  Latched = State'Old.Armed_Slot;

   --  Cancel an unlatched flip on deadline timeout so display.svc can recover.
   procedure Cancel_Stalled (State : in out Queue_State)
     with Post => not State.Owed;
end Radeon_GPU_Flip_Queue;
