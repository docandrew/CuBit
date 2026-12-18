------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved triple-buffered mailbox flip queue and BAR0 VRAM slot layout
--  for radeon-gpu.drv DCN 3.1.5 scanout takeover.
--  VRAM layout inside the 256 MiB BAR0 aperture (all regions disjoint):
--    [0 .. 32 MiB)           : Live UEFI GOP framebuffer (untouched on boot)
--    [32 MiB .. 64 MiB)      : Flip slot 0 (up to 3840x2160x4 = 31.64 MiB)
--    [64 MiB .. 96 MiB)      : Flip slot 1
--    [96 MiB .. 128 MiB)     : Flip slot 2
--    [128 MiB .. 128.25 MiB) : 256x256 ARGB8888 hardware cursor buffer
--    [129 MiB .. 130 MiB)    : OSSSYS 5.2.1 IH ring 0 (4K) + WPTR (4K) + Dummy (4K)
--    [130 MiB .. 132 MiB)    : PSP 13.0.5 ring (4K) + cmd (4K) + fence (4K) + FW stage (1 MiB)
--    [132 MiB .. 136 MiB)    : PSP 13.0.5 TMR (4 MiB, 1 MiB-aligned)
--    [136 MiB .. 140 MiB)    : GC 10.3.6 GFX ring (64K) + SDMA0 ring (64K) + WB (4K) + IB/scratch
--    [140 MiB .. 144 MiB)    : GMC 10.3.6 GPUVM page-table pool (1024 x 4 KiB PDs/PTs)
--    [144 MiB .. 256 MiB)    : 112 MiB VRAM BO heap for 2D/3D/Vulkan surfaces
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_Boot;

package Radeon_GPU_Flip_Queue with SPARK_Mode, Pure is
   subtype Buffer_Index is Natural range 0 .. 2;

   Slot_Stride_Bytes     : constant Unsigned_64 := 32 * 1_024 * 1_024; -- 32 MiB
   Cursor_VRAM_Offset    : constant Unsigned_64 := 128 * 1_024 * 1_024;
   Cursor_VRAM_Bytes     : constant Unsigned_64 := 256 * 1_024;
   --  Per-slot DCN 3.1.5 Display DCC metadata surfaces (256 KiB each, 128.25..129 MiB).
   Slot_DCC_Stride_Bytes : constant Unsigned_64 := 256 * 1_024;
   Slot_DCC_VRAM_Base    : constant Unsigned_64 := Cursor_VRAM_Offset + Cursor_VRAM_Bytes;
   Max_Frame_Bytes       : constant Unsigned_64 := Slot_Stride_Bytes;

   --  OSSSYS 5.2.1 IH Ring 0 in BAR0 VRAM (MC_SPACE=4, required on AMD APUs).
   IH_VRAM_Offset        : constant Unsigned_64 := 129 * 1_024 * 1_024;
   IH_Ring_VRAM_Offset   : constant Unsigned_64 := IH_VRAM_Offset;
   IH_WPTR_VRAM_Offset   : constant Unsigned_64 := IH_VRAM_Offset + 4_096;
   IH_Dummy_VRAM_Offset  : constant Unsigned_64 := IH_VRAM_Offset + 8_192;
   IH_VRAM_Bytes         : constant Unsigned_64 := 16_384;

   --  PSP 13.0.5 control + 1 MiB firmware staging (130..132 MiB)
   --  GC/SDMA rings + WB + scratch (132..136 MiB)
   --  GMC 10.3.6 page-table pool (136..140 MiB)
   --  PSP 13.0.5 TMR (144..160 MiB, 16 MiB naturally aligned!)
   --  VRAM BO heap (160..256 MiB = 96 MiB)
   PSP_VRAM_Offset       : constant Unsigned_64 := 130 * 1_024 * 1_024;
   PSP_Ring_VRAM_Offset  : constant Unsigned_64 := PSP_VRAM_Offset;
   PSP_Cmd_VRAM_Offset   : constant Unsigned_64 := PSP_VRAM_Offset + 4_096;
   PSP_Fence_VRAM_Offset : constant Unsigned_64 := PSP_VRAM_Offset + 8_192;
   PSP_Stage_VRAM_Offset : constant Unsigned_64 := PSP_VRAM_Offset + 65_536;
   PSP_Stage_Max_Bytes   : constant Unsigned_64 := 1_048_576; -- 1 MiB

   --  GC 10.3.6 GFX ring + SDMA 5.2.6 ring + writeback/fences + scratch IB/blit.
   Rings_VRAM_Offset     : constant Unsigned_64 := 132 * 1_024 * 1_024;
   GFX_Ring_VRAM_Offset  : constant Unsigned_64 := Rings_VRAM_Offset;
   GFX_Ring_Bytes        : constant Unsigned_64 := 65_536;
   SDMA_Ring_VRAM_Offset : constant Unsigned_64 := Rings_VRAM_Offset + 65_536;
   SDMA_Ring_Bytes       : constant Unsigned_64 := 65_536;
   WB_VRAM_Offset        : constant Unsigned_64 := Rings_VRAM_Offset + 131_072;
   WB_VRAM_Bytes         : constant Unsigned_64 := 4_096;
   Scratch_VRAM_Offset   : constant Unsigned_64 := Rings_VRAM_Offset + 262_144;
   Scratch_VRAM_Bytes    : constant Unsigned_64 := 1_048_576;

   --  GMC 10.3.6 page-table pool (4 MiB = 1024 x 4 KiB pages).
   GPUVM_PT_VRAM_Offset  : constant Unsigned_64 := 136 * 1_024 * 1_024;
   GPUVM_PT_VRAM_Bytes   : constant Unsigned_64 := 4 * 1_024 * 1_024;

   --  PSP 13.0.5 TMR (16 MiB naturally aligned at 144 MiB).
   PSP_TMR_VRAM_Offset   : constant Unsigned_64 := 144 * 1_024 * 1_024;
   PSP_TMR_VRAM_Bytes    : constant Unsigned_64 := 16 * 1_024 * 1_024;

   --  VMID 0 flat GART page table (256 KiB = 32,768 PTEs = 128 MiB aperture
   --  for triple-buffered 4K zero-copy DCN 3.1.5 sysmem scanout, RADEON-001.11).
   GART_PT_VRAM_Offset   : constant Unsigned_64 := 160 * 1_024 * 1_024;
   GART_PT_VRAM_Bytes    : constant Unsigned_64 := 256 * 1_024;

   --  DCN 3.1.5 DAL DMCUB VRAM windows (256 KiB at 160.25 MiB):
   --    +0x00000 (16 KiB): CW4 Mailbox (INBOX1 8 KiB + OUTBOX1 8 KiB)
   --    +0x04000 (80 KiB): CW5 Tracebuf + REGION5 + OUTBOX0
   --    +0x18000 (64 KiB): CW6 FW_STATE (0xC840 bytes)
   --    +0x28000 (64 KiB): Fallback CW3 scratch if GOP CW3 not active
   DMCUB_VRAM_Offset     : constant Unsigned_64 := GART_PT_VRAM_Offset + GART_PT_VRAM_Bytes;
   DMCUB_VRAM_Bytes      : constant Unsigned_64 := 256 * 1_024;
   DMCUB_CW4_Off         : constant Unsigned_64 := DMCUB_VRAM_Offset;
   DMCUB_CW5_Off         : constant Unsigned_64 := DMCUB_VRAM_Offset + 16#04000#;
   DMCUB_CW6_Off         : constant Unsigned_64 := DMCUB_VRAM_Offset + 16#18000#;
   DMCUB_CW3_Fallback    : constant Unsigned_64 := DMCUB_VRAM_Offset + 16#28000#;

   --  94 MiB fallback VRAM BO heap (2 MiB aligned for Fragment=9 GPUVM pages).
   BO_Heap_VRAM_Offset   : constant Unsigned_64 := 162 * 1_024 * 1_024;
   BO_Heap_VRAM_Bytes    : constant Unsigned_64 :=
     Radeon_GPU_Boot.VRAM_Aperture_Bytes - BO_Heap_VRAM_Offset; -- 94 MiB

   function VRAM_MC_Address (FB_MC_Base, Offset : Unsigned_64) return Unsigned_64 is
     (FB_MC_Base + Offset)
     with Pre => Offset < Radeon_GPU_Boot.VRAM_Aperture_Bytes and then
                 FB_MC_Base <= Unsigned_64'Last - Radeon_GPU_Boot.VRAM_Aperture_Bytes;

   function Slot_VRAM_Offset (Item : Buffer_Index) return Unsigned_64 is
     (Slot_Stride_Bytes * Unsigned_64 (Item + 1))
     with Post => Slot_VRAM_Offset'Result >= Slot_Stride_Bytes and then
                  Slot_VRAM_Offset'Result + Slot_Stride_Bytes <=
                    Radeon_GPU_Boot.VRAM_Aperture_Bytes;

   function Slot_MC_Address (FB_MC_Base : Unsigned_64; Item : Buffer_Index) return Unsigned_64 is
     (FB_MC_Base + Slot_VRAM_Offset (Item))
     with Pre => FB_MC_Base <= Unsigned_64'Last - Radeon_GPU_Boot.VRAM_Aperture_Bytes;

   function Slot_DCC_VRAM_Offset (Item : Buffer_Index) return Unsigned_64 is
     (Slot_DCC_VRAM_Base + Slot_DCC_Stride_Bytes * Unsigned_64 (Item))
     with Post => Slot_DCC_VRAM_Offset'Result >= Slot_DCC_VRAM_Base and then
                  Slot_DCC_VRAM_Offset'Result + Slot_DCC_Stride_Bytes <= IH_VRAM_Offset;

   function Slot_DCC_MC_Address (FB_MC_Base : Unsigned_64; Item : Buffer_Index) return Unsigned_64 is
     (FB_MC_Base + Slot_DCC_VRAM_Offset (Item))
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
