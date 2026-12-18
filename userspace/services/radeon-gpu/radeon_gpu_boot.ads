------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bootstrap protocol and device constants shared by devmgr and radeon-gpu.drv.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Radeon_GPU_Boot with SPARK_Mode, Pure is
   --  Supported AMD AM5 iGPU PCI IDs (Granite Ridge Ryzen 9000, Raphael Ryzen 7000).
   AMD_Vendor_ID           : constant Unsigned_16 := 16#1002#;
   Granite_Ridge_Device_ID : constant Unsigned_16 := 16#13C0#;
   Raphael_Device_ID       : constant Unsigned_16 := 16#164E#;

   --  IPC labels and badges between devmgr and radeon-gpu.drv.
   Broker_Tag       : constant Unsigned_64 := 16#5241_4445_4F4E_0001#; -- "RADEON" + 1
   Ready_Tag        : constant Unsigned_64 := 16#5241_4445_4F4E_0002#;
   Configure_Label  : constant Unsigned_32 := 16#0240#;
   Enable_MSI_Label : constant Unsigned_32 := 16#0241#;
   Alloc_Slab_Label : constant Unsigned_32 := 16#0242#;
   Stop_Label       : constant Unsigned_32 := 16#0243#;
   Protocol_Version : constant Unsigned_64 := 1;

   --  Fixed virtual addresses inside radeon-gpu.drv for device & DMA mappings.
   --  All chosen well above ELF/heap/stack and 2 MiB aligned for BAR0/BAR2.
   MMIO_Virtual     : constant Unsigned_64 := 16#0000_6000_0000_0000#;
   Doorbell_Virtual : constant Unsigned_64 := 16#0000_6000_0020_0000#;
   VRAM_Virtual     : constant Unsigned_64 := 16#0000_6000_1000_0000#;

   --  Coherent WB DDR5 sysmem arena (up to 256 x 2 MiB huge-page DMA slabs =
   --  512 MiB) allocated lazily on demand via devmgr Alloc_Slab_Label. Mapped
   --  virtually contiguous so multi-slab BOs wrap cleanly via MO.Wrap_Owned
   --  and map zero-copy into GC 10.3.6 GPUVM (PTE_System | PTE_Snooped).
   Sysmem_Arena_Virtual : constant Unsigned_64 := 16#0000_6000_4000_0000#;
   Sysmem_Slab_Order    : constant Unsigned_64 := 9; -- 2^9 = 512 x 4 KiB = 2 MiB
   Sysmem_Slab_Pages    : constant := 512;
   Sysmem_Slab_Bytes    : constant Unsigned_64 := 2 * 1_024 * 1_024;
   Sysmem_Max_Slabs     : constant := 256;
   Sysmem_Total_Pages   : constant := Sysmem_Max_Slabs * Sysmem_Slab_Pages;

   --  Retained 64 KiB DMA region allocated by devmgr for IH 5.2.1 ring:
   --    [0 .. 4095]      : IH ring buffer (128 x 32-byte IV entries)
   --    [4096 .. 8191]   : IH WPTR writeback page (dword at offset 0)
   --    [8192 .. 12287]  : NBIO INTERRUPT_CNTL2 dummy page
   IH_DMA_Order     : constant Unsigned_64 := 4; -- 16 x 4 KiB = 64 KiB
   IH_DMA_Bytes     : constant Unsigned_64 := 65_536;
   IH_DMA_Virtual   : constant Unsigned_64 := 16#0000_0000_6100_0000#;
   IH_DMA_Ceiling   : constant Unsigned_64 := 2 ** 40;

   IH_Ring_Offset   : constant Unsigned_64 := 0;
   IH_Ring_Bytes    : constant Unsigned_64 := 4_096;
   IH_WPTR_Offset   : constant Unsigned_64 := 4_096;
   IH_Dummy_Offset  : constant Unsigned_64 := 8_192;

   --  Standard AMD APU BAR sizes.
   VRAM_Aperture_Bytes : constant Unsigned_64 := 256 * 1_024 * 1_024;
   Doorbell_BAR_Bytes  : constant Unsigned_64 := 2 * 1_024 * 1_024;
   MMIO_BAR_Bytes      : constant Unsigned_64 := 512 * 1_024;

   --  Configure message layout (devmgr -> radeon-gpu.drv, 4 x 64-bit words):
   --    Word 0: BAR0 physical base (64-bit VRAM aperture)
   --    Word 1: BAR2 physical base (64-bit Doorbell aperture)
   --    Word 2: bits 31:0  = BAR5 physical base (32-bit MMIO)
   --            bits 47:32 = PCI Device ID
   --            bits 55:48 = PCI Revision ID
   --            bits 63:56 = Protocol Version (1)
   --    Word 3: IH DMA physical base (64-bit, 0 if DMA allocation failed)
   type Config_Words is array (0 .. 3) of Unsigned_64;

   type Bootstrap_Config is record
      Valid        : Boolean     := False;
      BAR0_Base    : Unsigned_64 := 0;
      BAR2_Base    : Unsigned_64 := 0;
      BAR5_Base    : Unsigned_64 := 0;
      IH_DMA_Phys  : Unsigned_64 := 0;
      Device_ID    : Unsigned_16 := 0;
      Revision_ID  : Unsigned_8  := 0;
   end record;

   function Encode_Config
     (BAR0_Base, BAR2_Base, BAR5_Base, IH_DMA_Phys : Unsigned_64;
      Device_ID : Unsigned_16; Revision_ID : Unsigned_8) return Config_Words
   is
     ([0 => BAR0_Base,
       1 => BAR2_Base,
       2 => (BAR5_Base and 16#FFFF_FFFF#)
            or Shift_Left (Unsigned_64 (Device_ID), 32)
            or Shift_Left (Unsigned_64 (Revision_ID), 48)
            or Shift_Left (Protocol_Version, 56),
       3 => IH_DMA_Phys])
     with Pre => BAR5_Base <= Unsigned_64 (Unsigned_32'Last);

   function Decode_Config (Words : Config_Words) return Bootstrap_Config is
     (if Shift_Right (Words (2), 56) /= Protocol_Version
        or else Words (0) = 0
        or else (Words (2) and 16#FFFF_FFFF#) = 0
      then (Valid => False, others => <>)
      else (Valid       => True,
            BAR0_Base   => Words (0),
            BAR2_Base   => Words (1),
            BAR5_Base   => Words (2) and 16#FFFF_FFFF#,
            IH_DMA_Phys => Words (3),
            Device_ID   => Unsigned_16 (Shift_Right (Words (2), 32) and 16#FFFF#),
            Revision_ID => Unsigned_8 (Shift_Right (Words (2), 48) and 16#FF#)));

   function Is_Supported_Device (Vendor, Device : Unsigned_16) return Boolean is
     (Vendor = AMD_Vendor_ID and then
      (Device = Granite_Ridge_Device_ID or else Device = Raphael_Device_ID));
end Radeon_GPU_Boot;
