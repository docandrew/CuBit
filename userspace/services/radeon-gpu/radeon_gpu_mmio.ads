------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Low-level MMIO, indirect VRAM (MM_INDEX/MM_DATA), WC VRAM streaming copy,
--  and IH DMA ring access helpers for radeon-gpu.drv.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_DCN315_Regs;
with Radeon_GPU_IP_Discovery;

package Radeon_GPU_MMIO is
   package R renames Radeon_GPU_DCN315_Regs;

   --  32-bit MMIO access inside mapped BAR5 (Radeon_GPU_Boot.MMIO_Virtual).
   function Read_MMIO (Byte_Offset : R.MMIO_Byte_Offset) return Unsigned_32;
   procedure Write_MMIO (Byte_Offset : R.MMIO_Byte_Offset; Value : Unsigned_32);

   --  Read/write by (IP Discovery dword base, register dword offset).
   --  Supports both direct BAR5 (< 512 KiB) and indirect MM_INDEX/MM_DATA
   --  register access (for SMN/high-segment registers such as MP1 SMU 13.0.5).
   function Read_Reg (Base_Dword, Rel_Dword : Unsigned_32) return Unsigned_32;
   procedure Write_Reg (Base_Dword, Rel_Dword, Value : Unsigned_32);

   function Read_Reg_Indirect (Base_Dword, Rel_Dword : Unsigned_32) return Unsigned_32;
   procedure Write_Reg_Indirect (Base_Dword, Rel_Dword, Value : Unsigned_32);

   --  SMN (System Management Network) 32-bit indirect access via NBIO 7.2/7.3
   --  BIF_BX0_PCIE_INDEX2 (0x0E) / PCIE_DATA2 (0x0F). Required for MP1 SMU 13.0.5
   --  mailbox registers (0x03B1_0508 / 0x03B1_0984 / 0x03B1_0988).
   function Read_SMN (SMN_Byte_Addr : Unsigned_32) return Unsigned_32;
   procedure Write_SMN (SMN_Byte_Addr, Value : Unsigned_32);

   --  Direct volatile 32/64-bit access inside mapped BAR0 VRAM (Radeon_GPU_Boot.VRAM_Virtual).
   function Read_VRAM_U32 (VRAM_Byte_Offset : Unsigned_64) return Unsigned_32;
   procedure Write_VRAM_U32 (VRAM_Byte_Offset : Unsigned_64; Value : Unsigned_32);
   function Read_VRAM_U64 (VRAM_Byte_Offset : Unsigned_64) return Unsigned_64;
   procedure Write_VRAM_U64 (VRAM_Byte_Offset : Unsigned_64; Value : Unsigned_64);

   --  Write 64-bit doorbell qword inside BAR2 (Radeon_GPU_Boot.Doorbell_Virtual)
   --  preceded by sfence so ring packet writes are visible before ring kick.
   procedure Write_Doorbell_64 (Byte_Offset : Unsigned_64; Value : Unsigned_64);

   --  Read 32-bit dword from VRAM at arbitrary 64-bit VRAM byte offset via
   --  NBIO MM_INDEX (bit 31 = VRAM) / MM_INDEX_HI / MM_DATA. Works regardless
   --  of BAR0 aperture size (e.g., reading IP Discovery at 2 GiB - 64 KiB
   --  through a 256 MiB BAR0).
   function Read_VRAM_Indirect_U32 (VRAM_Byte_Offset : Unsigned_64) return Unsigned_32;

   --  Read a blob of bytes from VRAM via indirect MM_INDEX/MM_DATA.
   procedure Read_VRAM_Indirect_Blob
     (VRAM_Byte_Offset : Unsigned_64;
      Into             : out Radeon_GPU_IP_Discovery.Blob_Bytes);

   --  Store fence (sfence) to drain Write-Combining buffers to VRAM before
   --  arming a DCN HUBP flip or cursor update.
   procedure Write_Fence;

   --  Full memory fence (mfence) before reading coherent DMA ring entries.
   procedure Read_Fence;

   --  Copy [Start_Row .. Start_Row + Row_Count - 1] (each Row_Bytes wide,
   --  8-byte aligned where possible) from cacheable WB source buffer to WC
   --  VRAM destination, followed by sfence.
   procedure Copy_Rows_To_WC
     (Src_Base, Dst_Base : Unsigned_64;
      Pitch_Bytes        : Natural;
      Start_Row          : Natural;
      Row_Count          : Natural);

   --  Copy a 2D pixel rectangle [Start_X .. Start_X + Width_Px - 1] x
   --  [Start_Y .. Start_Y + Row_Count - 1] (32-bit BGRA pixels) from cacheable
   --  WB source buffer to WC VRAM using ERMS/FSRM rep movsq + sfence.
   procedure Copy_Rect_To_WC
     (Src_Base, Dst_Base : Unsigned_64;
      Pitch_Bytes        : Natural;
      Start_X, Start_Y   : Natural;
      Width_Px           : Natural;
      Row_Count          : Natural);

   --  Fill a flat 32-bit BGRA buffer (both WB RAM or WC VRAM) with Color.
   procedure Fill_32 (Dst_Base : Unsigned_64; Byte_Count : Unsigned_64; Color : Unsigned_32);

   --  Copy a flat byte buffer (e.g., 256 KiB cursor) into WC VRAM + sfence.
   procedure Copy_Bytes_To_WC (Src_Base, Dst_Base, Byte_Count : Unsigned_64);

   --  Stream-read a flat byte buffer from WC BAR0 VRAM into WB RAM using
   --  CPUID-gated SSE4.1 MOVNTDQA (64-byte WC fill-buffer line bursts, ~50x
   --  faster than rep movsq on WC memory), falling back to 64-bit copy.
   procedure Copy_From_WC (Src_Base, Dst_Base, Byte_Count : Unsigned_64);

   --  Volatile 32-bit read/write in mapped DMA memory (IH ring & WPTR WB).
   function Read_DMA_U32 (Virt_Addr : Unsigned_64) return Unsigned_32;
   procedure Write_DMA_U32 (Virt_Addr : Unsigned_64; Value : Unsigned_32);
   procedure Zero_DMA (Virt_Addr : Unsigned_64; Byte_Count : Unsigned_64);
end Radeon_GPU_MMIO;
