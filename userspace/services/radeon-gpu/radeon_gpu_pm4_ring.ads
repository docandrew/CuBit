------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK GC 10.3.6 PM4 Type-3 & SDMA 5.2.6 command ring builders,
--  BAR2 64-bit Doorbell addressing, IH fence/trap matching, and 100 MHz
--  GPU timestamp watchdog (Phase 3 / RADEON-001.6).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_DCN315_Regs;

package Radeon_GPU_PM4_Ring with SPARK_Mode, Pure is
   package Regs renames Radeon_GPU_DCN315_Regs;

   ---------------------------------------------------------------------------
   --  NBIO 7.3.0 (NBIF base[2] = 0x0D20) Doorbell Aperture Control
   ---------------------------------------------------------------------------
   NBIO_Reg_Doorbell_Aper_En     : constant Unsigned_32 := 16#00C0#; -- bit 0 = BIF_DOORBELL_APER_EN

   ---------------------------------------------------------------------------
   --  GC 10.3.6 CP_RB0, RLC, GFXHUB 2.1 & SDMA 5.2.6 registers
   --  (all in GC base[0] = 0x1260 except RLC_CNTL in GC base[1] = 0xA000)
   ---------------------------------------------------------------------------
   GC_Reg_SDMA0_CNTL             : constant Unsigned_32 := 16#001C#; -- bit 1 = UTC_L1_ENABLE
   GC_Reg_SDMA0_SEM_WAIT_TIMER   : constant Unsigned_32 := 16#0021#;
   GC_Reg_SDMA0_STATUS           : constant Unsigned_32 := 16#0025#;
   GC_Reg_SDMA0_F32_CNTL         : constant Unsigned_32 := 16#002A#;
   GC_Reg_SDMA0_UTCL1_CNTL       : constant Unsigned_32 := 16#003C#;
   GC_Reg_SDMA0_UTCL1_PAGE       : constant Unsigned_32 := 16#0048#;
   GC_Reg_SDMA0_RB_CNTL          : constant Unsigned_32 := 16#0080#;
   GC_Reg_SDMA0_RB_BASE          : constant Unsigned_32 := 16#0081#;
   GC_Reg_SDMA0_RB_BASE_HI       : constant Unsigned_32 := 16#0082#;
   GC_Reg_SDMA0_RB_RPTR          : constant Unsigned_32 := 16#0083#;
   GC_Reg_SDMA0_RB_RPTR_HI       : constant Unsigned_32 := 16#0084#;
   GC_Reg_SDMA0_RB_WPTR          : constant Unsigned_32 := 16#0085#;
   GC_Reg_SDMA0_RB_WPTR_HI       : constant Unsigned_32 := 16#0086#;
   GC_Reg_SDMA0_WPTR_POLL_CNTL   : constant Unsigned_32 := 16#0087#; -- bit 2 = F32_POLL_ENABLE
   GC_Reg_SDMA0_RPTR_ADDR_HI     : constant Unsigned_32 := 16#0088#;
   GC_Reg_SDMA0_RPTR_ADDR_LO     : constant Unsigned_32 := 16#0089#;
   GC_Reg_SDMA0_IB_CNTL          : constant Unsigned_32 := 16#008A#; -- bit 0 = IB_ENABLE
   GC_Reg_SDMA0_DOORBELL         : constant Unsigned_32 := 16#0092#; -- bit 28 = ENABLE
   GC_Reg_SDMA0_DOORBELL_OFFSET  : constant Unsigned_32 := 16#00AB#;
   GC_Reg_SDMA0_WPTR_POLL_HI     : constant Unsigned_32 := 16#00B2#;
   GC_Reg_SDMA0_WPTR_POLL_LO     : constant Unsigned_32 := 16#00B3#;
   GC_Reg_SDMA0_MINOR_PTR_UPDATE : constant Unsigned_32 := 16#00B5#;

   GC_Reg_GRBM_CNTL              : constant Unsigned_32 := 16#0DA0#;
   GC_Reg_GRBM_STATUS            : constant Unsigned_32 := 16#0DA4#;
   GC_Reg_GRBM_SOFT_RESET        : constant Unsigned_32 := 16#0DA8#;
   GC_Reg_GRBM_GFX_CNTL          : constant Unsigned_32 := 16#0DC2#;
   GC_Reg_CP_STALLED_STAT3       : constant Unsigned_32 := 16#0F3C#;
   GC_Reg_CP_STALLED_STAT1       : constant Unsigned_32 := 16#0F3D#;
   GC_Reg_CP_STALLED_STAT2       : constant Unsigned_32 := 16#0F3E#;
   GC_Reg_CP_STAT                : constant Unsigned_32 := 16#0F40#;
   GC_Reg_CP_PFP_HEADER_DUMP     : constant Unsigned_32 := 16#0F42#;
   GC_Reg_CP_PFP_INSTR_PNTR      : constant Unsigned_32 := 16#0F45#;
   GC_Reg_CP_ME_INSTR_PNTR       : constant Unsigned_32 := 16#0F46#;
   GC_Reg_CP_CE_INSTR_PNTR       : constant Unsigned_32 := 16#0F47#;
   GC_Reg_CP_MEC_CNTL            : constant Unsigned_32 := 16#0F55#; -- Sienna Cichlid / GC 10.3.x
   GC_Reg_CP_ME_CNTL             : constant Unsigned_32 := 16#0F56#;
   GC_Reg_CP_RB0_RPTR            : constant Unsigned_32 := 16#0F60#;
   GC_Reg_CP_RB_WPTR_DELAY       : constant Unsigned_32 := 16#0F61#;
   GC_Reg_CP_RB_WPTR_POLL_CNTL   : constant Unsigned_32 := 16#0F62#;
   GC_Reg_SH_MEM_BASES           : constant Unsigned_32 := 16#10AA#;
   GC_Reg_SH_MEM_CONFIG          : constant Unsigned_32 := 16#10AD#;
   GC_Reg_DB_RING_CONTROL        : constant Unsigned_32 := 16#13BB#;

   --  Linux gfx_v10_0.c DEFAULT_SH_MEM_CONFIG:
   --  ADDRESS_MODE_64(0) | ALIGNMENT_MODE_UNALIGNED(3<<2) |
   --  RETRY_MODE_ALL(0) | INITIAL_INST_PREFETCH(3<<14) = 0x0000_C00C.
   Default_SH_MEM_Config         : constant Unsigned_32 := 16#0000_C00C#;
   --  Linux gmc_v10_0.c private=0x1000<<48 (bits 15:0), shared=0x2000<<48 (bits 31:16).
   Default_SH_MEM_Bases          : constant Unsigned_32 := 16#2000_1000#;
   GC_Reg_GCR_GENERAL_CNTL       : constant Unsigned_32 := 16#1580#;
   GC_Reg_UTCL1_CTRL             : constant Unsigned_32 := 16#1588#;
   GC_Reg_GCVM_L2_CNTL           : constant Unsigned_32 := 16#15BC#;
   GC_Reg_GCVM_L2_CNTL2          : constant Unsigned_32 := 16#15BD#;
   GC_Reg_GCVM_L2_CNTL3          : constant Unsigned_32 := 16#15BE#;
   GC_Reg_GCVM_L2_FAULT_CNTL     : constant Unsigned_32 := 16#15C4#;
   GC_Reg_PA_CL_ENHANCE          : constant Unsigned_32 := 16#1025#; -- GC base[0] golden
   GC_Reg_PA_SC_BINNER_TIMEOUT   : constant Unsigned_32 := 16#1070#; -- GC base[0] golden
   GC_Reg_PA_SC_ENHANCE_2        : constant Unsigned_32 := 16#107C#; -- GC base[0] golden
   GC_Reg_LDS_CONFIG             : constant Unsigned_32 := 16#10A2#; -- GC base[0] golden
   GC_Reg_SQG_CONFIG             : constant Unsigned_32 := 16#10BA#; -- GC base[0] golden
   GC_Reg_SX_DEBUG_1             : constant Unsigned_32 := 16#11B8#; -- GC base[0] golden
   GC_Reg_DB_DEBUG3              : constant Unsigned_32 := 16#13AE#; -- GC base[0] golden
   GC_Reg_DB_DEBUG4              : constant Unsigned_32 := 16#13AF#; -- GC base[0] golden
   GC_Reg_GB_ADDR_CONFIG         : constant Unsigned_32 := 16#13DE#; -- GC base[0] golden (0x42 on GC 10.3.6)
   GC_Reg_GCVM_L2_FAULT_DEF_LO   : constant Unsigned_32 := 16#15CB#;
   GC_Reg_GCVM_L2_FAULT_DEF_HI   : constant Unsigned_32 := 16#15CC#;
   GC_Reg_GCVM_L2_ID_APER_LO_LO  : constant Unsigned_32 := 16#15CE#;
   GC_Reg_GCVM_L2_ID_APER_LO_HI  : constant Unsigned_32 := 16#15CF#;
   GC_Reg_GCVM_L2_ID_APER_HI_LO  : constant Unsigned_32 := 16#15D0#;
   GC_Reg_GCVM_L2_ID_APER_HI_HI  : constant Unsigned_32 := 16#15D1#;
   GC_Reg_GCVM_L2_ID_PHYS_LO     : constant Unsigned_32 := 16#15D2#;
   GC_Reg_GCVM_L2_ID_PHYS_HI     : constant Unsigned_32 := 16#15D3#;
   GC_Reg_GCVM_L2_CNTL4          : constant Unsigned_32 := 16#15D4#;
   GC_Reg_GCVM_L2_CNTL5          : constant Unsigned_32 := 16#15DC#;
   GC_Reg_GCVM_INV_ENG0_RNG_LO   : constant Unsigned_32 := 16#1643#;
   GC_Reg_GCVM_INV_ENG0_RNG_HI   : constant Unsigned_32 := 16#1644#;
   GC_Reg_GCMC_VM_FB_OFFSET      : constant Unsigned_32 := 16#16E7#;
   GC_Reg_GCMC_VM_SYS_DEF_LSB    : constant Unsigned_32 := 16#16E8#;
   GC_Reg_GCMC_VM_SYS_DEF_MSB    : constant Unsigned_32 := 16#16E9#;
   GC_Reg_GCMC_VM_FB_BASE        : constant Unsigned_32 := 16#16FC#;
   GC_Reg_GCMC_VM_FB_TOP         : constant Unsigned_32 := 16#16FD#;
   GC_Reg_GCMC_VM_AGP_TOP        : constant Unsigned_32 := 16#16FE#;
   GC_Reg_GCMC_VM_AGP_BOT        : constant Unsigned_32 := 16#16FF#;
   GC_Reg_GCMC_VM_AGP_BASE       : constant Unsigned_32 := 16#1700#;
   GC_Reg_GCMC_VM_SYS_APER_LOW   : constant Unsigned_32 := 16#1701#;
   GC_Reg_GCMC_VM_SYS_APER_HIGH  : constant Unsigned_32 := 16#1702#;
   GC_Reg_GCMC_VM_MX_L1_TLB_CNTL : constant Unsigned_32 := 16#1703#;
   GC_Reg_CP_RB0_BASE            : constant Unsigned_32 := 16#1DE0#;
   GC_Reg_CP_RB0_CNTL            : constant Unsigned_32 := 16#1DE1#;
   GC_Reg_CP_RB0_RPTR_ADDR       : constant Unsigned_32 := 16#1DE3#;
   GC_Reg_CP_RB0_RPTR_ADDR_HI    : constant Unsigned_32 := 16#1DE4#;
   GC_Reg_CP_DEVICE_ID           : constant Unsigned_32 := 16#1DEB#;
   GC_Reg_CP_RB_VMID             : constant Unsigned_32 := 16#1DF1#;
   GC_Reg_CP_RB0_WPTR            : constant Unsigned_32 := 16#1DF4#;
   GC_Reg_CP_RB0_WPTR_HI         : constant Unsigned_32 := 16#1DF5#;
   GC_Reg_CP_RB_DOORBELL_LOWER   : constant Unsigned_32 := 16#1DFA#;
   GC_Reg_CP_RB_DOORBELL_UPPER   : constant Unsigned_32 := 16#1DFB#;
   GC_Reg_CP_MEC_DOORBELL_LOWER  : constant Unsigned_32 := 16#1DFC#;
   GC_Reg_CP_MEC_DOORBELL_UPPER  : constant Unsigned_32 := 16#1DFD#;
   GC_Reg_CP_INT_CNTL_RING0      : constant Unsigned_32 := 16#1E0A#; -- bit 26 = TIME_STAMP_INT_ENABLE
   CP_INT_TIME_STAMP_Enable      : constant Unsigned_32 := 16#0400_0000#;
   GC_Reg_CP_PQ_WPTR_POLL_CNTL   : constant Unsigned_32 := 16#1E23#;
   GC_Reg_CP_MAX_CONTEXT         : constant Unsigned_32 := 16#1E4E#;
   GC_Reg_CP_RB0_BASE_HI         : constant Unsigned_32 := 16#1E51#;
   GC_Reg_CP_PQ_STATUS           : constant Unsigned_32 := 16#1E58#;
   --  GC 10.3.6 Async GFX HQD / MQD register block (0x1E7E..0x1E9A, GC base[0]).
   GC_Reg_CP_GFX_MQD_BASE_LO     : constant Unsigned_32 := 16#1E7E#;
   GC_Reg_CP_GFX_MQD_BASE_HI     : constant Unsigned_32 := 16#1E7F#;
   GC_Reg_CP_GFX_HQD_ACTIVE      : constant Unsigned_32 := 16#1E80#;
   GC_Reg_CP_GFX_HQD_VMID        : constant Unsigned_32 := 16#1E81#;
   GC_Reg_CP_GFX_HQD_PRIORITY    : constant Unsigned_32 := 16#1E84#;
   GC_Reg_CP_GFX_HQD_QUANTUM     : constant Unsigned_32 := 16#1E85#;
   GC_Reg_CP_GFX_HQD_BASE        : constant Unsigned_32 := 16#1E86#;
   GC_Reg_CP_GFX_HQD_BASE_HI     : constant Unsigned_32 := 16#1E87#;
   GC_Reg_CP_GFX_HQD_RPTR        : constant Unsigned_32 := 16#1E88#;
   GC_Reg_CP_GFX_HQD_RPTR_LO     : constant Unsigned_32 := 16#1E89#;
   GC_Reg_CP_GFX_HQD_RPTR_HI     : constant Unsigned_32 := 16#1E8A#;
   GC_Reg_CP_RB_WPTR_POLL_LO     : constant Unsigned_32 := 16#1E8B#;
   GC_Reg_CP_RB_WPTR_POLL_HI     : constant Unsigned_32 := 16#1E8C#;
   GC_Reg_CP_RB_DOORBELL_CNTL    : constant Unsigned_32 := 16#1E8D#; -- bit 30 = DOORBELL_EN
   GC_Reg_CP_GFX_HQD_OFFSET      : constant Unsigned_32 := 16#1E8E#;
   GC_Reg_CP_GFX_HQD_CNTL        : constant Unsigned_32 := 16#1E8F#;
   GC_Reg_CP_GFX_HQD_WPTR        : constant Unsigned_32 := 16#1E91#;
   GC_Reg_CP_GFX_HQD_WPTR_HI     : constant Unsigned_32 := 16#1E92#;
   GC_Reg_CP_GFX_HQD_MAPPED      : constant Unsigned_32 := 16#1E94#;
   GC_Reg_CP_GFX_MQD_CONTROL     : constant Unsigned_32 := 16#1E9A#;
   GC_Reg_CP_RB_ACTIVE           : constant Unsigned_32 := 16#1F40#;
   GC_Reg_CP_RB1_ACTIVE          : constant Unsigned_32 := 16#1F41#;
   GC_Reg_CPF_GCR_CNTL           : constant Unsigned_32 := 16#1F53#;
   --  GC 10.3.6 MEC1 KIQ HQD registers (GC base[0], banked by GRBM_GFX_CNTL ME=1).
   GC_Reg_CP_MQD_BASE_LO         : constant Unsigned_32 := 16#1FA9#;
   GC_Reg_CP_MQD_BASE_HI         : constant Unsigned_32 := 16#1FAA#;
   GC_Reg_CP_HQD_ACTIVE          : constant Unsigned_32 := 16#1FAB#;
   GC_Reg_CP_HQD_VMID            : constant Unsigned_32 := 16#1FAC#;
   GC_Reg_CP_HQD_PERSISTENT      : constant Unsigned_32 := 16#1FAD#;
   GC_Reg_CP_HQD_PQ_BASE         : constant Unsigned_32 := 16#1FB1#;
   GC_Reg_CP_HQD_PQ_BASE_HI      : constant Unsigned_32 := 16#1FB2#;
   GC_Reg_CP_HQD_PQ_RPTR         : constant Unsigned_32 := 16#1FB3#;
   GC_Reg_CP_HQD_PQ_RPTR_LO      : constant Unsigned_32 := 16#1FB4#;
   GC_Reg_CP_HQD_PQ_RPTR_HI      : constant Unsigned_32 := 16#1FB5#;
   GC_Reg_CP_HQD_PQ_WPTR_POLL_LO : constant Unsigned_32 := 16#1FB6#;
   GC_Reg_CP_HQD_PQ_WPTR_POLL_HI : constant Unsigned_32 := 16#1FB7#;
   GC_Reg_CP_HQD_PQ_DOORBELL     : constant Unsigned_32 := 16#1FB8#;
   GC_Reg_CP_HQD_PQ_CONTROL      : constant Unsigned_32 := 16#1FBA#;
   GC_Reg_CP_MQD_CONTROL         : constant Unsigned_32 := 16#1FCB#;
   GC_Reg_CP_HQD_EOP_BASE        : constant Unsigned_32 := 16#1FCE#;
   GC_Reg_CP_HQD_EOP_BASE_HI     : constant Unsigned_32 := 16#1FCF#;
   GC_Reg_CP_HQD_EOP_CONTROL     : constant Unsigned_32 := 16#1FD0#;
   GC_Reg_CP_HQD_PQ_WPTR_LO      : constant Unsigned_32 := 16#1FDF#;
   GC_Reg_CP_HQD_PQ_WPTR_HI      : constant Unsigned_32 := 16#1FE0#;
   GC_Reg_SCRATCH_REG0           : constant Unsigned_32 := 16#2040#; -- GC base[1] = 0xA000
   GC_Reg_GL1_PIPE_STEER         : constant Unsigned_32 := 16#2D10#; -- GC base[1] golden
   GC_Reg_CH_PIPE_STEER          : constant Unsigned_32 := 16#2D90#; -- GC base[1] golden
   GC_Reg_GL2C_ADDR_MATCH_MASK   : constant Unsigned_32 := 16#2E03#; -- GC base[1] golden
   GC_Reg_GL2C_CM_CTRL1          : constant Unsigned_32 := 16#2E08#; -- GC base[1] golden
   GC_Reg_GL2A_ADDR_MATCH_MASK   : constant Unsigned_32 := 16#2E21#; -- GC base[1] golden
   GC_Reg_GL2_PIPE_STEER_0       : constant Unsigned_32 := 16#2E25#; -- GC base[1] golden
   GC_Reg_GL2_PIPE_STEER_1       : constant Unsigned_32 := 16#2E26#; -- GC base[1] golden
   GC_Reg_RLC_CNTL               : constant Unsigned_32 := 16#4C00#; -- GC base[1] = 0xA000!
   GC_Reg_RLC_PG_CNTL            : constant Unsigned_32 := 16#4C43#; -- GC base[1], bit 23 = disable SMU handshake
   GC_Reg_RLC_SRM_CNTL           : constant Unsigned_32 := 16#4C80#; -- GC base[1] = 0xA000
   GC_Reg_RLC_SAFE_MODE          : constant Unsigned_32 := 16#4CA0#; -- GC base[1], Sienna Cichlid / GC 10.3.x
   GC_Reg_RLC_CP_SCHEDULERS      : constant Unsigned_32 := 16#4CA1#; -- GC base[1], KIQ scheduler assignment
   GC_Reg_RLC_CSIB_ADDR_LO       : constant Unsigned_32 := 16#4CA2#; -- GC base[1]
   GC_Reg_RLC_CSIB_ADDR_HI       : constant Unsigned_32 := 16#4CA3#; -- GC base[1]
   GC_Reg_RLC_CSIB_LENGTH        : constant Unsigned_32 := 16#4CA4#; -- GC base[1]
   GC_Reg_RLC_BOOTLOAD_STATUS    : constant Unsigned_32 := 16#4E8D#; -- GC base[1], bit 31 = COMPLETE
   GC_Reg_CGTT_SPI_CS_CLK_CTRL   : constant Unsigned_32 := 16#507C#; -- GC base[1] golden
   GC_Reg_CP_PFP_IC_BASE_LO      : constant Unsigned_32 := 16#5840#; -- GC base[1]
   GC_Reg_CP_PFP_IC_BASE_HI      : constant Unsigned_32 := 16#5841#; -- GC base[1]
   GC_Reg_CP_PFP_IC_BASE_CNTL    : constant Unsigned_32 := 16#5842#; -- GC base[1]
   GC_Reg_CP_ME_IC_BASE_LO       : constant Unsigned_32 := 16#5844#; -- GC base[1]
   GC_Reg_CP_ME_IC_BASE_HI       : constant Unsigned_32 := 16#5845#; -- GC base[1]
   GC_Reg_CP_ME_IC_BASE_CNTL     : constant Unsigned_32 := 16#5846#; -- GC base[1]
   GC_Reg_CP_CE_IC_BASE_LO       : constant Unsigned_32 := 16#5848#; -- GC base[1]
   GC_Reg_CP_CE_IC_BASE_HI       : constant Unsigned_32 := 16#5849#; -- GC base[1]
   GC_Reg_CP_CE_IC_BASE_CNTL     : constant Unsigned_32 := 16#584A#; -- GC base[1]
   GC_Reg_CP_CPC_IC_BASE_LO      : constant Unsigned_32 := 16#584C#; -- GC base[1]
   GC_Reg_CP_CPC_IC_BASE_HI      : constant Unsigned_32 := 16#584D#; -- GC base[1]
   GC_Reg_CP_CPC_IC_BASE_CNTL    : constant Unsigned_32 := 16#584E#; -- GC base[1]

   --  GC 10.3.x CP_RB_DOORBELL_RANGE_UPPER_Sienna_Cichlid_MASK (gfx_v10_0.c).
   CP_RB_Doorbell_Upper_GC10_3   : constant Unsigned_32 := 16#0000_0FFC#;

   --  Encode CP_RB0_CNTL: RB_BUFSZ = log2(Ring_Bytes / 8) in [5:0] (13 for 64 KiB,
   --  11 for 16 KiB), RB_BLKSZ = 9 in [13:8], RB_NO_UPDATE (bit 27) when disabled.
   function Encode_CP_RB0_CNTL (Log2_Qwords : Natural; Enable : Boolean) return Unsigned_32 is
     ((Unsigned_32 (Log2_Qwords) and 16#3F#)
      or Shift_Left (Unsigned_32'(9), 8)
      or (if Enable then 0 else 16#0800_0000#))
     with Pre => Log2_Qwords <= 31;

   --  Encode SDMA0_GFX_RB_CNTL: RB_ENABLE (bit 0), RB_SIZE = log2(Ring_Bytes/4) in [5:1],
   --  RPTR_WRITEBACK_ENABLE (bit 12), RPTR_WRITEBACK_TIMER=4 in [20:16],
   --  RB_PRIV=1 (bit 23 = 0x0080_0000, preserved per mmSDMA0_GFX_RB_CNTL_DEFAULT).
   function Encode_SDMA_RB_CNTL (Log2_Dwords : Natural; Enable : Boolean) return Unsigned_32 is
     ((if Enable then Unsigned_32'(1) else 0)
      or Shift_Left (Unsigned_32 (Log2_Dwords) and 16#1F#, 1)
      or 16#0000_1000#
      or Shift_Left (Unsigned_32'(4), 16)
      or 16#0080_0000#)
     with Pre => Log2_Dwords <= 31;

   --  Encode CP_RB_DOORBELL_CONTROL (GC 10.3.6 gc_10_3_0_sh_mask.h):
   --  DOORBELL_EN (bit 30 = 0x4000_0000) | DOORBELL_OFFSET (dword index << 2) in [27:2].
   function Encode_CP_Doorbell_Cntl (Qword_Slot : Unsigned_32; Enable : Boolean) return Unsigned_32 is
     ((if Enable then Unsigned_32'(16#4000_0000#) else 0)
      or Shift_Left ((Qword_Slot * 2) and 16#03FF_FFFF#, 2));

   --  Encode SDMA0_GFX_DOORBELL (GC 10.3.6 gc_10_3_0_sh_mask.h):
   --  ENABLE (bit 28 = 0x1000_0000).
   function Encode_SDMA_Doorbell_Cntl (Enable : Boolean) return Unsigned_32 is
     (if Enable then Unsigned_32'(16#1000_0000#) else 0);

   function Encode_SDMA_Doorbell_Offset (Qword_Slot : Unsigned_32) return Unsigned_32 is
     (Shift_Left ((Qword_Slot * 2) and 16#03FF_FFFF#, 2));

   --  IH client & source IDs for GC CP EOP fence and SDMA0 trap IRQs (soc15_ih_clientid.h).
   SOC15_IH_CLIENTID_SDMA0      : constant Unsigned_8 := 16#08#;
   SOC15_IH_CLIENTID_GRBM_CP    : constant Unsigned_8 := 16#14#;
   CP_SRCID_EOP_Interrupt       : constant Unsigned_8 := 181; -- 0xB5
   SDMA_SRCID_Trap_Interrupt    : constant Unsigned_8 := 224; -- 0xE0

   function Is_GFX_EOP_IRQ (Item : Regs.IH_IV_Entry) return Boolean is
     (Item.Client_ID = SOC15_IH_CLIENTID_GRBM_CP
      and then Item.Src_ID = CP_SRCID_EOP_Interrupt);

   function Is_SDMA0_Trap_IRQ (Item : Regs.IH_IV_Entry) return Boolean is
     (Item.Client_ID = SOC15_IH_CLIENTID_SDMA0
      and then Item.Src_ID = SDMA_SRCID_Trap_Interrupt);

   ---------------------------------------------------------------------------
   --  Standard AMD BAR2 Doorbell slot indices (in 64-bit qwords = 8 bytes)
   ---------------------------------------------------------------------------
   type Engine_Kind is (Engine_GFX, Engine_Compute, Engine_SDMA0);

   --  BAR2 is 2 MiB (262,144 qword slots). AMDGPU_NAVI10_DOORBELL_ASSIGNMENT:
   --  GFX_RING0 = 0x08B, MEC_RING0 = 0x003, sDMA_ENGINE0 = 0x100.
   Doorbell_Qword_Index : constant array (Engine_Kind) of Unsigned_32 :=
     [Engine_GFX     => 16#008B#,
      Engine_Compute => 16#0003#,
      Engine_SDMA0   => 16#0100#];

   Doorbell_BAR_Bytes : constant Unsigned_64 := 2 * 1_024 * 1_024;

   function Doorbell_Byte_Offset (E : Engine_Kind) return Unsigned_64 is
     (Unsigned_64 (Doorbell_Qword_Index (E)) * 8)
     with Post => Doorbell_Byte_Offset'Result <= Doorbell_BAR_Bytes - 8;

   ---------------------------------------------------------------------------
   --  PM4 Type-3 packet opcodes (nvd.h / gfx_v10_0.c)
   ---------------------------------------------------------------------------
   PM4_Packet_Type3        : constant Unsigned_32 := 16#C000_0000#;
   PM4_OP_NOP              : constant Unsigned_8  := 16#10#;
   PM4_OP_CONTEXT_CONTROL  : constant Unsigned_8  := 16#28#;
   PM4_OP_WRITE_DATA       : constant Unsigned_8  := 16#37#;
   PM4_OP_WAIT_REG_MEM     : constant Unsigned_8  := 16#3C#;
   PM4_OP_INDIRECT_BUFFER  : constant Unsigned_8  := 16#3F#;
   PM4_OP_PFP_SYNC_ME      : constant Unsigned_8  := 16#42#;
   PM4_OP_RELEASE_MEM      : constant Unsigned_8  := 16#49#;
   PM4_OP_ACQUIRE_MEM      : constant Unsigned_8  := 16#58#;
   PM4_OP_SWITCH_BUFFER    : constant Unsigned_8  := 16#8B#;

   --  Encode a PM4 Type-3 header for Payload_Dwords (1 .. 16384).
   function PM4_Header
     (Opcode         : Unsigned_8;
      Payload_Dwords : Positive;
      Shader_Compute : Boolean := False) return Unsigned_32
     with Pre  => Payload_Dwords <= 16_384,
          Post => (PM4_Header'Result and 16#C000_0000#) = PM4_Packet_Type3
                  and then Unsigned_8 (Shift_Right (PM4_Header'Result, 8) and 16#FF#) = Opcode;

   type DW_Array is array (Natural range <>) of Unsigned_32;

   --  PM4 packet builders (fixed-size return arrays — zero heap allocation).
   subtype PM4_Context_Control    is DW_Array (0 .. 2);
   subtype PM4_PFP_Sync_ME        is DW_Array (0 .. 1);
   subtype PM4_Switch_Buffer      is DW_Array (0 .. 1);
   subtype PM4_IB_Packet          is DW_Array (0 .. 3);
   subtype PM4_Write_Data_64      is DW_Array (0 .. 5);
   subtype PM4_Release_Mem_64     is DW_Array (0 .. 7);
   subtype PM4_Wait_Reg_Mem       is DW_Array (0 .. 6);
   subtype PM4_Acquire_Mem        is DW_Array (0 .. 7);

   function Build_PM4_NOP return Unsigned_32 is
     (PM4_Packet_Type3 or 16#3FFF_0000# or Shift_Left (Unsigned_32 (PM4_OP_NOP), 8));

   --  Emit PACKET3_CONTEXT_CONTROL per gfx_v10_0_ring_emit_cntxcntl.
   function Build_PM4_Context_Control (Has_Ctx_Switch : Boolean := True) return PM4_Context_Control;

   --  Emit PACKET3_PFP_SYNC_ME (stalls PFP until ME finishes prior ACQUIRE_MEM / writes).
   function Build_PM4_PFP_Sync_ME return PM4_PFP_Sync_ME;

   --  Emit PACKET3_SWITCH_BUFFER (advances DE/CE state buffer after GFX IB).
   function Build_PM4_Switch_Buffer return PM4_Switch_Buffer;

   function Build_PM4_Indirect_Buffer
     (IB_GPU_Addr : Unsigned_64;
      IB_Dwords   : Positive;
      VMID        : Natural;
      Compute     : Boolean := False) return PM4_IB_Packet
     with Pre => IB_GPU_Addr mod 4 = 0
                 and then IB_Dwords <= 16#000F_FFFF#
                 and then VMID <= 15;

   function Build_PM4_Write_Data_64
     (Dst_GPU_Addr : Unsigned_64;
      Value        : Unsigned_64) return PM4_Write_Data_64
     with Pre => Dst_GPU_Addr mod 8 = 0;

   --  Emit CACHE_FLUSH_AND_INV_TS_EVENT + 64-bit fence write + optional IH IRQ.
   function Build_PM4_Release_Mem_64
     (Fence_GPU_Addr : Unsigned_64;
      Fence_Value    : Unsigned_64;
      Trigger_IRQ    : Boolean := True;
      Compute        : Boolean := False) return PM4_Release_Mem_64
     with Pre => Fence_GPU_Addr mod 8 = 0;

   --  Wait until *(Addr) >= Reference (GPU-side timeline semaphore wait).
   function Build_PM4_Wait_Ge_32
     (Addr_GPU  : Unsigned_64;
      Reference : Unsigned_32) return PM4_Wait_Reg_Mem
     with Pre => Addr_GPU mod 4 = 0;

   --  Full GL1 + GL2 + L2 metadata cache flush/invalidate barrier.
   function Build_PM4_Acquire_Mem_Full return PM4_Acquire_Mem;

   --  Full GC 10.3.6 / GFX10 Clear-State Indirect Buffer (CSB), bit-for-bit
   --  matching Linux gfx_v10_0_get_csb_buffer / clearstate_gfx10.h (8 context
   --  extents, 921 context registers + PA_SC_TILE_STEERING_OVERRIDE = 949 DWs).
   GFX10_CSB_Dwords : constant := 949;
   subtype GFX10_CSB_Buffer is DW_Array (0 .. GFX10_CSB_Dwords - 1);

   function Build_GFX10_Clear_State_Buffer
     (Tile_Steering_Override : Unsigned_32 := 0) return GFX10_CSB_Buffer
     with Post => Build_GFX10_Clear_State_Buffer'Result (0) = 16#C000_4A00#
                  and then Build_GFX10_Clear_State_Buffer'Result (1) = 16#2000_0000#
                  and then Build_GFX10_Clear_State_Buffer'Result (GFX10_CSB_Dwords - 4) = 16#C000_4A00#
                  and then Build_GFX10_Clear_State_Buffer'Result (GFX10_CSB_Dwords - 3) = 16#3000_0000#
                  and then Build_GFX10_Clear_State_Buffer'Result (GFX10_CSB_Dwords - 2) = 16#C000_1200#
                  and then Build_GFX10_Clear_State_Buffer'Result (GFX10_CSB_Dwords - 1) = 0;

   ---------------------------------------------------------------------------
   --  SDMA 5.2.6 packet builders (navi10_sdma_pkt_open.h / sdma_v5_2.c)
   ---------------------------------------------------------------------------
   SDMA_OP_NOP        : constant Unsigned_8 := 16#00#;
   SDMA_OP_COPY       : constant Unsigned_8 := 16#01#;
   SDMA_OP_WRITE      : constant Unsigned_8 := 16#02#;
   SDMA_OP_FENCE      : constant Unsigned_8 := 16#05#;
   SDMA_OP_TRAP       : constant Unsigned_8 := 16#06#;
   SDMA_OP_CONST_FILL : constant Unsigned_8 := 16#0B#; -- 11 (0x02 is SDMA_OP_WRITE!)
   SDMA_SUBOP_COPY_LINEAR_SUBWIN : constant Unsigned_8 := 16#04#;

   subtype SDMA_Copy_Packet   is DW_Array (0 .. 6);
   subtype SDMA_Subwin_Packet is DW_Array (0 .. 12);
   subtype SDMA_Fill_Packet   is DW_Array (0 .. 4);
   subtype SDMA_Fence_Packet  is DW_Array (0 .. 7); -- 2x 32-bit UC fences = 64-bit
   subtype SDMA_Trap_Packet   is DW_Array (0 .. 1); -- 2 dwords: op + int_context

   function Build_SDMA_Copy
     (Src_GPU_Addr : Unsigned_64;
      Dst_GPU_Addr : Unsigned_64;
      Byte_Count   : Positive) return SDMA_Copy_Packet
     with Pre => Byte_Count <= 16#0040_0000#; -- max 4 MiB linear copy/pkt

   --  SDMA 5.2.6 2D linear sub-window copy (32-bit BGRA, elementsize=2,
   --  pitch_shift=13, 13 dwords; Mesa ac_cmdbuf_sdma.c / navi10_sdma_pkt_open.h).
   function Build_SDMA_Copy_Subwin_32
     (Src_Base_MC  : Unsigned_64;
      Dst_Base_MC  : Unsigned_64;
      Pitch_Pixels : Positive;
      Slice_Pixels : Positive;
      X, Y         : Natural;
      Width, Height : Positive) return SDMA_Subwin_Packet
     with Pre => Pitch_Pixels <= 16_384
                 and then Slice_Pixels <= 268_435_456
                 and then X <= 16_383 and then Y <= 16_383
                 and then Width <= 16_384 and then Height <= 16_384;

   function Build_SDMA_Const_Fill
     (Dst_GPU_Addr : Unsigned_64;
      Fill_Word    : Unsigned_32;
      Byte_Count   : Positive) return SDMA_Fill_Packet
     with Pre => Dst_GPU_Addr mod 4 = 0
                 and then Byte_Count mod 4 = 0
                 and then Byte_Count <= 16#0040_0000#;

   function Build_SDMA_Fence_64
     (Fence_GPU_Addr : Unsigned_64;
      Fence_Value    : Unsigned_64) return SDMA_Fence_Packet
     with Pre => Fence_GPU_Addr mod 8 = 0;

   function Build_SDMA_Trap return SDMA_Trap_Packet is
     ([0 => Unsigned_32 (SDMA_OP_TRAP), 1 => 0]);

   ---------------------------------------------------------------------------
   --  Ring Buffer State Machine & 100 MHz GPU Timestamp Watchdog
   ---------------------------------------------------------------------------
   --  16 KiB ring = 4096 dwords (power of two).
   Ring_Dwords     : constant := 4_096;
   Ring_Bytes      : constant := Ring_Dwords * 4;
   Ring_Mask       : constant Unsigned_64 := Unsigned_64 (Ring_Dwords - 1);

   --  100 MHz GPU reference clock -> 100 ticks/us; 2 second hang watchdog.
   GPU_Clock_MHz       : constant Unsigned_64 := 100;
   Watchdog_Timeout_Us : constant Unsigned_64 := 2_000_000;

   type Ring_State is record
      Engine           : Engine_Kind := Engine_GFX;
      Initialized      : Boolean     := False;
      WPTR_Dwords      : Unsigned_64 := 0; -- free-running 64-bit dword counter
      RPTR_Dwords      : Unsigned_64 := 0; -- last observed hardware RPTR
      Submitted_Fence  : Unsigned_64 := 0;
      Completed_Fence  : Unsigned_64 := 0;
      Oldest_Submit_Us : Unsigned_64 := 0;
      Total_Submits    : Unsigned_64 := 0;
      Watchdog_Trips   : Unsigned_64 := 0;
      Faulted          : Boolean     := False;
   end record;

   function In_Flight_Dwords (R : Ring_State) return Unsigned_64 is
     (if R.WPTR_Dwords >= R.RPTR_Dwords then R.WPTR_Dwords - R.RPTR_Dwords else Ring_Dwords);

   function Free_Dwords (R : Ring_State) return Unsigned_64 is
     (if In_Flight_Dwords (R) >= Unsigned_64 (Ring_Dwords)
      then 0
      else Unsigned_64 (Ring_Dwords) - In_Flight_Dwords (R));

   function Has_Space (R : Ring_State; Needed : Positive) return Boolean is
     (R.Initialized and then not R.Faulted
      and then Unsigned_64 (Needed) + 16 <= Free_Dwords (R));

   function Ring_Slot (WPTR : Unsigned_64) return Natural is
     (Natural (WPTR and Ring_Mask))
     with Post => Ring_Slot'Result < Ring_Dwords;

   procedure Init_Ring (R : out Ring_State; Engine : Engine_Kind)
     with Post => R.Initialized and then not R.Faulted
                  and then R.Engine = Engine
                  and then R.WPTR_Dwords = 0
                  and then R.Submitted_Fence = 0;

   --  Reserve Needed dwords in the ring and advance Submitted_Fence by 1.
   --  Returns Start_WPTR (write index before advance) and Doorbell_WPTR
   --  (the 64-bit value to write to BAR2 Doorbell after sfence).
   procedure Reserve_Submit
     (R             : in out Ring_State;
      Needed_Dwords : Positive;
      Now_Us        : Unsigned_64;
      Start_WPTR    : out Unsigned_64;
      Doorbell_WPTR : out Unsigned_64;
      Issued_Fence  : out Unsigned_64)
     with Pre  => Has_Space (R, Needed_Dwords)
                  and then R.WPTR_Dwords <= Unsigned_64'Last - Unsigned_64 (Needed_Dwords)
                  and then R.Submitted_Fence < Unsigned_64'Last,
          Post => R.WPTR_Dwords = R.WPTR_Dwords'Old + Unsigned_64 (Needed_Dwords)
                  and then R.Submitted_Fence = R.Submitted_Fence'Old + 1
                  and then Issued_Fence = R.Submitted_Fence
                  and then Doorbell_WPTR = R.WPTR_Dwords;

   --  Observe completed hardware fence and RPTR.
   procedure Observe_Progress
     (R              : in out Ring_State;
      Observed_Fence : Unsigned_64;
      Observed_RPTR  : Unsigned_64;
      Now_Us         : Unsigned_64)
     with Pre  => R.Completed_Fence <= R.Submitted_Fence,
          Post => R.Completed_Fence >= R.Completed_Fence'Old
                  and then R.Completed_Fence <= R.Submitted_Fence;

   --  Evaluate the 100 MHz / monotonic hang watchdog. Sets Faulted := True if
   --  submitted work exceeds Watchdog_Timeout_Us without completing.
   procedure Check_Watchdog
     (R       : in out Ring_State;
      Now_Us  : Unsigned_64;
      Tripped : out Boolean);

   ---------------------------------------------------------------------------
   --  GC 10.3.6 / SDMA 5.2.6 Bounded Soft-Reset & Hang Recovery State Machine
   ---------------------------------------------------------------------------
   --  GRBM_SOFT_RESET bits (gc_10_3_0_sh_mask.h):
   --    bit 0 = CP, bit 1 = GFX, bit 2 = CPF, bit 3 = CPC, bit 4 = CPG,
   --    bit 23 = SDMA0 (0x0080_0000, verified on Chungus GC 10.3.6).
   GRBM_Soft_Reset_GFX_Mask   : constant Unsigned_32 := 16#0000_001F#;
   GRBM_Soft_Reset_SDMA0_Bit  : constant Unsigned_32 := 16#0080_0000#;
   GCVM_L2_Fault_Clear_Bit    : constant Unsigned_32 := 16#0000_0001#;

   Max_Soft_Resets_Per_Window : constant Natural     := 3;
   Reset_Window_Ms            : constant Unsigned_64 := 60_000;

   type Recovery_Action is
     (Recovery_None,
      Recovery_Soft_Reset_Engine,
      Recovery_Degrade_Engine);

   type Hang_Recovery_State is record
      Engine          : Engine_Kind := Engine_GFX;
      Total_Hangs     : Unsigned_64 := 0;
      Total_Resets    : Unsigned_64 := 0;
      Reset_Successes : Unsigned_64 := 0;
      Reset_Failures  : Unsigned_64 := 0;
      Window_Start_Ms : Unsigned_64 := 0;
      Window_Resets   : Natural range 0 .. Max_Soft_Resets_Per_Window := 0;
      Last_Reset_Ms   : Unsigned_64 := 0;
      Degraded        : Boolean     := False;
   end record;

   procedure Init_Hang_Recovery
     (State  : out Hang_Recovery_State;
      Engine : Engine_Kind)
     with Post => State.Engine = Engine and then not State.Degraded
                  and then State.Window_Resets = 0;

   --  Record an engine hang and decide whether a bounded soft reset is
   --  permitted within the current 60 s window or the engine must degrade.
   procedure Note_Engine_Hang
     (State  : in out Hang_Recovery_State;
      Now_Ms : Unsigned_64;
      Action : out Recovery_Action)
     with Post =>
       (if Action = Recovery_Degrade_Engine then State.Degraded) and then
       (if Action = Recovery_Soft_Reset_Engine then not State.Degraded);

   procedure Record_Reset_Outcome
     (State     : in out Hang_Recovery_State;
      Succeeded : Boolean)
     with Post => State.Degraded = not Succeeded;

   --  Reset ring WPTR/RPTR after hardware soft-reset while preserving
   --  monotonic fence numbering so no client fence ever moves backwards.
   procedure Reset_Ring_After_Hang
     (R               : in out Ring_State;
      Preserved_Fence : Unsigned_64)
     with Pre  => Preserved_Fence >= R.Completed_Fence,
          Post => R.Initialized and then not R.Faulted
                  and then R.WPTR_Dwords = 0 and then R.RPTR_Dwords = 0
                  and then R.Submitted_Fence = Preserved_Fence
                  and then R.Completed_Fence = Preserved_Fence;
end Radeon_GPU_PM4_Ring;
