------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of GC 10.3.6 PM4 Type-3 & SDMA 5.2.6 command
--  packet builders, ring management, and watchdog state machine.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_PM4_Ring with SPARK_Mode is
   function PM4_Header
     (Opcode         : Unsigned_8;
      Payload_Dwords : Positive;
      Shader_Compute : Boolean := False) return Unsigned_32
   is
      Count_M1 : constant Unsigned_32 := Unsigned_32 (Payload_Dwords - 1);
      Shader_B : constant Unsigned_32 := (if Shader_Compute then 16#0000_0002# else 0);
   begin
      return PM4_Packet_Type3
        or Shift_Left (Count_M1 and 16#3FFF#, 16)
        or Shift_Left (Unsigned_32 (Opcode), 8)
        or Shader_B;
   end PM4_Header;

   function Build_PM4_Context_Control (Has_Ctx_Switch : Boolean := True) return PM4_Context_Control is
      --  Per gfx_v10_0_ring_emit_cntxcntl:
      --  bit 31 = load_enable, plus on ctx switch:
      --  0x8001 (global_config & global_uconfig) | 0x0100_0000 (cs_sh_regs) |
      --  0x0001_0002 (per_context_state & gfx_sh_regs).
      DW1 : constant Unsigned_32 :=
        16#8000_0000# or (if Has_Ctx_Switch then Unsigned_32'(16#0101_8003#) else 0);
   begin
      return
        [0 => PM4_Header (PM4_OP_CONTEXT_CONTROL, 2),
         1 => DW1,
         2 => 0];
   end Build_PM4_Context_Control;

   function Build_PM4_PFP_Sync_ME return PM4_PFP_Sync_ME is
   begin
      return
        [0 => PM4_Header (PM4_OP_PFP_SYNC_ME, 1),
         1 => 0];
   end Build_PM4_PFP_Sync_ME;

   function Build_PM4_Switch_Buffer return PM4_Switch_Buffer is
   begin
      return
        [0 => PM4_Header (PM4_OP_SWITCH_BUFFER, 1),
         1 => 0];
   end Build_PM4_Switch_Buffer;

   function Build_PM4_Indirect_Buffer
     (IB_GPU_Addr : Unsigned_64;
      IB_Dwords   : Positive;
      VMID        : Natural;
      Compute     : Boolean := False) return PM4_IB_Packet
   is
      Addr_Lo : constant Unsigned_32 := Unsigned_32 (IB_GPU_Addr and 16#FFFF_FFFC#);
      Addr_Hi : constant Unsigned_32 := Unsigned_32 (Shift_Right (IB_GPU_Addr, 32) and 16#FFFF#);
      Size_W  : constant Unsigned_32 :=
        (Unsigned_32 (IB_Dwords) and 16#000F_FFFF#)
        or Shift_Left (Unsigned_32 (VMID) and 16#0F#, 24);
   begin
      return
        [0 => PM4_Header (PM4_OP_INDIRECT_BUFFER, 3, Shader_Compute => Compute),
         1 => Addr_Lo,
         2 => Addr_Hi,
         3 => Size_W];
   end Build_PM4_Indirect_Buffer;

   function Build_PM4_Write_Data_64
     (Dst_GPU_Addr : Unsigned_64;
      Value        : Unsigned_64) return PM4_Write_Data_64
   is
      --  DST_SEL = 5 (memory), WR_CONFIRM = 1 (bit 20), CACHE_POLICY = 3 (bypass, bits 26:25),
      --  ENGINE_SEL = 0 (ME, bits 31:30).
      Control : constant Unsigned_32 := 16#0610_0500#;
   begin
      return
        [0 => PM4_Header (PM4_OP_WRITE_DATA, 5),
         1 => Control,
         2 => Unsigned_32 (Dst_GPU_Addr and 16#FFFF_FFF8#),
         3 => Unsigned_32 (Shift_Right (Dst_GPU_Addr, 32) and 16#FFFF_FFFF#),
         4 => Unsigned_32 (Value and 16#FFFF_FFFF#),
         5 => Unsigned_32 (Shift_Right (Value, 32) and 16#FFFF_FFFF#)];
   end Build_PM4_Write_Data_64;

   function Build_PM4_Release_Mem_64
     (Fence_GPU_Addr : Unsigned_64;
      Fence_Value    : Unsigned_64;
      Trigger_IRQ    : Boolean := True;
      Compute        : Boolean := False) return PM4_Release_Mem_64
   is
      --  GFX10 RELEASE_MEM (nvd.h / gfx_v10_0_ring_emit_fence):
      --  GCR_SEQ (bit 22) | GCR_GL2_WB (bit 21) | GCR_GLM_INV (bit 13) | GCR_GLM_WB (bit 12) |
      --  CACHE_POLICY(3) (bits 26:25) | EVENT_TYPE(0x14 CACHE_FLUSH_AND_INV_TS_EVENT) | EVENT_INDEX(5).
      Event_Word : constant Unsigned_32 := 16#0660_3514#;
      --  DATA_SEL = 2 (64-bit immediate, bits [31:29]),
      --  INT_SEL  = 2 (SEND_INT_AFTER_WRITE_CONFIRM, bits [26:24]) when Trigger_IRQ.
      Data_Word  : constant Unsigned_32 :=
        16#4000_0000# or (if Trigger_IRQ then 16#0200_0000# else 0);
   begin
      return
        [0 => PM4_Header (PM4_OP_RELEASE_MEM, 7, Shader_Compute => Compute),
         1 => Event_Word,
         2 => Data_Word,
         3 => Unsigned_32 (Fence_GPU_Addr and 16#FFFF_FFF8#),
         4 => Unsigned_32 (Shift_Right (Fence_GPU_Addr, 32) and 16#FFFF_FFFF#),
         5 => Unsigned_32 (Fence_Value and 16#FFFF_FFFF#),
         6 => Unsigned_32 (Shift_Right (Fence_Value, 32) and 16#FFFF_FFFF#),
         7 => 0]; -- int_ctxid
   end Build_PM4_Release_Mem_64;

   function Build_PM4_Wait_Ge_32
     (Addr_GPU  : Unsigned_64;
      Reference : Unsigned_32) return PM4_Wait_Reg_Mem
   is
      --  MEM_SPACE = 1 (memory, bit 4), FUNCTION = 5 (>=, bits [2:0]), ENGINE = 0 (ME).
      Op_Word : constant Unsigned_32 := 16#0000_0015#;
   begin
      return
        [0 => PM4_Header (PM4_OP_WAIT_REG_MEM, 6),
         1 => Op_Word,
         2 => Unsigned_32 (Addr_GPU and 16#FFFF_FFFC#),
         3 => Unsigned_32 (Shift_Right (Addr_GPU, 32) and 16#FFFF_FFFF#),
         4 => Reference,
         5 => 16#FFFF_FFFF#, -- full 32-bit mask
         6 => 16#0000_000A#]; -- poll interval = 10 clocks
   end Build_PM4_Wait_Ge_32;

   function Build_PM4_Acquire_Mem_Full return PM4_Acquire_Mem is
      --  GFX10 ACQUIRE_MEM (nvd.h / gfx_v10_0.c): full coherent range
      --  (coher_size = 0xFFFF_FFFF, coher_size_hi = 0x00FF_FFFF),
      --  GCR_CNTL = GL2_WB | GL2_INV | GL1_INV | GLV_INV | GLK_INV | GLM_INV | GLM_WB | GLI_INV.
      GCR_All : constant Unsigned_32 := 16#0000_C3B1#;
   begin
      return
        [0 => PM4_Header (PM4_OP_ACQUIRE_MEM, 7),
         1 => 0,
         2 => 16#FFFF_FFFF#,
         3 => 16#00FF_FFFF#,
         4 => 0,
         5 => 0,
         6 => 16#0000_000A#,
         7 => GCR_All];
   end Build_PM4_Acquire_Mem_Full;

   function Build_GFX10_Clear_State_Buffer
     (Tile_Steering_Override : Unsigned_32 := 0) return GFX10_CSB_Buffer
   is
      --  Exact upstream Linux gfx10_SECT_CONTEXT_defs extents (clearstate_gfx10.h):
      --  (Start_Reg, Count, Buf_Pos) where Buf_Pos is the index of the PACKET3
      --  SET_CONTEXT_REG header inside the 949-dword CSB stream.
      type Extent_Desc is record
         Reg_Start : Unsigned_32;
         Reg_Count : Positive;
         Buf_Pos   : Natural;
      end record;

      Extents : constant array (1 .. 8) of Extent_Desc :=
        [1 => (16#A000#, 215, 5),
         2 => (16#A0D8#, 272, 222),
         3 => (16#A1F5#,   4, 496),
         4 => (16#A1FF#, 158, 502),
         5 => (16#A2A0#,   2, 662),
         6 => (16#A2A3#,   1, 666),
         7 => (16#A2A5#,  66, 669),
         8 => (16#A2F5#, 203, 737)];

      type Reg_Init is record
         Reg   : Unsigned_32;
         Value : Unsigned_32;
      end record;

      --  All 85 non-zero context registers in gfx10_cs_data (clearstate_gfx10.h):
      --  critical rasterizer/clipper/scissor/guardband/AA defaults required by
      --  PACKET3_CLEAR_STATE (PA_SC_EDGERULE, PA_SC_CLIPRECT_RULE, PA_SC_GENERIC/
      --  WINDOW/SCREEN/VPORT scissors, PA_SC_VPORT_ZMAX, PA_CL_GB_*_ADJ, AA_MASK).
      Nonzero_Regs : constant array (1 .. 85) of Reg_Init :=
        [ 1 => (16#A00D#, 16#4000_4000#), -- PA_SC_SCREEN_SCISSOR_BR
          2 => (16#A01F#, 16#0015_0055#), -- DB_RMI_L2_CACHE_CONTROL
          3 => (16#A081#, 16#8000_0000#), -- PA_SC_WINDOW_SCISSOR_TL
          4 => (16#A082#, 16#4000_4000#), -- PA_SC_WINDOW_SCISSOR_BR
          5 => (16#A083#, 16#0000_FFFF#), -- PA_SC_CLIPRECT_RULE
          6 => (16#A085#, 16#4000_4000#), -- PA_SC_CLIPRECT_0_BR
          7 => (16#A087#, 16#4000_4000#), -- PA_SC_CLIPRECT_1_BR
          8 => (16#A089#, 16#4000_4000#), -- PA_SC_CLIPRECT_2_BR
          9 => (16#A08B#, 16#4000_4000#), -- PA_SC_CLIPRECT_3_BR
         10 => (16#A08C#, 16#AA99_AAAA#), -- PA_SC_EDGERULE
         11 => (16#A08E#, 16#FFFF_FFFF#), -- CB_TARGET_MASK
         12 => (16#A08F#, 16#FFFF_FFFF#), -- CB_SHADER_MASK
         13 => (16#A090#, 16#8000_0000#), -- PA_SC_GENERIC_SCISSOR_TL
         14 => (16#A091#, 16#4000_4000#), -- PA_SC_GENERIC_SCISSOR_BR
         15 => (16#A094#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_0_TL
         16 => (16#A095#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_0_BR
         17 => (16#A096#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_1_TL
         18 => (16#A097#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_1_BR
         19 => (16#A098#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_2_TL
         20 => (16#A099#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_2_BR
         21 => (16#A09A#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_3_TL
         22 => (16#A09B#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_3_BR
         23 => (16#A09C#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_4_TL
         24 => (16#A09D#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_4_BR
         25 => (16#A09E#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_5_TL
         26 => (16#A09F#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_5_BR
         27 => (16#A0A0#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_6_TL
         28 => (16#A0A1#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_6_BR
         29 => (16#A0A2#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_7_TL
         30 => (16#A0A3#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_7_BR
         31 => (16#A0A4#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_8_TL
         32 => (16#A0A5#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_8_BR
         33 => (16#A0A6#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_9_TL
         34 => (16#A0A7#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_9_BR
         35 => (16#A0A8#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_10_TL
         36 => (16#A0A9#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_10_BR
         37 => (16#A0AA#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_11_TL
         38 => (16#A0AB#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_11_BR
         39 => (16#A0AC#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_12_TL
         40 => (16#A0AD#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_12_BR
         41 => (16#A0AE#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_13_TL
         42 => (16#A0AF#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_13_BR
         43 => (16#A0B0#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_14_TL
         44 => (16#A0B1#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_14_BR
         45 => (16#A0B2#, 16#8000_0000#), -- PA_SC_VPORT_SCISSOR_15_TL
         46 => (16#A0B3#, 16#4000_4000#), -- PA_SC_VPORT_SCISSOR_15_BR
         47 => (16#A0B5#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_0 (1.0f)
         48 => (16#A0B7#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_1
         49 => (16#A0B9#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_2
         50 => (16#A0BB#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_3
         51 => (16#A0BD#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_4
         52 => (16#A0BF#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_5
         53 => (16#A0C1#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_6
         54 => (16#A0C3#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_7
         55 => (16#A0C5#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_8
         56 => (16#A0C7#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_9
         57 => (16#A0C9#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_10
         58 => (16#A0CB#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_11
         59 => (16#A0CD#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_12
         60 => (16#A0CF#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_13
         61 => (16#A0D1#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_14
         62 => (16#A0D3#, 16#3F80_0000#), -- PA_SC_VPORT_ZMAX_15
         63 => (16#A100#, 16#FFFF_FFFF#), -- VGT_MAX_VTX_INDX
         64 => (16#A104#, 16#0055_0055#), -- CB_RMI_GL2_CACHE_CONTROL
         65 => (16#A10C#, 16#0100_0000#), -- DB_STENCILREFMASK
         66 => (16#A10D#, 16#0100_0000#), -- DB_STENCILREFMASK_BF
         67 => (16#A1B6#, 16#0000_0002#), -- SPI_PS_IN_CONTROL
         68 => (16#A204#, 16#0009_0000#), -- PA_CL_CLIP_CNTL
         69 => (16#A205#, 16#0000_0004#), -- PA_SU_SC_MODE_CNTL
         70 => (16#A295#, 16#0000_0100#), -- VGT_GS_PER_ES
         71 => (16#A296#, 16#0000_0080#), -- VGT_ES_PER_GS
         72 => (16#A297#, 16#0000_0002#), -- VGT_GS_PER_VS
         73 => (16#A2AA#, 16#0000_00FF#), -- IA_MULTI_VGT_PARAM
         74 => (16#A2F7#, 16#0000_1000#), -- PA_SC_LINE_CNTL
         75 => (16#A2F9#, 16#0000_0005#), -- PA_SU_VTX_CNTL
         76 => (16#A2FA#, 16#3F80_0000#), -- PA_CL_GB_VERT_CLIP_ADJ (1.0f)
         77 => (16#A2FB#, 16#3F80_0000#), -- PA_CL_GB_VERT_DISC_ADJ (1.0f)
         78 => (16#A2FC#, 16#3F80_0000#), -- PA_CL_GB_HORZ_CLIP_ADJ (1.0f)
         79 => (16#A2FD#, 16#3F80_0000#), -- PA_CL_GB_HORZ_DISC_ADJ (1.0f)
         80 => (16#A30E#, 16#FFFF_FFFF#), -- PA_SC_AA_MASK_X0Y0_X1Y0
         81 => (16#A30F#, 16#FFFF_FFFF#), -- PA_SC_AA_MASK_X0Y1_X1Y1
         82 => (16#A311#, 16#0000_0003#), -- PA_SC_BINNER_CNTL_0
         83 => (16#A313#, 16#0010_0000#), -- PA_SC_CONSERVATIVE_RASTERIZATION_CNTL
         84 => (16#A316#, 16#0000_001E#), -- VGT_VERTEX_REUSE_BLOCK_CNTL
         85 => (16#A317#, 16#0000_0020#)]; -- VGT_OUT_DEALLOC_CNTL

      Buf : GFX10_CSB_Buffer := [others => 0];
   begin
      --  Preamble start (amdgpu_gfx_csb_preamble_start).
      Buf (0) := 16#C000_4A00#; -- PACKET3(PREAMBLE_CNTL, 0)
      Buf (1) := 16#2000_0000#; -- PACKET3_PREAMBLE_BEGIN_CLEAR_STATE
      Buf (2) := 16#C001_2800#; -- PACKET3(CONTEXT_CONTROL, 1)
      Buf (3) := 16#8000_0000#;
      Buf (4) := 16#8000_0000#;

      --  Emit PACKET3(SET_CONTEXT_REG, count) header + reg_offset for each extent.
      for E in Extents'Range loop
         pragma Loop_Invariant (Buf (0) = 16#C000_4A00# and then Buf (1) = 16#2000_0000#);
         declare
            Pos : constant Natural := Extents (E).Buf_Pos;
            Cnt : constant Positive := Extents (E).Reg_Count;
            Reg : constant Unsigned_32 := Extents (E).Reg_Start;
         begin
            Buf (Pos) := PM4_Header (16#69#, Cnt + 1);
            Buf (Pos + 1) := Reg - 16#0000_A000#;
         end;
      end loop;

      --  Populate all 85 non-zero context registers into their owning extent slots.
      for K in Nonzero_Regs'Range loop
         pragma Loop_Invariant (Buf (0) = 16#C000_4A00# and then Buf (1) = 16#2000_0000#);
         declare
            R : constant Unsigned_32 := Nonzero_Regs (K).Reg;
            V : constant Unsigned_32 := Nonzero_Regs (K).Value;
         begin
            for E in Extents'Range loop
               pragma Loop_Invariant (Buf (0) = 16#C000_4A00# and then Buf (1) = 16#2000_0000#);
               declare
                  Start_R : constant Unsigned_32 := Extents (E).Reg_Start;
                  Cnt     : constant Unsigned_32 := Unsigned_32 (Extents (E).Reg_Count);
                  Pos     : constant Natural := Extents (E).Buf_Pos;
               begin
                  if R >= Start_R and then R < Start_R + Cnt then
                     Buf (Pos + 2 + Natural (R - Start_R)) := V;
                     exit;
                  end if;
               end;
            end loop;
         end;
      end loop;

      --  PA_SC_TILE_STEERING_OVERRIDE (mmPA_SC_TILE_STEERING_OVERRIDE = 0x00D7).
      Buf (942) := 16#C001_6900#; -- PACKET3(SET_CONTEXT_REG, 1)
      Buf (943) := 16#0000_00D7#;
      Buf (944) := Tile_Steering_Override;

      --  Preamble end + initial CLEAR_STATE (amdgpu_gfx_csb_preamble_end).
      Buf (945) := 16#C000_4A00#; -- PACKET3(PREAMBLE_CNTL, 0)
      Buf (946) := 16#3000_0000#; -- PACKET3_PREAMBLE_END_CLEAR_STATE
      Buf (947) := 16#C000_1200#; -- PACKET3(CLEAR_STATE, 0)
      Buf (948) := 0;

      return Buf;
   end Build_GFX10_Clear_State_Buffer;

   function Build_SDMA_Copy
     (Src_GPU_Addr : Unsigned_64;
      Dst_GPU_Addr : Unsigned_64;
      Byte_Count   : Positive) return SDMA_Copy_Packet
   is
      --  SDMA 5.2 linear copy: header op=COPY (1), subop=LINEAR (0),
      --  count field stores (Byte_Count - 1).
      Header : constant Unsigned_32 := Unsigned_32 (SDMA_OP_COPY);
   begin
      return
        [0 => Header,
         1 => Unsigned_32 (Byte_Count - 1),
         2 => 0,
         3 => Unsigned_32 (Src_GPU_Addr and 16#FFFF_FFFF#),
         4 => Unsigned_32 (Shift_Right (Src_GPU_Addr, 32) and 16#FFFF_FFFF#),
         5 => Unsigned_32 (Dst_GPU_Addr and 16#FFFF_FFFF#),
         6 => Unsigned_32 (Shift_Right (Dst_GPU_Addr, 32) and 16#FFFF_FFFF#)];
   end Build_SDMA_Copy;

   function Build_SDMA_Copy_Subwin_32
     (Src_Base_MC   : Unsigned_64;
      Dst_Base_MC   : Unsigned_64;
      Pitch_Pixels  : Positive;
      Slice_Pixels  : Positive;
      X, Y          : Natural;
      Width, Height : Positive) return SDMA_Subwin_Packet
   is
      --  OP=COPY(1), SUB_OP=LINEAR_SUB_WINDOW(4), ELEMENTSIZE=2 (4 bytes/pixel << 29).
      Header : constant Unsigned_32 :=
        Unsigned_32 (SDMA_OP_COPY)
        or Shift_Left (Unsigned_32 (SDMA_SUBOP_COPY_LINEAR_SUBWIN), 8)
        or Shift_Left (Unsigned_32'(2), 29);
      XY_Word    : constant Unsigned_32 :=
        Unsigned_32 (X) or Shift_Left (Unsigned_32 (Y), 16);
      Pitch_Word : constant Unsigned_32 :=
        Shift_Left (Unsigned_32 (Pitch_Pixels - 1), 13);
      Slice_Word : constant Unsigned_32 := Unsigned_32 (Slice_Pixels - 1);
      Rect_Word  : constant Unsigned_32 :=
        Unsigned_32 (Width - 1) or Shift_Left (Unsigned_32 (Height - 1), 16);
   begin
      return
        [0  => Header,
         1  => Unsigned_32 (Src_Base_MC and 16#FFFF_FFFF#),
         2  => Unsigned_32 (Shift_Right (Src_Base_MC, 32) and 16#FFFF_FFFF#),
         3  => XY_Word,
         4  => Pitch_Word,
         5  => Slice_Word,
         6  => Unsigned_32 (Dst_Base_MC and 16#FFFF_FFFF#),
         7  => Unsigned_32 (Shift_Right (Dst_Base_MC, 32) and 16#FFFF_FFFF#),
         8  => XY_Word,
         9  => Pitch_Word,
         10 => Slice_Word,
         11 => Rect_Word,
         12 => 0]; -- depth - 1 = 0
   end Build_SDMA_Copy_Subwin_32;

   function Build_SDMA_Const_Fill
     (Dst_GPU_Addr : Unsigned_64;
      Fill_Word    : Unsigned_32;
      Byte_Count   : Positive) return SDMA_Fill_Packet
   is
      --  SDMA 5.2 CONST_FILL (navi10_sdma_pkt_open.h): header op = 11 (0x0B),
      --  fillsize = 2 (32-bit dword fill, bits [31:30] = 0x8000_0000),
      --  32-bit fill word, count = Byte_Count - 1.
      Header : constant Unsigned_32 := Unsigned_32 (SDMA_OP_CONST_FILL) or 16#8000_0000#;
   begin
      return
        [0 => Header,
         1 => Unsigned_32 (Dst_GPU_Addr and 16#FFFF_FFFC#),
         2 => Unsigned_32 (Shift_Right (Dst_GPU_Addr, 32) and 16#FFFF_FFFF#),
         3 => Fill_Word,
         4 => Unsigned_32 (Byte_Count - 1)];
   end Build_SDMA_Const_Fill;

   function Build_SDMA_Fence_64
     (Fence_GPU_Addr : Unsigned_64;
      Fence_Value    : Unsigned_64) return SDMA_Fence_Packet
   is
      --  SDMA_OP_FENCE (5) with MTYPE = 3 (UC, bits [18:16] per navi10_sdma_pkt_open.h).
      Header   : constant Unsigned_32 := Unsigned_32 (SDMA_OP_FENCE) or 16#0003_0000#;
      Hi_Addr  : constant Unsigned_64 := Fence_GPU_Addr + 4;
   begin
      return
        [0 => Header,
         1 => Unsigned_32 (Fence_GPU_Addr and 16#FFFF_FFFC#),
         2 => Unsigned_32 (Shift_Right (Fence_GPU_Addr, 32) and 16#FFFF_FFFF#),
         3 => Unsigned_32 (Fence_Value and 16#FFFF_FFFF#),
         4 => Header,
         5 => Unsigned_32 (Hi_Addr and 16#FFFF_FFFC#),
         6 => Unsigned_32 (Shift_Right (Hi_Addr, 32) and 16#FFFF_FFFF#),
         7 => Unsigned_32 (Shift_Right (Fence_Value, 32) and 16#FFFF_FFFF#)];
   end Build_SDMA_Fence_64;

   procedure Init_Ring (R : out Ring_State; Engine : Engine_Kind) is
   begin
      R :=
        (Engine           => Engine,
         Initialized      => True,
         WPTR_Dwords      => 0,
         RPTR_Dwords      => 0,
         Submitted_Fence  => 0,
         Completed_Fence  => 0,
         Oldest_Submit_Us => 0,
         Total_Submits    => 0,
         Watchdog_Trips   => 0,
         Faulted          => False);
   end Init_Ring;

   procedure Reserve_Submit
     (R             : in out Ring_State;
      Needed_Dwords : Positive;
      Now_Us        : Unsigned_64;
      Start_WPTR    : out Unsigned_64;
      Doorbell_WPTR : out Unsigned_64;
      Issued_Fence  : out Unsigned_64)
   is
   begin
      Start_WPTR := R.WPTR_Dwords;
      if R.Submitted_Fence = R.Completed_Fence then
         R.Oldest_Submit_Us := Now_Us;
      end if;
      R.WPTR_Dwords     := R.WPTR_Dwords + Unsigned_64 (Needed_Dwords);
      R.Submitted_Fence := R.Submitted_Fence + 1;
      if R.Total_Submits < Unsigned_64'Last then
         R.Total_Submits := R.Total_Submits + 1;
      end if;
      Doorbell_WPTR := R.WPTR_Dwords;
      Issued_Fence  := R.Submitted_Fence;
   end Reserve_Submit;

   procedure Observe_Progress
     (R              : in out Ring_State;
      Observed_Fence : Unsigned_64;
      Observed_RPTR  : Unsigned_64;
      Now_Us         : Unsigned_64)
   is
   begin
      if Observed_Fence > R.Completed_Fence then
         R.Completed_Fence := Unsigned_64'Min (Observed_Fence, R.Submitted_Fence);
         if R.Completed_Fence < R.Submitted_Fence then
            R.Oldest_Submit_Us := Now_Us;
         else
            R.Oldest_Submit_Us := 0;
         end if;
      end if;
      if Observed_RPTR > R.RPTR_Dwords and then Observed_RPTR <= R.WPTR_Dwords then
         R.RPTR_Dwords := Observed_RPTR;
      end if;
   end Observe_Progress;

   procedure Check_Watchdog
     (R       : in out Ring_State;
      Now_Us  : Unsigned_64;
      Tripped : out Boolean)
   is
   begin
      Tripped := False;
      if not R.Initialized or else R.Faulted then
         return;
      end if;
      if R.Submitted_Fence > R.Completed_Fence
        and then Now_Us >= R.Oldest_Submit_Us
        and then Now_Us - R.Oldest_Submit_Us >= Watchdog_Timeout_Us
      then
         R.Faulted := True;
         if R.Watchdog_Trips < Unsigned_64'Last then
            R.Watchdog_Trips := R.Watchdog_Trips + 1;
         end if;
         Tripped := True;
      end if;
   end Check_Watchdog;

   procedure Init_Hang_Recovery
     (State  : out Hang_Recovery_State;
      Engine : Engine_Kind)
   is
   begin
      State :=
        (Engine          => Engine,
         Total_Hangs     => 0,
         Total_Resets    => 0,
         Reset_Successes => 0,
         Reset_Failures  => 0,
         Window_Start_Ms => 0,
         Window_Resets   => 0,
         Last_Reset_Ms   => 0,
         Degraded        => False);
   end Init_Hang_Recovery;

   procedure Note_Engine_Hang
     (State  : in out Hang_Recovery_State;
      Now_Ms : Unsigned_64;
      Action : out Recovery_Action)
   is
   begin
      if State.Total_Hangs < Unsigned_64'Last then
         State.Total_Hangs := State.Total_Hangs + 1;
      end if;

      if State.Degraded then
         Action := Recovery_Degrade_Engine;
         return;
      end if;

      if State.Window_Resets = 0
        or else Now_Ms < State.Window_Start_Ms
        or else Now_Ms - State.Window_Start_Ms >= Reset_Window_Ms
      then
         State.Window_Start_Ms := Now_Ms;
         State.Window_Resets   := 0;
      end if;

      if State.Window_Resets < Max_Soft_Resets_Per_Window then
         State.Window_Resets := State.Window_Resets + 1;
         State.Last_Reset_Ms := Now_Ms;
         if State.Total_Resets < Unsigned_64'Last then
            State.Total_Resets := State.Total_Resets + 1;
         end if;
         Action := Recovery_Soft_Reset_Engine;
      else
         State.Degraded := True;
         Action         := Recovery_Degrade_Engine;
      end if;
   end Note_Engine_Hang;

   procedure Record_Reset_Outcome
     (State     : in out Hang_Recovery_State;
      Succeeded : Boolean)
   is
   begin
      if Succeeded then
         State.Degraded := False;
         if State.Reset_Successes < Unsigned_64'Last then
            State.Reset_Successes := State.Reset_Successes + 1;
         end if;
      else
         State.Degraded := True;
         if State.Reset_Failures < Unsigned_64'Last then
            State.Reset_Failures := State.Reset_Failures + 1;
         end if;
      end if;
   end Record_Reset_Outcome;

   procedure Reset_Ring_After_Hang
     (R               : in out Ring_State;
      Preserved_Fence : Unsigned_64)
   is
   begin
      R.Initialized      := True;
      R.Faulted          := False;
      R.WPTR_Dwords      := 0;
      R.RPTR_Dwords      := 0;
      R.Submitted_Fence  := Preserved_Fence;
      R.Completed_Fence  := Preserved_Fence;
      R.Oldest_Submit_Us := 0;
   end Reset_Ring_After_Hang;
end Radeon_GPU_PM4_Ring;
