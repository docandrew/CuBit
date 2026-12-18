------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK register definitions, decoders, and encoders for AMD DCN 3.1.5
--  (HUBP, HUBPREQ, CURSOR0, CNVC_CUR, OTG), OSSSYS 5.2.1 (IH ring), and
--  NBIO 7.3.0 (MM_INDEX/MM_DATA, RCC_CONFIG_MEMSIZE, INTERRUPT_CNTL).
--  Every offset and mask is verified against upstream Linux dcn_3_1_5_offset.h,
--  dcn_3_1_5_sh_mask.h, osssys_5_0_0_offset.h, nbio_7_2_0_offset.h, and live
--  Chungus (Ryzen 9 9950X3D, 1002:13C0) IP Discovery base segments.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Radeon_GPU_DCN315_Regs with SPARK_Mode, Pure is
   --  512 KiB BAR5 MMIO window -> dword indices 0 .. 131_071.
   MMIO_Bytes       : constant := 512 * 1_024;
   Max_MMIO_Dwords  : constant := MMIO_Bytes / 4;
   subtype MMIO_Byte_Offset is Unsigned_64 range 0 .. MMIO_Bytes - 4;

   subtype Pipe_Index is Natural range 0 .. 3;

   --  Convert an IP Discovery dword base + register dword offset to a byte
   --  offset inside BAR5 MMIO. Returns True in Valid iff within BAR5.
   type Reg_Offset (Valid : Boolean := False) is record
      case Valid is
         when True  => Byte_Offset : MMIO_Byte_Offset;
         when False => null;
      end case;
   end record;

   function Make_Reg (Base_Dword, Rel_Dword : Unsigned_32) return Reg_Offset is
     (if Unsigned_64 (Base_Dword) + Unsigned_64 (Rel_Dword) < Max_MMIO_Dwords
      then (Valid => True,
            Byte_Offset => (Unsigned_64 (Base_Dword) + Unsigned_64 (Rel_Dword)) * 4)
      else (Valid => False));

   ---------------------------------------------------------------------------
   --  NBIO 7.2 / 7.3 fixed & segment-2 dword offsets
   ---------------------------------------------------------------------------
   --  Segment 0 (base = 0x0000): indirect register/VRAM & SMN access
   Reg_MM_INDEX         : constant Unsigned_32 := 16#0000#;
   Reg_MM_DATA          : constant Unsigned_32 := 16#0001#;
   Reg_MM_INDEX_HI      : constant Unsigned_32 := 16#0006#;
   Reg_PCIE_INDEX2      : constant Unsigned_32 := 16#000E#; -- NBIO SMN byte address
   Reg_PCIE_DATA2       : constant Unsigned_32 := 16#000F#; -- NBIO SMN 32-bit data
   MM_INDEX_VRAM_Bit    : constant Unsigned_32 := 16#8000_0000#;

   --  Segment 2 (NBIO base[2] = 0x0D20 on Chungus):
   NBIO_Reg_DOORBELL_APER_EN : constant Unsigned_32 := 16#00C0#; -- abs 0x0DE0
   NBIO_Reg_CONFIG_MEMSIZE   : constant Unsigned_32 := 16#00C3#; -- abs 0x0DE3
   NBIO_Reg_INTERRUPT_CNTL   : constant Unsigned_32 := 16#00F1#; -- abs 0x0E11
   NBIO_Reg_INTERRUPT_CNTL2  : constant Unsigned_32 := 16#00F2#; -- abs 0x0E12
   NBIO_Reg_HDP_FLUSH_CNTL   : constant Unsigned_32 := 16#00F7#; -- BIF_BX_PF0_HDP_MEM_COHERENCY_FLUSH_CNTL
   NBIO_Reg_BIF_FB_EN        : constant Unsigned_32 := 16#00FF#; -- abs 0x0E1F

   --  HDP 5.2.0 — segment 0 (HDP base[0] = 0x0F20 on Chungus):
   HDP_Reg_READ_CACHE_INV    : constant Unsigned_32 := 16#00D1#; -- mmHDP_READ_CACHE_INVALIDATE

   NBIO_INT_CNTL_DUMMY_RD_OVERRIDE : constant Unsigned_32 := 16#0000_0001#;
   NBIO_INT_CNTL_REQ_NONSNOOP_EN   : constant Unsigned_32 := 16#0000_0008#;

   ---------------------------------------------------------------------------
   --  OSSSYS 5.0 / 5.2.1 Interrupt Handler (IH) — segment 0 (0x10A0 on Chungus)
   ---------------------------------------------------------------------------
   IH_Reg_RB_CNTL           : constant Unsigned_32 := 16#0080#;
   IH_Reg_RB_BASE           : constant Unsigned_32 := 16#0081#;
   IH_Reg_RB_BASE_HI        : constant Unsigned_32 := 16#0082#;
   IH_Reg_RB_RPTR           : constant Unsigned_32 := 16#0083#;
   IH_Reg_RB_WPTR           : constant Unsigned_32 := 16#0084#;
   IH_Reg_RB_WPTR_ADDR_HI   : constant Unsigned_32 := 16#0085#;
   IH_Reg_RB_WPTR_ADDR_LO   : constant Unsigned_32 := 16#0086#;
   IH_Reg_DOORBELL_RPTR     : constant Unsigned_32 := 16#0087#;
   IH_Reg_CNTL                   : constant Unsigned_32 := 16#00C0#;
   --  OSSSYS 5.0.3 / 5.2.0 / 5.2.1 (Sienna Cichlid / Rembrandt / Raphael / Granite Ridge):
   --  mmIH_CHICKEN_Sienna_Cichlid (0x018D), bit 4 = MC_SPACE_GPA_ENABLE (required for MC_SPACE=1).
   IH_Reg_CHICKEN_Sienna_Cichlid : constant Unsigned_32 := 16#018D#;
   IH_CHICKEN_MC_SPACE_GPA_Bit   : constant Unsigned_32 := 16#0000_0010#;

   IH_RB_ENABLE_Bit         : constant Unsigned_32 := 16#0000_0001#;
   IH_RB_SIZE_Shift         : constant := 1;  -- log2(ring_bytes / 4)
   IH_RB_GPU_TS_ENABLE_Bit  : constant Unsigned_32 := 16#0000_0080#;
   IH_WPTR_WB_ENABLE_Bit    : constant Unsigned_32 := 16#0000_0100#;
   IH_WPTR_OVERFLOW_EN_Bit  : constant Unsigned_32 := 16#0001_0000#;
   IH_ENABLE_INTR_Bit       : constant Unsigned_32 := 16#0002_0000#;
   IH_MC_SNOOP_Bit          : constant Unsigned_32 := 16#0010_0000#;
   IH_RPTR_REARM_Bit        : constant Unsigned_32 := 16#0020_0000#;
   IH_MC_SPACE_Shift        : constant := 28; -- 1 = sysmem bus addr, 4 = VRAM
   IH_WPTR_OVERFLOW_CLR_Bit : constant Unsigned_32 := 16#8000_0000#;

   IH_MC_Space_Sysmem : constant Unsigned_32 := 1;
   IH_MC_Space_VRAM   : constant Unsigned_32 := 4;
   IH_Ring_Size_Log2_DW_4K : constant Unsigned_32 := 10; -- 4096 / 4 = 1024 = 2^10

   function Encode_IH_RB_CNTL
     (Enable_Ring, Enable_Intr, Enable_MSI_Rearm : Boolean;
      Clear_Overflow : Boolean := False;
      Use_VRAM       : Boolean := False) return Unsigned_32
   is
     ((if Enable_Ring then IH_RB_ENABLE_Bit else 0)
      or Shift_Left (IH_Ring_Size_Log2_DW_4K, IH_RB_SIZE_Shift)
      or IH_RB_GPU_TS_ENABLE_Bit
      or IH_WPTR_WB_ENABLE_Bit
      or IH_WPTR_OVERFLOW_EN_Bit
      or (if Enable_Intr then IH_ENABLE_INTR_Bit else 0)
      or IH_MC_SNOOP_Bit
      or (if Enable_MSI_Rearm then IH_RPTR_REARM_Bit else 0)
      or Shift_Left ((if Use_VRAM then IH_MC_Space_VRAM else IH_MC_Space_Sysmem),
                     IH_MC_SPACE_Shift)
      or (if Clear_Overflow then IH_WPTR_OVERFLOW_CLR_Bit else 0));

   --  32-byte (8 x Unsigned_32) OSS 5.x IV ring entry.
   type IH_IV_Words is array (0 .. 7) of Unsigned_32;

   SOC15_IH_CLIENTID_DCE : constant Unsigned_8 := 16#04#;
   DCN_SRCID_VLINE0_Base : constant Unsigned_8 := 16#1E#; -- + Pipe (0..3)
   DCN_SRCID_FLIP_Base   : constant Unsigned_8 := 16#4F#; -- + Pipe (0..3)

   type IH_IV_Entry is record
      Client_ID  : Unsigned_8  := 0;
      Src_ID     : Unsigned_8  := 0;
      Ring_ID    : Unsigned_8  := 0;
      VMID       : Unsigned_8  := 0;
      Timestamp  : Unsigned_64 := 0;
      Src_Data_0 : Unsigned_32 := 0;
   end record;

   function Decode_IH_IV (DW : IH_IV_Words) return IH_IV_Entry is
     ((Client_ID  => Unsigned_8 (DW (0) and 16#FF#),
       Src_ID     => Unsigned_8 (Shift_Right (DW (0), 8) and 16#FF#),
       Ring_ID    => Unsigned_8 (Shift_Right (DW (0), 16) and 16#FF#),
       VMID       => Unsigned_8 (Shift_Right (DW (0), 24) and 16#0F#),
       Timestamp  => Unsigned_64 (DW (1))
                     or Shift_Left (Unsigned_64 (DW (2) and 16#FFFF#), 32),
       Src_Data_0 => DW (4)));

   function Is_DCN_Flip_IRQ (Item : IH_IV_Entry; Pipe : Pipe_Index) return Boolean is
     (Item.Client_ID = SOC15_IH_CLIENTID_DCE and then
      Item.Src_ID = DCN_SRCID_FLIP_Base + Unsigned_8 (Pipe));

   function Is_DCN_VLine0_IRQ (Item : IH_IV_Entry; Pipe : Pipe_Index) return Boolean is
     (Item.Client_ID = SOC15_IH_CLIENTID_DCE and then
      Item.Src_ID = DCN_SRCID_VLINE0_Base + Unsigned_8 (Pipe));

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 — DMU segment 2 (0x34C0 on Chungus)
   ---------------------------------------------------------------------------
   HUBP_Stride     : constant Unsigned_32 := 16#00DC#;
   OTG_Stride      : constant Unsigned_32 := 16#0080#;
   CNVC_CUR_Stride : constant Unsigned_32 := 16#016B#;

   --  DCHUBBUB VM FB aperture registers (relative to DMU base[2]):
   --  Values are in 16 MiB units (bits 23:0 << 24 = 40-bit GPU MC byte address).
   DCHUBBUB_VM_FB_LOCATION_BASE  : constant Unsigned_32 := 16#0475#;
   DCHUBBUB_VM_FB_LOCATION_TOP   : constant Unsigned_32 := 16#0476#;
   DCHUBBUB_VM_FB_OFFSET         : constant Unsigned_32 := 16#0477#;

   function Decode_VM_FB_Addr (Reg_Val : Unsigned_32) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (Reg_Val and 16#00FF_FFFF#), 24));

   --  HUBP0 / HUBPREQ0 / CURSOR0_0 base dword offsets (relative to DMU base[2]):
   HUBP0_SURFACE_CONFIG          : constant Unsigned_32 := 16#05E5#;
   HUBP0_DCSURF_ADDR_CONFIG      : constant Unsigned_32 := 16#05E6#;
   HUBP0_DCSURF_TILING_CONFIG    : constant Unsigned_32 := 16#05E7#;
   HUBP0_PRI_VIEWPORT_DIMENSION  : constant Unsigned_32 := 16#05EA#;
   HUBP0_DCHUBP_CNTL             : constant Unsigned_32 := 16#05F3#;

   --  DCN 3.1.5 HUBP tiling values matching GC 10.3.6 GB_ADDR_CONFIG=0x00000042
   --  (4 tile pipes, 256B interleave, 2 max compressed frags, 1 packer) and
   --  RADV GFX10.3 preferred 2D 32bpp optimal mode ADDR_SW_64KB_R_X (27).
   HUBP_Addr_Config_Linear       : constant Unsigned_32 := 16#0000_0000#;
   HUBP_Addr_Config_GFX1036      : constant Unsigned_32 := 16#0000_1002#;
   HUBP_Tiling_Linear            : constant Unsigned_32 := 16#0000_0080#; -- DIM_TYPE=2D, SW_MODE=0
   HUBP_Tiling_64KB_R_X          : constant Unsigned_32 := 16#0000_009B#; -- DIM_TYPE=2D, SW_MODE=27
   HUBP_Swath_Height_Mask        : constant Unsigned_32 := 16#0000_0007#;
   HUBP_Swath_Height_Linear      : constant Unsigned_32 := 0; -- 1 line
   HUBP_Swath_Height_64KB_R_X    : constant Unsigned_32 := 3; -- 8 lines (32bpp 8x8 blk256)
   HUBPREQ0_SURFACE_PITCH        : constant Unsigned_32 := 16#0607#;
   HUBPREQ0_PRIMARY_SURF_ADDR    : constant Unsigned_32 := 16#060A#;
   HUBPREQ0_PRIMARY_SURF_ADDR_HI : constant Unsigned_32 := 16#060B#;
   HUBPREQ0_PRIMARY_META_ADDR    : constant Unsigned_32 := 16#0612#;
   HUBPREQ0_PRIMARY_META_ADDR_HI : constant Unsigned_32 := 16#0613#;
   HUBPREQ0_SURFACE_CONTROL      : constant Unsigned_32 := 16#061A#;
   --  DCN 3.1.5 DCSURF_SURFACE_CONTROL for GFX10.3 Display DCC:
   --    PRIMARY_SURFACE_DCC_EN=1 (bit 1), PRIMARY_SURFACE_DCC_IND_BLK=3 (64b_no_128bcl, bits 3:2)
   --    SECONDARY_SURFACE_DCC_EN=1 (bit 9), SECONDARY_SURFACE_DCC_IND_BLK=3 (bits 11:10).
   HUBP_Surface_Control_No_DCC   : constant Unsigned_32 := 16#0000_0000#;
   HUBP_Surface_Control_DCC_64B  : constant Unsigned_32 := 16#0000_0E0E#;
   HUBPREQ0_FLIP_CONTROL         : constant Unsigned_32 := 16#061B#;
   HUBPREQ0_SURFACE_FLIP_INT     : constant Unsigned_32 := 16#0620#;
   HUBPREQ0_SURFACE_INUSE        : constant Unsigned_32 := 16#0621#;
   HUBPREQ0_SURFACE_INUSE_HI     : constant Unsigned_32 := 16#0622#;
   HUBPREQ0_EARLIEST_INUSE       : constant Unsigned_32 := 16#0625#;
   HUBPREQ0_EARLIEST_INUSE_HI    : constant Unsigned_32 := 16#0626#;
   HUBPREQ0_CURSOR_SETTINGS      : constant Unsigned_32 := 16#065C#;
   CURSOR0_0_CONTROL             : constant Unsigned_32 := 16#0678#;
   CURSOR0_0_SURFACE_ADDR        : constant Unsigned_32 := 16#0679#;
   CURSOR0_0_SURFACE_ADDR_HI     : constant Unsigned_32 := 16#067A#;
   CURSOR0_0_SIZE                : constant Unsigned_32 := 16#067B#;
   CURSOR0_0_POSITION            : constant Unsigned_32 := 16#067C#;
   CURSOR0_0_HOT_SPOT            : constant Unsigned_32 := 16#067D#;
   CURSOR0_0_DST_OFFSET          : constant Unsigned_32 := 16#067F#;
   CURSOR0_0_MEM_PWR_CTRL        : constant Unsigned_32 := 16#0680#;

   --  DPP CNVC cursor control (relative to DMU base[2]):
   CNVC_CUR0_CURSOR0_CONTROL     : constant Unsigned_32 := 16#0CF1#;

   --  OTG0 timing & lock registers (relative to DMU base[2]):
   OTG0_H_TOTAL                  : constant Unsigned_32 := 16#1B2A#;
   OTG0_H_BLANK_START_END        : constant Unsigned_32 := 16#1B2B#;
   OTG0_V_TOTAL                  : constant Unsigned_32 := 16#1B2F#;
   OTG0_V_BLANK_START_END        : constant Unsigned_32 := 16#1B36#;
   OTG0_CONTROL                  : constant Unsigned_32 := 16#1B41#;
   OTG0_STATUS                   : constant Unsigned_32 := 16#1B49#;
   OTG0_STATUS_POSITION          : constant Unsigned_32 := 16#1B4A#;
   OTG0_STATUS_FRAME_COUNT       : constant Unsigned_32 := 16#1B4C#;
   OTG0_VLINE0_POSITION          : constant Unsigned_32 := 16#1B62#;
   OTG0_VLINE0_CONTROL           : constant Unsigned_32 := 16#1B63#;
   OTG0_MASTER_UPDATE_LOCK       : constant Unsigned_32 := 16#1B8B#;

   function HUBP_Reg (Pipe : Pipe_Index; Reg0 : Unsigned_32) return Unsigned_32 is
     (Reg0 + Unsigned_32 (Pipe) * HUBP_Stride)
     with Pre => Reg0 <= Unsigned_32'Last - 3 * HUBP_Stride;

   function OTG_Reg (Pipe : Pipe_Index; Reg0 : Unsigned_32) return Unsigned_32 is
     (Reg0 + Unsigned_32 (Pipe) * OTG_Stride)
     with Pre => Reg0 <= Unsigned_32'Last - 3 * OTG_Stride;

   function CNVC_Cur_Reg (Pipe : Pipe_Index) return Unsigned_32 is
     (CNVC_CUR0_CURSOR0_CONTROL + Unsigned_32 (Pipe) * CNVC_CUR_Stride);

   --  Key DCN 3.1.5 bitfields.
   OTG_MASTER_EN_Bit           : constant Unsigned_32 := 16#0000_0001#;
   OTG_MASTER_UPDATE_LOCK_Bit  : constant Unsigned_32 := 16#0000_0001#;
   OTG_VLINE0_INT_ENABLE_Bit   : constant Unsigned_32 := 16#0000_0100#;
   OTG_VLINE0_CLEAR_Bit        : constant Unsigned_32 := 16#0010_0000#;
   OTG_VLINE0_INT_TYPE_Bit     : constant Unsigned_32 := 16#0100_0000#;

   HUBP_BLANK_EN_Bit           : constant Unsigned_32 := 16#0000_0001#;
   FLIP_UPDATE_LOCK_Bit        : constant Unsigned_32 := 16#0000_0001#;
   FLIP_PENDING_Bit            : constant Unsigned_32 := 16#0000_0100#;
   FLIP_INT_MASK_Bit           : constant Unsigned_32 := 16#0000_0001#;
   FLIP_INT_CLEAR_Bit          : constant Unsigned_32 := 16#0000_0100#;
   FLIP_INT_OCCURRED_Bit       : constant Unsigned_32 := 16#0001_0000#;

   ---------------------------------------------------------------------------
   --  Active firmware pipe readout (pure SPARK decoder)
   ---------------------------------------------------------------------------
   type Raw_Pipe_Regs is record
      OTG_Control       : Unsigned_32 := 0;
      OTG_H_Total       : Unsigned_32 := 0;
      OTG_H_Blank       : Unsigned_32 := 0;
      OTG_V_Total       : Unsigned_32 := 0;
      OTG_V_Blank       : Unsigned_32 := 0;
      OTG_Frame_Count   : Unsigned_32 := 0;
      OTG_Position      : Unsigned_32 := 0;
      HUBP_Cntl         : Unsigned_32 := 0;
      Surface_Config    : Unsigned_32 := 0;
      Viewport_Dim      : Unsigned_32 := 0;
      Surface_Pitch     : Unsigned_32 := 0;
      Primary_Addr_Lo   : Unsigned_32 := 0;
      Primary_Addr_Hi   : Unsigned_32 := 0;
      Earliest_Addr_Lo  : Unsigned_32 := 0;
      Earliest_Addr_Hi  : Unsigned_32 := 0;
      Flip_Control      : Unsigned_32 := 0;
   end record;

   type Decoded_Pipe is record
      OTG_Enabled        : Boolean     := False;
      HUBP_Blanked       : Boolean     := True;
      Active_Width       : Natural     := 0;
      Active_Height      : Natural     := 0;
      Viewport_Width     : Natural     := 0;
      Viewport_Height    : Natural     := 0;
      Scanout_Width      : Natural     := 0;
      Scanout_Height     : Natural     := 0;
      Total_Width        : Natural     := 0;
      Total_Height       : Natural     := 0;
      Pitch_Pixels       : Natural     := 0;
      Pitch_Bytes        : Natural     := 0;
      Pixel_Format       : Unsigned_8  := 0;
      Primary_MC_Addr    : Unsigned_64 := 0;
      Earliest_MC_Addr   : Unsigned_64 := 0;
      Flip_Pending       : Boolean     := False;
      Frame_Count        : Unsigned_32 := 0;
      Vert_Count         : Natural     := 0;
      Horz_Count         : Natural     := 0;
   end record;

   function Combine_MC_Addr (Lo, Hi : Unsigned_32) return Unsigned_64 is
     (Unsigned_64 (Lo) or Shift_Left (Unsigned_64 (Hi and 16#FFFF#), 32));

   --  On DCN OTG, H_BLANK_START_END holds H_BLANK_START in [14:0] and
   --  H_BLANK_END in [30:16]. Active width = H_BLANK_START - H_BLANK_END
   --  (modulo H_TOTAL + 1 when wrapped). Same for V_BLANK_START_END.
   function Decode_Active_Span (Blank_Word, Total_Word : Unsigned_32) return Natural
     with Post =>
       (if Natural (Blank_Word mod 32_768) >
           Natural ((Blank_Word / 65_536) mod 32_768)
        then Decode_Active_Span'Result =
             Natural (Blank_Word mod 32_768) -
             Natural ((Blank_Word / 65_536) mod 32_768));

   function Decode_Pipe (Raw : Raw_Pipe_Regs) return Decoded_Pipe;

   function Valid_Firmware_Scanout (P : Decoded_Pipe) return Boolean is
     (P.OTG_Enabled
      and then not P.HUBP_Blanked
      and then P.Active_Width in 320 .. 7_680
      and then P.Active_Height in 200 .. 4_320
      and then P.Scanout_Width in 320 .. 7_680
      and then P.Scanout_Height in 200 .. 4_320
      and then P.Pitch_Pixels >= P.Scanout_Width
      and then P.Pitch_Bytes <= 65_536
      and then P.Primary_MC_Addr /= 0
      and then (P.Primary_MC_Addr and 16#FF#) = 0);

   ---------------------------------------------------------------------------
   --  Hardware Cursor (256 x 256 premultiplied ARGB8888, DCN 3.1.5)
   ---------------------------------------------------------------------------
   Cursor_Dim   : constant := 256;
   Cursor_Bytes : constant := Cursor_Dim * Cursor_Dim * 4; -- 256 KiB

   --  HUBP CURSOR_CONTROL: mode=2 (premultiplied ARGB), pitch=2 (256px), lpc=1 (2 lines/chunk)
   function Encode_HUBP_Cursor_Control (Enable : Boolean) return Unsigned_32 is
     ((if Enable then 16#0000_0001# else 0)
      or Shift_Left (Unsigned_32'(2), 8)   -- CURSOR_MODE = PRE_MULTIPLIED_ALPHA
      or Shift_Left (Unsigned_32'(2), 16)  -- CURSOR_PITCH = 256 pixels
      or Shift_Left (Unsigned_32'(1), 24)); -- CURSOR_LINES_PER_CHUNK = 2

   --  DPP CNVC_CUR CURSOR0_CONTROL: CUR0_ENABLE (bit 0), CUR0_MODE=2 (bits 6:4)
   function Encode_CNVC_Cursor_Control (Enable : Boolean) return Unsigned_32 is
     ((if Enable then 16#0000_0001# else 0)
      or Shift_Left (Unsigned_32'(2), 4));

   --  HUBP CURSOR_SIZE: WIDTH in [24:16], HEIGHT in [8:0] (exact dimensions).
   Cursor_Size_Word : constant Unsigned_32 :=
     Unsigned_32 (Cursor_Dim) * 16#0001_0000# + Unsigned_32 (Cursor_Dim);

   --  HUBPREQ CURSOR_SETTINGS: CHUNK_HDL_ADJUST = 3 (bits 9:8), DST_Y_OFFSET = 0.
   Cursor_Settings_Word : constant Unsigned_32 := 3 * 16#0000_0100#;

   type Cursor_Regs is record
      Visible   : Boolean     := False;
      Pos_Word  : Unsigned_32 := 0;
      Hot_Word  : Unsigned_32 := 0;
      Dst_Word  : Unsigned_32 := 0;
   end record;

   --  Compute DCN cursor position & hotspot words from signed top-left (X, Y).
   --  Negative coordinates clip the top/left via CURSOR_HOT_SPOT while clamping
   --  CURSOR_POSITION to 0; completely off-screen positions return Visible=False.
   function Compute_Cursor_Regs
     (X, Y : Integer; Screen_Width, Screen_Height : Positive) return Cursor_Regs
     with Pre => Screen_Width <= 16_383 and then Screen_Height <= 16_383;

   --  DCN 3.1.5 hardware cursor calculation matching Linux hubp2_cursor_set_position:
   --    - CURSOR_POSITION carries GLOBAL surface coordinates (pos->x, pos->y),
   --      which HUBP compares against DCSURF_PRI_VIEWPORT_START (e.g. 1920 on
   --      ODM 2:1 Pipe 1).
   --    - CURSOR_DST_X_OFFSET carries pipe-local prefetch delay in DCHUB 48 MHz
   --      refclk cycles: max(0, X - Viewport_X) * 48_000 / Pixel_Clk_kHz.
   --      Writing raw pixels here stalls cursor fetch past HTotal at 1188 MHz.
   DCHUB_Ref_Clk_kHz : constant := 48_000;

   function Compute_Cursor_Regs_For_Viewport
     (X, Y          : Integer;
      Viewport_X    : Natural;
      Viewport_W    : Positive;
      Screen_Height : Positive;
      Pixel_Clk_kHz : Positive) return Cursor_Regs
     with Pre => Viewport_X <= 16_383
                 and then Viewport_W <= 16_383
                 and then Viewport_X + Viewport_W <= 16_383
                 and then Screen_Height <= 16_383
                 and then Pixel_Clk_kHz <= 4_000_000;
end Radeon_GPU_DCN315_Regs;
