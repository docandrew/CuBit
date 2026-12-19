------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK VESA DSC 1.2a PPS codec, HDMI 2.1a CVTEM 6-packet EMP framer,
--  compressed Tri-Byte timing calculator, 10-bpc HUBP/TB format encoders,
--  CTA-861.3 HDR DRM InfoFrame (0x87) + BT.2020 AVI InfoFrame builders, and
--  monotonic 33-point PQ/HLG/sRGB transfer LUT generator for AMD DCN 3.1.5.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Monitor_EDID.Catalog;
with Radeon_GPU_DCN315_Modeset;

package Radeon_GPU_DCN315_DSC_HDR with SPARK_Mode, Pure is
   package Cat renames CuBit.Monitor_EDID.Catalog;
   package MS  renames Radeon_GPU_DCN315_Modeset;

   ---------------------------------------------------------------------------
   --  VESA DSC 1.2a Picture Parameter Set (PPS) & Configuration
   ---------------------------------------------------------------------------
   type DSC_Color_Depth is (Depth_8_BPC, Depth_10_BPC);

   subtype DSC_Target_BPP is Positive range 8 .. 12
     with Static_Predicate => DSC_Target_BPP in 8 | 12;

   subtype DSC_Slice_Count is Positive range 1 .. 4
     with Static_Predicate => DSC_Slice_Count in 1 | 2 | 4;

   subtype DSC_Width_Px  is Positive range 64 .. MS.Max_Width_Px;
   subtype DSC_Height_Px is Positive range 64 .. MS.Max_Height_Px;

   type PPS_Bytes is array (0 .. 127) of Unsigned_8;

   type DSC_Config is record
      Pic_Width                : DSC_Width_Px     := 3_840;
      Pic_Height               : DSC_Height_Px    := 2_160;
      Slices_Per_Line          : DSC_Slice_Count  := 4;
      Slice_Width              : Positive         := 960;
      Slice_Height             : Positive         := 108;
      Chunk_Size               : Positive         := 1_440;
      Depth                    : DSC_Color_Depth  := Depth_8_BPC;
      Target_BPP               : DSC_Target_BPP   := 12;
      Bits_Per_Pixel_x16       : Unsigned_16      := 192;
      Linebuf_Depth            : Unsigned_8       := 9;
      Initial_Xmit_Delay       : Unsigned_16      := 512;
      Initial_Dec_Delay        : Unsigned_16      := 526;
      Initial_Scale_Value      : Unsigned_8       := 16;
      Scale_Increment_Interval : Unsigned_16      := 2_516;
      Scale_Decrement_Interval : Unsigned_16      := 15;
      First_Line_BPG_Offset    : Unsigned_8       := 12;
      NFL_BPG_Offset           : Unsigned_16      := 223;
      Slice_BPG_Offset         : Unsigned_16      := 143;
      Initial_Offset           : Unsigned_16      := 2_048;
      Final_Offset             : Unsigned_16      := 4_336;
      Flatness_Min_QP          : Unsigned_8       := 3;
      Flatness_Max_QP          : Unsigned_8       := 12;
      RC_Model_Size            : Unsigned_16      := 8_192;
      RC_Quant_Incr_Limit0     : Unsigned_8       := 11;
      RC_Quant_Incr_Limit1     : Unsigned_8       := 11;
   end record;

   function Bits_Per_Component (D : DSC_Color_Depth) return Unsigned_8 is
     (case D is
         when Depth_8_BPC  => 8,
         when Depth_10_BPC => 10);

   --  Compute VESA DSC 1.2a RC and slice parameters for RGB 4:4:4 at 8 or 12 bpp.
   function Compute_DSC_Config
     (Pic_Width  : DSC_Width_Px;
      Pic_Height : DSC_Height_Px;
      Slices     : DSC_Slice_Count;
      Target_BPP : DSC_Target_BPP;
      Depth      : DSC_Color_Depth := Depth_8_BPC) return DSC_Config
     with Pre  => Pic_Width mod Slices = 0 and then Pic_Width / Slices >= 64,
          Post => Compute_DSC_Config'Result.Pic_Width = Pic_Width
                  and then Compute_DSC_Config'Result.Pic_Height = Pic_Height
                  and then Compute_DSC_Config'Result.Slices_Per_Line = Slices
                  and then Compute_DSC_Config'Result.Slice_Width = Pic_Width / Slices
                  and then Compute_DSC_Config'Result.Chunk_Size =
                    ((Pic_Width / Slices) * Target_BPP + 7) / 8
                  and then Compute_DSC_Config'Result.Bits_Per_Pixel_x16 =
                    Unsigned_16 (Target_BPP) * 16;

   --  Encode a VESA DSC 1.2a Table 4-1 128-byte PPS payload.
   function Encode_DSC_PPS (Cfg : DSC_Config) return PPS_Bytes
     with Pre  => Cfg.Slice_Width <= 16_384
                  and then Cfg.Slice_Height <= 16_384
                  and then Cfg.Chunk_Size <= 16_384,
          Post => Encode_DSC_PPS'Result (0) = 16#12#
                  and then Decode_PPS_U16 (Encode_DSC_PPS'Result, 6) = Unsigned_16 (Cfg.Pic_Height)
                  and then Decode_PPS_U16 (Encode_DSC_PPS'Result, 8) = Unsigned_16 (Cfg.Pic_Width)
                  and then Decode_PPS_U16 (Encode_DSC_PPS'Result, 10) = Unsigned_16 (Cfg.Slice_Height)
                  and then Decode_PPS_U16 (Encode_DSC_PPS'Result, 12) = Unsigned_16 (Cfg.Slice_Width)
                  and then Decode_PPS_U16 (Encode_DSC_PPS'Result, 14) = Unsigned_16 (Cfg.Chunk_Size);

   function Decode_PPS_U16 (PPS : PPS_Bytes; Offset : Natural) return Unsigned_16 is
     (Shift_Left (Unsigned_16 (PPS (Offset)), 8) or Unsigned_16 (PPS (Offset + 1)))
     with Pre => Offset <= 126;

   ---------------------------------------------------------------------------
   --  HDMI 2.1a CVTEM 6-Packet Extended Metadata Packet (EMP) Framer
   ---------------------------------------------------------------------------
   --  HDMI 2.1a Section 7.4.4 / Table 7-40: CVTEM carries a 7-byte EMP header
   --  (New=0, End=0, DS_Type=0, AFR=0, VFR=1, Sync=1, Org_ID=1, Tag=2, Len=136)
   --  + 128-byte DSC PPS + 6 bytes (hfront, hsync, hback) + 2 reserved = 143 bytes,
   --  framed across 6 Generic Data Packets (28 PB bytes each, seq_idx 0..5).
   type CVTEM_EMP_Packets is array (0 .. 5) of MS.HDMI_InfoFrame_Words;

   function Build_HDMI_CVTEM_EMP
     (PPS     : PPS_Bytes;
      H_Front : Unsigned_16;
      H_Sync  : Unsigned_16;
      H_Back  : Unsigned_16) return CVTEM_EMP_Packets
     with Post =>
       (for all I in 0 .. 5 =>
          (Build_HDMI_CVTEM_EMP'Result (I) (0) and 16#FF#) = 16#7F#
          and then Unsigned_8 (Shift_Right (Build_HDMI_CVTEM_EMP'Result (I) (0), 16) and 16#FF#)
                   = Unsigned_8 (I))
       and then (Build_HDMI_CVTEM_EMP'Result (0) (0) and 16#0000_C000#) = 16#0000_8000#
       and then (Build_HDMI_CVTEM_EMP'Result (5) (0) and 16#0000_C000#) = 16#0000_4000#;

   --  Extract a single PPS byte (0..127) back out of a framed 6-packet CVTEM EMP
   --  for round-trip verification.
   function Extract_PPS_Byte_From_CVTEM
     (Pkts  : CVTEM_EMP_Packets;
      Index : Natural) return Unsigned_8
     with Pre => Index <= 127;

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 Compressed HDMI 2.1 Tri-Byte & OPTC Register Synthesis
   ---------------------------------------------------------------------------
   type DSC_TriByte_Timing is record
      HC_Active_TB        : Unsigned_16 := 0;
      HC_Blank_TB         : Unsigned_16 := 0;
      HC_Active_Blank_Reg : Unsigned_32 := 0;
      TB_Pixel_Format_Reg : Unsigned_32 := 0;
      OPTC_Format_Reg     : Unsigned_32 := 0;
   end record;

   --  Encode HDMI_TB_ENC_PIXEL_FORMAT (DMU seg 3, 0x08E0):
   --  bits [1:0] = encoding (0=RGB 4:4:4), bits [5:4] = color depth (0=8bpc, 1=10bpc),
   --  bit 8 = DSC compressed stream enable.
   function Encode_HDMI_TB_Pixel_Format
     (Depth   : DSC_Color_Depth;
      Use_DSC : Boolean) return Unsigned_32 is
     ((if Depth = Depth_10_BPC then Unsigned_32'(16#0000_0010#) else 0)
      or (if Use_DSC then Unsigned_32'(16#0000_0100#) else 0));

   --  Encode OPTC0_DATA_FORMAT_CONTROL (DMU seg 2, 0x1ACC):
   --  bits [2:0] = OPTC_DSC_MODE (0=off, 1=single-slice, 2=multi-slice),
   --  bits [19:4] = OPTC_DSC_BYTES_PER_PIXEL (Q16/integer bytes),
   --  bits [31:20] = OPTC_DSC_SLICE_WIDTH / 4 (encoded slice chunks).
   function Encode_OPTC_Data_Format_Cntl
     (Use_DSC     : Boolean;
      Slices      : DSC_Slice_Count;
      Slice_Width : Positive;
      Chunk_Size  : Positive) return Unsigned_32
     with Pre => Slice_Width <= 16_384 and then Chunk_Size <= 16_384;

   --  Compute compressed Tri-Byte active/blank counts and DCN 3.1.5 register values.
   function Compute_DSC_TriByte_Timing
     (Cfg       : DSC_Config;
      H_Blank   : Positive;
      FRL_Rate  : Cat.FRL_Rate) return DSC_TriByte_Timing
     with Pre  => Cfg.Slice_Width <= 16_384
                  and then Cfg.Chunk_Size <= 8_192
                  and then H_Blank <= 8_192
                  and then FRL_Rate in 1 .. 6,
          Post => Compute_DSC_TriByte_Timing'Result.HC_Active_TB > 0
                  and then Compute_DSC_TriByte_Timing'Result.HC_Blank_TB >= 24;

   ---------------------------------------------------------------------------
   --  10-bpc HUBP Surface Formats, CTA-861.3 HDR DRM InfoFrame & Transfer LUTs
   ---------------------------------------------------------------------------
   type Surface_Pixel_Format is
     (Fmt_ARGB8888,
      Fmt_ARGB2101010,
      Fmt_ABGR2101010);

   --  Exact DCN 3.1.5 HUBP0_SURFACE_CONFIG.SURFACE_PIXEL_FORMAT values
   --  (Linux dcn20_hubp.c: ARGB8888=8, ARGB2101010=10, ABGR2101010=11).
   function Encode_HUBP_Surface_Pixel_Format
     (Cur_Surface_Cfg : Unsigned_32;
      Fmt             : Surface_Pixel_Format) return Unsigned_32 is
     ((Cur_Surface_Cfg and not Unsigned_32'(16#0000_007F#))
      or (case Fmt is
             when Fmt_ARGB8888    => Unsigned_32'(8),
             when Fmt_ARGB2101010 => Unsigned_32'(10),
             when Fmt_ABGR2101010 => Unsigned_32'(11)));

   type HDR_EOTF is
     (EOTF_SDR_Gamma,
      EOTF_HDR_Gamma,
      EOTF_SMPTE_ST2084_PQ,
      EOTF_HLG);

   function EOTF_Code (E : HDR_EOTF) return Unsigned_8 is
     (case E is
         when EOTF_SDR_Gamma       => 0,
         when EOTF_HDR_Gamma       => 1,
         when EOTF_SMPTE_ST2084_PQ => 2,
         when EOTF_HLG             => 3);

   type HDR_Static_Metadata is record
      EOTF                  : HDR_EOTF    := EOTF_SDR_Gamma;
      --  CIE 1931 chromaticity coordinates in 0.00002 units (0..50_000).
      Display_Primary_R_X   : Unsigned_16 := 35_400; -- BT.2020 Red   (0.708)
      Display_Primary_R_Y   : Unsigned_16 := 14_600; -- BT.2020 Red   (0.292)
      Display_Primary_G_X   : Unsigned_16 :=  8_500; -- BT.2020 Green (0.170)
      Display_Primary_G_Y   : Unsigned_16 := 39_850; -- BT.2020 Green (0.797)
      Display_Primary_B_X   : Unsigned_16 :=  6_550; -- BT.2020 Blue  (0.131)
      Display_Primary_B_Y   : Unsigned_16 :=  2_300; -- BT.2020 Blue  (0.046)
      White_Point_X         : Unsigned_16 := 15_635; -- D65 (0.3127)
      White_Point_Y         : Unsigned_16 := 16_450; -- D65 (0.3290)
      Max_Display_Lum_Nits  : Unsigned_16 := 1_000;  -- cd/m^2
      Min_Display_Lum_0001  : Unsigned_16 := 50;     -- 0.0050 cd/m^2
      Max_CLL_Nits          : Unsigned_16 := 1_000;
      Max_FALL_Nits         : Unsigned_16 := 400;
   end record;

   BT2020_D65_PQ_1000Nit_Default : constant HDR_Static_Metadata :=
     (EOTF => EOTF_SMPTE_ST2084_PQ, others => <>);

   --  Verify CTA-861 InfoFrame 8-bit checksum (sum of HB0..HB2 + SB0..SB27 mod 256 = 0;
   --  unused trailing bytes in Pkt (1..7) are zero).
   function Word_Byte_Sum (W : Unsigned_32) return Unsigned_8 is
     (Unsigned_8 (W and 16#FF#)
      + Unsigned_8 (Shift_Right (W, 8) and 16#FF#)
      + Unsigned_8 (Shift_Right (W, 16) and 16#FF#)
      + Unsigned_8 (Shift_Right (W, 24) and 16#FF#));

   function Header_Byte_Sum (W0 : Unsigned_32) return Unsigned_8 is
     (Unsigned_8 (W0 and 16#FF#)
      + Unsigned_8 (Shift_Right (W0, 8) and 16#FF#)
      + Unsigned_8 (Shift_Right (W0, 16) and 16#FF#));

   function Tail_Byte_Sum (W2, W3, W4, W5, W6, W7 : Unsigned_32) return Unsigned_8 is
     (Word_Byte_Sum (W2)
      + Word_Byte_Sum (W3)
      + Word_Byte_Sum (W4)
      + Word_Byte_Sum (W5)
      + Word_Byte_Sum (W6)
      + Word_Byte_Sum (W7));

   function InfoFrame_Byte_Sum (Pkt : MS.HDMI_InfoFrame_Words) return Unsigned_8 is
     (Header_Byte_Sum (Pkt (0))
      + Word_Byte_Sum (Pkt (1))
      + Tail_Byte_Sum (Pkt (2), Pkt (3), Pkt (4), Pkt (5), Pkt (6), Pkt (7)));

   function InfoFrame_Checksum_Valid (Pkt : MS.HDMI_InfoFrame_Words) return Boolean is
     (InfoFrame_Byte_Sum (Pkt) = 0);

   --  Build CTA-861.3 Dynamic Range and Mastering (DRM) InfoFrame
   --  (HB0 = 0x87, HB1 = 0x01, HB2 = 0x1A = 26 payload bytes).
   function Build_HDMI_DRM_InfoFrame
     (Meta : HDR_Static_Metadata) return MS.HDMI_InfoFrame_Words
     with Post =>
       (Build_HDMI_DRM_InfoFrame'Result (0) and 16#00FF_FFFF#) = 16#001A_0187#
       and then InfoFrame_Checksum_Valid (Build_HDMI_DRM_InfoFrame'Result);

   --  Build CTA-861 AVI InfoFrame supporting both BT.709 SDR and BT.2020 RGB HDR.
   function Build_HDMI_AVI_InfoFrame_Ex
     (VIC        : Unsigned_8 := 0;
      BT2020_RGB : Boolean    := False) return MS.HDMI_InfoFrame_Words
     with Post =>
       (Build_HDMI_AVI_InfoFrame_Ex'Result (0) and 16#00FF_FFFF#) = 16#000D_0282#
       and then InfoFrame_Checksum_Valid (Build_HDMI_AVI_InfoFrame_Ex'Result);

   --  Monotonic 33-point normalized 16-bit transfer curve LUT (0..65535) for
   --  DCN DPP/MPC color management (sRGB / SMPTE ST 2084 PQ / HLG).
   type Transfer_LUT_33 is array (0 .. 32) of Unsigned_16;

   function Is_Monotonic_LUT (L : Transfer_LUT_33) return Boolean is
     (L (0) = 0
      and then L (32) = 65_535
      and then (for all I in 0 .. 31 => L (I) <= L (I + 1)));

   function Build_HDR_Transfer_LUT (EOTF : HDR_EOTF) return Transfer_LUT_33
     with Post => Is_Monotonic_LUT (Build_HDR_Transfer_LUT'Result);
end Radeon_GPU_DCN315_DSC_HDR;
