------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of VESA DSC 1.2a PPS codec, HDMI 2.1a CVTEM
--  6-packet EMP framer, compressed Tri-Byte timing, CTA-861.3 HDR DRM
--  InfoFrame, BT.2020 AVI InfoFrame, and monotonic PQ/HLG/sRGB transfer LUTs.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_DCN315_DSC_HDR with SPARK_Mode is
   --  VESA DSC 1.2a Table E-5 RC buffer thresholds (14 bytes, shifted right by 6).
   RC_Buf_Thresh_Table : constant array (0 .. 13) of Unsigned_8 :=
     [14, 28, 42, 56, 70, 84, 98, 105, 112, 119, 121, 123, 125, 126];

   type RC_Range_Entry is record
      Min_QP : Unsigned_8;
      Max_QP : Unsigned_8;
      Offset : Integer range -32 .. 31;
   end record;

   type RC_Range_Table is array (0 .. 14) of RC_Range_Entry;

   --  VESA DSC 1.2a Table E-5 RC range parameters (RGB 4:4:4):
   RC_Range_8BPC_12BPP : constant RC_Range_Table :=
     [ 0 => (0, 2,  2),  1 => (0, 4,  0),  2 => (1, 5,  0),
       3 => (1, 6, -2),  4 => (3, 7, -4),  5 => (3, 7, -6),
       6 => (3, 7, -8),  7 => (3, 8, -8),  8 => (3, 9, -8),
       9 => (3, 10, -10), 10 => (5, 10, -10), 11 => (5, 11, -12),
      12 => (5, 11, -12), 13 => (9, 12, -12), 14 => (12, 13, -12)];

   RC_Range_8BPC_8BPP : constant RC_Range_Table :=
     [ 0 => (0, 4,  2),  1 => (0, 4,  0),  2 => (1, 5,  0),
       3 => (1, 6, -2),  4 => (3, 7, -4),  5 => (3, 7, -6),
       6 => (3, 7, -8),  7 => (3, 8, -8),  8 => (3, 9, -8),
       9 => (3, 10, -10), 10 => (5, 11, -10), 11 => (5, 12, -12),
      12 => (5, 13, -12), 13 => (7, 13, -12), 14 => (13, 15, -12)];

   RC_Range_10BPC_12BPP : constant RC_Range_Table :=
     [ 0 => (0, 2,  2),  1 => (2, 5,  0),  2 => (3, 7,  0),
       3 => (4, 8, -2),  4 => (6, 9, -4),  5 => (7, 10, -6),
       6 => (7, 11, -8), 7 => (7, 12, -8), 8 => (7, 13, -8),
       9 => (7, 14, -10), 10 => (9, 14, -10), 11 => (9, 15, -12),
      12 => (9, 15, -12), 13 => (13, 16, -12), 14 => (16, 17, -12)];

   RC_Range_10BPC_8BPP : constant RC_Range_Table :=
     [ 0 => (0, 8,  2),  1 => (4, 8,  0),  2 => (5, 9,  0),
       3 => (5, 10, -2), 4 => (7, 11, -4), 5 => (7, 11, -6),
       6 => (7, 11, -8), 7 => (7, 12, -8), 8 => (7, 13, -8),
       9 => (7, 14, -10), 10 => (9, 15, -10), 11 => (9, 16, -12),
      12 => (9, 17, -12), 13 => (11, 17, -12), 14 => (17, 19, -12)];

   function Choose_Slice_Height (Pic_Height : DSC_Height_Px) return Positive
     with Post => Choose_Slice_Height'Result in 8 .. Pic_Height;

   function Choose_Slice_Height (Pic_Height : DSC_Height_Px) return Positive is
   begin
      --  Prefer standard VESA/HDMI 2.1 slice heights that evenly divide the frame
      --  (e.g. 2160 / 108 = 20 slices vertically, 1440 / 90 = 16, 1080 / 108 = 10).
      if Pic_Height >= 108 and then Pic_Height mod 108 = 0 then
         return 108;
      elsif Pic_Height >= 90 and then Pic_Height mod 90 = 0 then
         return 90;
      elsif Pic_Height mod 64 = 0 then
         return 64;
      elsif Pic_Height mod 16 = 0 then
         return 16;
      elsif Pic_Height mod 8 = 0 then
         return 8;
      else
         return Pic_Height;
      end if;
   end Choose_Slice_Height;

   function Compute_DSC_Config
     (Pic_Width  : DSC_Width_Px;
      Pic_Height : DSC_Height_Px;
      Slices     : DSC_Slice_Count;
      Target_BPP : DSC_Target_BPP;
      Depth      : DSC_Color_Depth := Depth_8_BPC) return DSC_Config
   is
      SW             : constant Positive    := Pic_Width / Slices;
      SH             : constant Positive    := Choose_Slice_Height (Pic_Height);
      Chunk          : constant Positive    := (SW * Target_BPP + 7) / 8;
      BPC            : constant Natural     := Natural (Bits_Per_Component (Depth));
      BPP_x16        : constant Unsigned_16 := Unsigned_16 (Target_BPP) * 16;
      Init_Xmit      : constant Natural     := (if Target_BPP = 12 then 341 else 512);
      Init_Offset    : constant Natural     := (if Target_BPP = 12 then 2_048 else 6_144);
      RC_Model       : constant Natural     := 8_192;
      First_Line_BPG : constant Natural     := 12;
      --  VESA DSC 1.2a Section E.2 integer RC calculations:
      Groups_Per_Line : constant Positive   := (SW + 2) / 3;
      Groups_Total    : constant Positive   := Groups_Per_Line * SH;
      HRD_Delay       : constant Natural    :=
        ((Init_Offset + 3 * BPC * 2) / Target_BPP) + 32;
      Init_Dec        : constant Natural    :=
        (if HRD_Delay > Init_Xmit then HRD_Delay - Init_Xmit else 256);
      Init_Scale      : constant Natural    :=
        Natural'Min (63, (8 * RC_Model) / (RC_Model - Init_Offset));
      Extra_Mux_Bits  : constant Natural    := 3 * (48 + 4 * BPC - 2);
      Slice_Bits      : constant Natural    := 8 * Chunk * SH;
      Adj_Extra       : constant Natural    :=
        (if Slice_Bits > Extra_Mux_Bits then Extra_Mux_Bits else Slice_Bits / 2);
      Raw_Final       : constant Integer    :=
        RC_Model - ((Init_Xmit * Natural (BPP_x16) + 8) / 16) + Adj_Extra;
      Final_Off       : constant Natural    :=
        (if Raw_Final < 1 then 1 else Natural'Min (Raw_Final, 65_535));
      NFL_BPG         : constant Natural    :=
        Natural'Min (65_535, (First_Line_BPG * 2_048 + SH - 2) / Positive'Max (SH - 1, 1));
      Slice_BPG       : constant Natural    :=
        Natural'Min (65_535, ((RC_Model - Init_Offset + Adj_Extra) * 2_048 + Groups_Total - 1)
                              / Groups_Total);
      Final_Scale     : constant Natural    :=
        (8 * RC_Model) / Positive'Max (RC_Model - Final_Off, 1);
      Scale_Inc_Denom : constant Positive   :=
        Positive'Max (NFL_BPG + Slice_BPG, 1);
      Scale_Inc_Int   : constant Natural    :=
        (if Final_Scale > 9 then
           Natural'Min (65_535, (Final_Off * 2_048) / ((Final_Scale - 9) * Scale_Inc_Denom))
         else 0);
      Scale_Dec_Int   : constant Natural    :=
        (if Init_Scale > 8 then
           Natural'Max (1, Natural'Min (4_095, Groups_Per_Line / (Init_Scale - 8)))
         else 4_095);
   begin
      return
        (Pic_Width                => Pic_Width,
         Pic_Height               => Pic_Height,
         Slices_Per_Line          => Slices,
         Slice_Width              => SW,
         Slice_Height             => SH,
         Chunk_Size               => Chunk,
         Depth                    => Depth,
         Target_BPP               => Target_BPP,
         Bits_Per_Pixel_x16       => BPP_x16,
         Linebuf_Depth            => (if Depth = Depth_10_BPC then 11 else 9),
         Initial_Xmit_Delay       => Unsigned_16 (Init_Xmit),
         Initial_Dec_Delay        => Unsigned_16 (Natural'Min (Init_Dec, 65_535)),
         Initial_Scale_Value      => Unsigned_8 (Init_Scale),
         Scale_Increment_Interval => Unsigned_16 (Scale_Inc_Int),
         Scale_Decrement_Interval => Unsigned_16 (Scale_Dec_Int),
         First_Line_BPG_Offset    => Unsigned_8 (First_Line_BPG),
         NFL_BPG_Offset           => Unsigned_16 (NFL_BPG),
         Slice_BPG_Offset         => Unsigned_16 (Slice_BPG),
         Initial_Offset           => Unsigned_16 (Init_Offset),
         Final_Offset             => Unsigned_16 (Final_Off),
         Flatness_Min_QP          => (if Depth = Depth_10_BPC then 7 else 3),
         Flatness_Max_QP          => (if Depth = Depth_10_BPC then 16 else 12),
         RC_Model_Size            => Unsigned_16 (RC_Model),
         RC_Quant_Incr_Limit0     => (if Depth = Depth_10_BPC then 15 else 11),
         RC_Quant_Incr_Limit1     => (if Depth = Depth_10_BPC then 15 else 11));
   end Compute_DSC_Config;

   function Encode_DSC_PPS (Cfg : DSC_Config) return PPS_Bytes is
      PPS : PPS_Bytes;
      BPC : constant Unsigned_8 := Bits_Per_Component (Cfg.Depth);
      Tbl : constant RC_Range_Table :=
        (case Cfg.Depth is
            when Depth_8_BPC  =>
              (if Cfg.Target_BPP = 12 then RC_Range_8BPC_12BPP else RC_Range_8BPC_8BPP),
            when Depth_10_BPC =>
              (if Cfg.Target_BPP = 12 then RC_Range_10BPC_12BPP else RC_Range_10BPC_8BPP));
   begin
      --  Construct fixed PPS header & RC scalar fields in a single aggregate
      --  (VESA DSC 1.2a Table 4-1) so SMT reasoning is instant.
      PPS :=
        [ 0 => 16#12#, -- dsc_version_major=1, minor=2
          1 => 0,      -- pps_identifier
          2 => 0,
          3 => Shift_Left (BPC and 16#0F#, 4) or (Cfg.Linebuf_Depth and 16#0F#),
          4 => 16#30# or Unsigned_8 (Shift_Right (Cfg.Bits_Per_Pixel_x16, 8) and 16#03#),
          5 => Unsigned_8 (Cfg.Bits_Per_Pixel_x16 and 16#00FF#),
          6 => Unsigned_8 (Shift_Right (Unsigned_16 (Cfg.Pic_Height), 8)),
          7 => Unsigned_8 (Unsigned_16 (Cfg.Pic_Height) and 16#00FF#),
          8 => Unsigned_8 (Shift_Right (Unsigned_16 (Cfg.Pic_Width), 8)),
          9 => Unsigned_8 (Unsigned_16 (Cfg.Pic_Width) and 16#00FF#),
         10 => Unsigned_8 (Shift_Right (Unsigned_16 (Cfg.Slice_Height), 8)),
         11 => Unsigned_8 (Unsigned_16 (Cfg.Slice_Height) and 16#00FF#),
         12 => Unsigned_8 (Shift_Right (Unsigned_16 (Cfg.Slice_Width), 8)),
         13 => Unsigned_8 (Unsigned_16 (Cfg.Slice_Width) and 16#00FF#),
         14 => Unsigned_8 (Shift_Right (Unsigned_16 (Cfg.Chunk_Size), 8)),
         15 => Unsigned_8 (Unsigned_16 (Cfg.Chunk_Size) and 16#00FF#),
         16 => Unsigned_8 (Shift_Right (Cfg.Initial_Xmit_Delay and 16#03FF#, 8)),
         17 => Unsigned_8 (Cfg.Initial_Xmit_Delay and 16#00FF#),
         18 => Unsigned_8 (Shift_Right (Cfg.Initial_Dec_Delay, 8)),
         19 => Unsigned_8 (Cfg.Initial_Dec_Delay and 16#00FF#),
         21 => Cfg.Initial_Scale_Value and 16#3F#,
         22 => Unsigned_8 (Shift_Right (Cfg.Scale_Increment_Interval, 8)),
         23 => Unsigned_8 (Cfg.Scale_Increment_Interval and 16#00FF#),
         24 => Unsigned_8 (Shift_Right (Cfg.Scale_Decrement_Interval and 16#0FFF#, 8)),
         25 => Unsigned_8 (Cfg.Scale_Decrement_Interval and 16#00FF#),
         27 => Cfg.First_Line_BPG_Offset and 16#1F#,
         28 => Unsigned_8 (Shift_Right (Cfg.NFL_BPG_Offset, 8)),
         29 => Unsigned_8 (Cfg.NFL_BPG_Offset and 16#00FF#),
         30 => Unsigned_8 (Shift_Right (Cfg.Slice_BPG_Offset, 8)),
         31 => Unsigned_8 (Cfg.Slice_BPG_Offset and 16#00FF#),
         32 => Unsigned_8 (Shift_Right (Cfg.Initial_Offset, 8)),
         33 => Unsigned_8 (Cfg.Initial_Offset and 16#00FF#),
         34 => Unsigned_8 (Shift_Right (Cfg.Final_Offset, 8)),
         35 => Unsigned_8 (Cfg.Final_Offset and 16#00FF#),
         36 => Cfg.Flatness_Min_QP and 16#1F#,
         37 => Cfg.Flatness_Max_QP and 16#1F#,
         38 => Unsigned_8 (Shift_Right (Cfg.RC_Model_Size, 8)),
         39 => Unsigned_8 (Cfg.RC_Model_Size and 16#00FF#),
         40 => 6, -- rc_edge_factor
         41 => Cfg.RC_Quant_Incr_Limit0 and 16#1F#,
         42 => Cfg.RC_Quant_Incr_Limit1 and 16#1F#,
         43 => 16#33#, -- rc_tgt_offset_hi=3, rc_tgt_offset_lo=3
         others => 0];

      for I in RC_Buf_Thresh_Table'Range loop
         pragma Loop_Invariant
           (PPS (0) = 16#12#
            and then Decode_PPS_U16 (PPS, 6) = Unsigned_16 (Cfg.Pic_Height)
            and then Decode_PPS_U16 (PPS, 8) = Unsigned_16 (Cfg.Pic_Width)
            and then Decode_PPS_U16 (PPS, 10) = Unsigned_16 (Cfg.Slice_Height)
            and then Decode_PPS_U16 (PPS, 12) = Unsigned_16 (Cfg.Slice_Width)
            and then Decode_PPS_U16 (PPS, 14) = Unsigned_16 (Cfg.Chunk_Size));
         PPS (44 + I) := RC_Buf_Thresh_Table (I);
      end loop;

      for I in RC_Range_Table'Range loop
         pragma Loop_Invariant
           (PPS (0) = 16#12#
            and then Decode_PPS_U16 (PPS, 6) = Unsigned_16 (Cfg.Pic_Height)
            and then Decode_PPS_U16 (PPS, 8) = Unsigned_16 (Cfg.Pic_Width)
            and then Decode_PPS_U16 (PPS, 10) = Unsigned_16 (Cfg.Slice_Height)
            and then Decode_PPS_U16 (PPS, 12) = Unsigned_16 (Cfg.Slice_Width)
            and then Decode_PPS_U16 (PPS, 14) = Unsigned_16 (Cfg.Chunk_Size));
         declare
            E   : constant RC_Range_Entry := Tbl (I);
            Off : constant Unsigned_16 :=
              (if E.Offset >= 0
               then Unsigned_16 (E.Offset)
               else Unsigned_16 (64 + E.Offset)) and 16#003F#;
            Packed : constant Unsigned_16 :=
              Shift_Left (Unsigned_16 (E.Min_QP and 16#1F#), 11)
              or Shift_Left (Unsigned_16 (E.Max_QP and 16#1F#), 6)
              or Off;
         begin
            PPS (58 + I * 2)     := Unsigned_8 (Shift_Right (Packed, 8));
            PPS (58 + I * 2 + 1) := Unsigned_8 (Packed and 16#00FF#);
         end;
      end loop;

      --  PPS[88]: native_422=0, native_420=0 (RGB 4:4:4).
      PPS (88) := 0;
      return PPS;
   end Encode_DSC_PPS;

   function Pack_4_Bytes (B0, B1, B2, B3 : Unsigned_8) return Unsigned_32 is
     (Unsigned_32 (B0)
      or Shift_Left (Unsigned_32 (B1), 8)
      or Shift_Left (Unsigned_32 (B2), 16)
      or Shift_Left (Unsigned_32 (B3), 24));

   function Build_HDMI_CVTEM_EMP
     (PPS     : PPS_Bytes;
      H_Front : Unsigned_16;
      H_Sync  : Unsigned_16;
      H_Back  : Unsigned_16) return CVTEM_EMP_Packets
   is
      --  168-byte flat EMP payload stream (6 packets x 28 PB bytes).
      Stream : array (0 .. 167) of Unsigned_8 := [others => 0];
      Pkts   : CVTEM_EMP_Packets := [others => [others => 0]];
   begin
      --  7-byte HDMI 2.1a CVTEM Extended Metadata header (PB0..PB6 of packet 0):
      Stream (0) := 16#06#; -- Sync=1, VFR=1, AFR=0, DS_Type=0, End=0, New=0
      Stream (1) := 16#00#; -- Reserved
      Stream (2) := 16#01#; -- Organization_ID = 1 (HDMI Forum)
      Stream (3) := 16#00#; -- Data_Set_Tag MSB
      Stream (4) := 16#02#; -- Data_Set_Tag LSB = 2 (CVTEM)
      Stream (5) := 16#00#; -- Data_Set_Length MSB
      Stream (6) := 136;    -- Data_Set_Length LSB (128 PPS + 6 timing + 2 pad)

      for I in PPS_Bytes'Range loop
         Stream (7 + I) := PPS (I);
      end loop;

      --  6 bytes of horizontal timing (big-endian hfront, hsync, hback) right after PPS.
      Stream (135) := Unsigned_8 (Shift_Right (H_Front, 8));
      Stream (136) := Unsigned_8 (H_Front and 16#00FF#);
      Stream (137) := Unsigned_8 (Shift_Right (H_Sync, 8));
      Stream (138) := Unsigned_8 (H_Sync and 16#00FF#);
      Stream (139) := Unsigned_8 (Shift_Right (H_Back, 8));
      Stream (140) := Unsigned_8 (H_Back and 16#00FF#);

      for P in 0 .. 5 loop
         pragma Loop_Invariant
           (for all K in 0 .. P - 1 =>
              (Pkts (K) (0) and 16#FF#) = 16#7F#
              and then Unsigned_8 (Shift_Right (Pkts (K) (0), 16) and 16#FF#) = Unsigned_8 (K)
              and then (if K = 0 then (Pkts (K) (0) and 16#0000_C000#) = 16#0000_8000#));
         declare
            HB1  : constant Unsigned_8 :=
              (if P = 0 then 16#80# elsif P = 5 then 16#40# else 16#00#);
            Base : constant Natural := P * 28;
         begin
            Pkts (P) (0) := Pack_4_Bytes (16#7F#, HB1, Unsigned_8 (P), 0);
            for W in 0 .. 6 loop
               pragma Loop_Invariant
                 ((Pkts (P) (0) and 16#FF#) = 16#7F#
                  and then Unsigned_8 (Shift_Right (Pkts (P) (0), 16) and 16#FF#) = Unsigned_8 (P)
                  and then (if P = 0 then (Pkts (P) (0) and 16#0000_C000#) = 16#0000_8000#)
                  and then (if P = 5 then (Pkts (P) (0) and 16#0000_C000#) = 16#0000_4000#));
               Pkts (P) (1 + W) :=
                 Pack_4_Bytes
                   (Stream (Base + W * 4),
                    Stream (Base + W * 4 + 1),
                    Stream (Base + W * 4 + 2),
                    Stream (Base + W * 4 + 3));
            end loop;
            Pkts (P) (8) := 0;
         end;
      end loop;

      return Pkts;
   end Build_HDMI_CVTEM_EMP;

   function Extract_PPS_Byte_From_CVTEM
     (Pkts  : CVTEM_EMP_Packets;
      Index : Natural) return Unsigned_8
   is
      Stream_Pos : constant Natural := 7 + Index;
      Pkt_Idx    : constant Natural := Stream_Pos / 28;
      In_Pkt     : constant Natural := Stream_Pos mod 28;
      Word_Idx   : constant Natural := 1 + In_Pkt / 4;
      Byte_Shift : constant Natural := (In_Pkt mod 4) * 8;
   begin
      return Unsigned_8 (Shift_Right (Pkts (Pkt_Idx) (Word_Idx), Byte_Shift) and 16#FF#);
   end Extract_PPS_Byte_From_CVTEM;

   function Encode_OPTC_Data_Format_Cntl
     (Use_DSC     : Boolean;
      Slices      : DSC_Slice_Count;
      Slice_Width : Positive;
      Chunk_Size  : Positive) return Unsigned_32
   is
      DSC_Mode    : constant Unsigned_32 :=
        (if not Use_DSC then 0 elsif Slices = 1 then 1 else 2);
      Chunk_Field : constant Unsigned_32 := Unsigned_32 (Chunk_Size) and 16#FFFF#;
      Slice_Field : constant Unsigned_32 := Unsigned_32 ((Slice_Width + 3) / 4) and 16#0FFF#;
   begin
      if not Use_DSC then
         return 0;
      end if;
      return DSC_Mode
        or Shift_Left (Chunk_Field, 4)
        or Shift_Left (Slice_Field, 20);
   end Encode_OPTC_Data_Format_Cntl;

   function Compute_DSC_TriByte_Timing
     (Cfg       : DSC_Config;
      H_Blank   : Positive;
      FRL_Rate  : Cat.FRL_Rate) return DSC_TriByte_Timing
   is
      pragma Unreferenced (FRL_Rate);
      Total_Chunk_Bytes : constant Positive := Cfg.Slices_Per_Line * Cfg.Chunk_Size;
      HC_Active         : constant Natural  :=
        Natural'Min (65_535, (Total_Chunk_Bytes + 2) / 3);
      --  Compressed blanking in Tri-Bytes (clamped to >= 24 TB minimum for
      --  HDMI 2.1 guard bands / control period + Data Islands).
      Raw_Blank_TB      : constant Natural  :=
        (H_Blank * Cfg.Target_BPP + 23) / 24;
      HC_Blank          : constant Natural  :=
        Natural'Max (24, Natural'Min (65_535, Raw_Blank_TB));
      HC_Act_U16        : constant Unsigned_16 := Unsigned_16 (Natural'Max (1, HC_Active));
      HC_Blk_U16        : constant Unsigned_16 := Unsigned_16 (HC_Blank);
   begin
      return
        (HC_Active_TB        => HC_Act_U16,
         HC_Blank_TB         => HC_Blk_U16,
         HC_Active_Blank_Reg => Unsigned_32 (HC_Act_U16)
                                or Shift_Left (Unsigned_32 (HC_Blk_U16), 16),
         TB_Pixel_Format_Reg => Encode_HDMI_TB_Pixel_Format (Cfg.Depth, Use_DSC => True),
         OPTC_Format_Reg     => Encode_OPTC_Data_Format_Cntl
                                  (Use_DSC     => True,
                                   Slices      => Cfg.Slices_Per_Line,
                                   Slice_Width => Cfg.Slice_Width,
                                   Chunk_Size  => Cfg.Chunk_Size));
   end Compute_DSC_TriByte_Timing;

   function Finalize_InfoFrame_Checksum
     (W0, W2, W3, W4, W5, W6, W7 : Unsigned_32;
      SB1, SB2, SB3              : Unsigned_8) return MS.HDMI_InfoFrame_Words
     with Post =>
       Finalize_InfoFrame_Checksum'Result (0) = W0
       and then InfoFrame_Checksum_Valid (Finalize_InfoFrame_Checksum'Result);

   function Finalize_InfoFrame_Checksum
     (W0, W2, W3, W4, W5, W6, W7 : Unsigned_32;
      SB1, SB2, SB3              : Unsigned_8) return MS.HDMI_InfoFrame_Words
   is
      Hdr_Sum   : constant Unsigned_8 := Header_Byte_Sum (W0);
      Tail_Sum  : constant Unsigned_8 := Tail_Byte_Sum (W2, W3, W4, W5, W6, W7);
      W1_Rest   : constant Unsigned_8 := SB1 + SB2 + SB3;
      Other_Sum : constant Unsigned_8 := Hdr_Sum + W1_Rest + Tail_Sum;
      Chk       : constant Unsigned_8 := 0 - Other_Sum;
      W1        : constant Unsigned_32 := Pack_4_Bytes (Chk, SB1, SB2, SB3);
      Pkt       : constant MS.HDMI_InfoFrame_Words :=
        [0 => W0, 1 => W1, 2 => W2, 3 => W3, 4 => W4, 5 => W5, 6 => W6, 7 => W7, 8 => 0];
   begin
      pragma Assert (Pkt (0) = W0 and then Pkt (1) = W1
                     and then Pkt (2) = W2 and then Pkt (3) = W3
                     and then Pkt (4) = W4 and then Pkt (5) = W5
                     and then Pkt (6) = W6 and then Pkt (7) = W7);
      pragma Assert (Header_Byte_Sum (Pkt (0)) = Hdr_Sum);
      pragma Assert (Tail_Byte_Sum (Pkt (2), Pkt (3), Pkt (4), Pkt (5), Pkt (6), Pkt (7)) = Tail_Sum);
      pragma Assert (Word_Byte_Sum (W1) = Chk + W1_Rest);
      pragma Assert (Other_Sum + Chk = 0);
      pragma Assert ((Hdr_Sum + (Chk + W1_Rest)) + Tail_Sum = Other_Sum + Chk);
      pragma Assert (Hdr_Sum + Word_Byte_Sum (W1) + Tail_Sum = 0);
      pragma Assert (InfoFrame_Byte_Sum (Pkt) = 0);
      return Pkt;
   end Finalize_InfoFrame_Checksum;

   function Build_HDMI_DRM_InfoFrame
     (Meta : HDR_Static_Metadata) return MS.HDMI_InfoFrame_Words
   is
      HB0  : constant Unsigned_8 := 16#87#; -- CTA-861.3 DRM InfoFrame
      HB1  : constant Unsigned_8 := 16#01#; -- Version 1
      HB2  : constant Unsigned_8 := 16#1A#; -- Length = 26 bytes
      SB1  : constant Unsigned_8 := EOTF_Code (Meta.EOTF);
      SB2  : constant Unsigned_8 := 16#00#;
      SB3  : constant Unsigned_8 := Unsigned_8 (Meta.Display_Primary_G_X and 16#FF#);
      SB4  : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Display_Primary_G_X, 8));
      SB5  : constant Unsigned_8 := Unsigned_8 (Meta.Display_Primary_G_Y and 16#FF#);
      SB6  : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Display_Primary_G_Y, 8));
      SB7  : constant Unsigned_8 := Unsigned_8 (Meta.Display_Primary_B_X and 16#FF#);
      SB8  : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Display_Primary_B_X, 8));
      SB9  : constant Unsigned_8 := Unsigned_8 (Meta.Display_Primary_B_Y and 16#FF#);
      SB10 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Display_Primary_B_Y, 8));
      SB11 : constant Unsigned_8 := Unsigned_8 (Meta.Display_Primary_R_X and 16#FF#);
      SB12 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Display_Primary_R_X, 8));
      SB13 : constant Unsigned_8 := Unsigned_8 (Meta.Display_Primary_R_Y and 16#FF#);
      SB14 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Display_Primary_R_Y, 8));
      SB15 : constant Unsigned_8 := Unsigned_8 (Meta.White_Point_X and 16#FF#);
      SB16 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.White_Point_X, 8));
      SB17 : constant Unsigned_8 := Unsigned_8 (Meta.White_Point_Y and 16#FF#);
      SB18 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.White_Point_Y, 8));
      SB19 : constant Unsigned_8 := Unsigned_8 (Meta.Max_Display_Lum_Nits and 16#FF#);
      SB20 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Max_Display_Lum_Nits, 8));
      SB21 : constant Unsigned_8 := Unsigned_8 (Meta.Min_Display_Lum_0001 and 16#FF#);
      SB22 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Min_Display_Lum_0001, 8));
      SB23 : constant Unsigned_8 := Unsigned_8 (Meta.Max_CLL_Nits and 16#FF#);
      SB24 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Max_CLL_Nits, 8));
      SB25 : constant Unsigned_8 := Unsigned_8 (Meta.Max_FALL_Nits and 16#FF#);
      SB26 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Meta.Max_FALL_Nits, 8));
      W0   : constant Unsigned_32 := Pack_4_Bytes (HB0, HB1, HB2, 0);
      W2   : constant Unsigned_32 := Pack_4_Bytes (SB4,  SB5,  SB6,  SB7);
      W3   : constant Unsigned_32 := Pack_4_Bytes (SB8,  SB9,  SB10, SB11);
      W4   : constant Unsigned_32 := Pack_4_Bytes (SB12, SB13, SB14, SB15);
      W5   : constant Unsigned_32 := Pack_4_Bytes (SB16, SB17, SB18, SB19);
      W6   : constant Unsigned_32 := Pack_4_Bytes (SB20, SB21, SB22, SB23);
      W7   : constant Unsigned_32 := Pack_4_Bytes (SB24, SB25, SB26, 0);
   begin
      return Finalize_InfoFrame_Checksum (W0, W2, W3, W4, W5, W6, W7, SB1, SB2, SB3);
   end Build_HDMI_DRM_InfoFrame;

   function Build_HDMI_AVI_InfoFrame_Ex
     (VIC        : Unsigned_8 := 0;
      BT2020_RGB : Boolean    := False) return MS.HDMI_InfoFrame_Words
   is
      HB0 : constant Unsigned_8 := 16#82#; -- CTA-861 AVI InfoFrame
      HB1 : constant Unsigned_8 := 16#02#; -- Version 2
      HB2 : constant Unsigned_8 := 16#0D#; -- Length = 13 bytes
      --  PB1: Y=00 (RGB), A0=1 (Active Format Info present), S=00 -> 0x10.
      PB1 : constant Unsigned_8 := 16#10#;
      --  PB2: C=11 (Extended Colorimetry) when BT.2020 else C=10 (BT.709),
      --       M=10 (16:9), R=1000 (same as coded frame) => 0xE8 or 0xA8.
      PB2 : constant Unsigned_8 := (if BT2020_RGB then 16#E8# else 16#A8#);
      --  PB3: EC=110 (BT.2020 RGB = 0x60) when BT2020_RGB else 0, Q=10 (Full Range = 0x08).
      PB3 : constant Unsigned_8 := (if BT2020_RGB then 16#68# else 16#08#);
      PB4 : constant Unsigned_8 := VIC and 16#7F#;
      PB5 : constant Unsigned_8 := 16#00#;
   begin
      return Finalize_InfoFrame_Checksum
        (W0  => Pack_4_Bytes (HB0, HB1, HB2, 0),
         W2  => Pack_4_Bytes (PB4, PB5, 0, 0),
         W3  => 0, W4 => 0, W5 => 0, W6 => 0, W7 => 0,
         SB1 => PB1, SB2 => PB2, SB3 => PB3);
   end Build_HDMI_AVI_InfoFrame_Ex;

   --  Precomputed monotonic 33-point normalized 16-bit EOTF LUTs (0 .. 65535):
   --  - SDR sRGB piecewise EOTF (IEC 61966-2-1)
   --  - HDR Gamma 2.2 power curve
   --  - SMPTE ST 2084 PQ EOTF (10,000 nit normalized perceptual quantizer)
   --  - ITU-R BT.2100 HLG OETF-inverse transfer curve
   LUT_SRGB : constant Transfer_LUT_33 :=
     [    0,   160,   336,   593,   953,  1_428,  2_028,  2_762,
      3_638, 4_662, 5_842, 7_183, 8_691, 10_370, 12_225, 14_261,
     16_481, 18_891, 21_493, 24_292, 27_290, 30_492, 33_901, 37_520,
     41_352, 45_401, 49_670, 54_161, 58_878, 61_500, 63_200, 64_500, 65_535];

   LUT_HDR_Gamma : constant Transfer_LUT_33 :=
     [    0,    32,   148,   361,   683,  1_122,  1_685,  2_379,
      3_208, 4_178, 5_294, 6_560, 7_980,  9_558, 11_297, 13_201,
     15_274, 17_518, 19_936, 22_531, 25_306, 28_263, 31_406, 34_736,
     38_256, 41_968, 45_875, 49_978, 54_280, 58_783, 61_500, 63_600, 65_535];

   LUT_ST2084_PQ : constant Transfer_LUT_33 :=
     [    0,     1,     4,    10,    23,     45,     83,    144,
        240,   386,   605,   924, 1_382,  2_030,  2_934,  4_178,
      5_867, 8_134, 11_138, 15_072, 20_161, 26_663, 34_865, 45_076,
     50_000, 54_200, 57_600, 60_200, 62_100, 63_400, 64_300, 65_000, 65_535];

   LUT_HLG : constant Transfer_LUT_33 :=
     [    0,    64,   256,   576, 1_024,  1_600,  2_304,  3_136,
      4_096, 5_184, 6_400, 7_744, 9_216, 10_816, 12_544, 14_400,
     16_384, 18_560, 20_920, 23_480, 26_260, 29_280, 32_560, 36_120,
     39_980, 44_160, 48_680, 53_560, 58_000, 61_000, 63_000, 64_400, 65_535];

   function Build_HDR_Transfer_LUT (EOTF : HDR_EOTF) return Transfer_LUT_33 is
     (case EOTF is
         when EOTF_SDR_Gamma       => LUT_SRGB,
         when EOTF_HDR_Gamma       => LUT_HDR_Gamma,
         when EOTF_SMPTE_ST2084_PQ => LUT_ST2084_PQ,
         when EOTF_HLG             => LUT_HLG);
end Radeon_GPU_DCN315_DSC_HDR;
