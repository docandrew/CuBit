------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK DCN 3.1.5 DMCUB Inbox1 command ring codec, VBIOS/PHY PLL
--  command builders, and HPO HDMI 2.1 FRL5/6 (4x10G / 4x12G) stream & link
--  encoder register synthesizer (RADEON-001.10).
--  Linux reference: dcn_3_1_5_offset.h, dcn_3_1_5_sh_mask.h, dmub_cmd.h,
--  dcn31_hpo_hdmi_link_encoder.h, dcn31_hpo_hdmi_stream_encoder.h.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Monitor_EDID.Catalog;
with Radeon_GPU_DCN315_Regs;

package Radeon_GPU_DCN315_DMCUB with SPARK_Mode, Pure is
   package Cat  renames CuBit.Monitor_EDID.Catalog;
   package Regs renames Radeon_GPU_DCN315_Regs;

   ---------------------------------------------------------------------------
   --  DMCUB & live HDMI pipeline registers (DMU segment 2, relative to DMU_Base_2 = 0x34C0)
   ---------------------------------------------------------------------------
   Reg_DMCUB_REGION4_OFFSET   : constant Unsigned_32 := 16#0196#;
   Reg_DMCUB_REGION4_OFFH     : constant Unsigned_32 := 16#0197#;
   Reg_DMCUB_REGION5_OFFSET   : constant Unsigned_32 := 16#0198#;
   Reg_DMCUB_REGION5_OFFH     : constant Unsigned_32 := 16#0199#;
   Reg_DMCUB_REGION4_TOP_ADDR : constant Unsigned_32 := 16#01A1#;
   Reg_DMCUB_REGION5_TOP_ADDR : constant Unsigned_32 := 16#01A2#;
   Reg_DMCUB_REGION3_CW0_BASE : constant Unsigned_32 := 16#01A5#;
   Reg_DMCUB_REGION3_CW3_BASE : constant Unsigned_32 := 16#01A8#;
   Reg_DMCUB_REGION3_CW4_BASE : constant Unsigned_32 := 16#01A9#;
   Reg_DMCUB_REGION3_CW5_BASE : constant Unsigned_32 := 16#01AA#;
   Reg_DMCUB_REGION3_CW6_BASE : constant Unsigned_32 := 16#01AB#;
   Reg_DMCUB_REGION3_CW0_TOP  : constant Unsigned_32 := 16#01AD#;
   Reg_DMCUB_REGION3_CW3_TOP  : constant Unsigned_32 := 16#01B0#;
   Reg_DMCUB_REGION3_CW4_TOP  : constant Unsigned_32 := 16#01B1#;
   Reg_DMCUB_REGION3_CW5_TOP  : constant Unsigned_32 := 16#01B2#;
   Reg_DMCUB_REGION3_CW6_TOP  : constant Unsigned_32 := 16#01B3#;
   Reg_DMCUB_REGION3_CW3_OFF  : constant Unsigned_32 := 16#01BB#;
   Reg_DMCUB_REGION3_CW3_OFFH : constant Unsigned_32 := 16#01BC#;
   Reg_DMCUB_REGION3_CW4_OFF  : constant Unsigned_32 := 16#01BD#;
   Reg_DMCUB_REGION3_CW4_OFFH : constant Unsigned_32 := 16#01BE#;
   Reg_DMCUB_REGION3_CW5_OFF  : constant Unsigned_32 := 16#01BF#;
   Reg_DMCUB_REGION3_CW5_OFFH : constant Unsigned_32 := 16#01C0#;
   Reg_DMCUB_REGION3_CW6_OFF  : constant Unsigned_32 := 16#01C1#;
   Reg_DMCUB_REGION3_CW6_OFFH : constant Unsigned_32 := 16#01C2#;
   Reg_DMCUB_SEC_CNTL         : constant Unsigned_32 := 16#01CE#;
   Reg_DMCUB_INBOX1_BASE_ADDR : constant Unsigned_32 := 16#01D4#;
   Reg_DMCUB_INBOX1_SIZE      : constant Unsigned_32 := 16#01D5#;
   Reg_DMCUB_INBOX1_WPTR      : constant Unsigned_32 := 16#01D6#;
   Reg_DMCUB_INBOX1_RPTR      : constant Unsigned_32 := 16#01D7#;
   Reg_DMCUB_OUTBOX0_BASE_ADDR : constant Unsigned_32 := 16#01D8#;
   Reg_DMCUB_OUTBOX0_SIZE      : constant Unsigned_32 := 16#01D9#;
   Reg_DMCUB_OUTBOX0_WPTR      : constant Unsigned_32 := 16#01DA#;
   Reg_DMCUB_OUTBOX0_RPTR      : constant Unsigned_32 := 16#01DB#;
   Reg_DMCUB_OUTBOX1_BASE_ADDR : constant Unsigned_32 := 16#01DC#;
   Reg_DMCUB_OUTBOX1_SIZE      : constant Unsigned_32 := 16#01DD#;
   Reg_DMCUB_OUTBOX1_WPTR      : constant Unsigned_32 := 16#01DE#;
   Reg_DMCUB_OUTBOX1_RPTR      : constant Unsigned_32 := 16#01DF#;
   Reg_DMCUB_SCRATCH0         : constant Unsigned_32 := 16#01E3#;
   Reg_DMCUB_SCRATCH7         : constant Unsigned_32 := 16#01EA#;
   Reg_DMCUB_SCRATCH14        : constant Unsigned_32 := 16#01F1#;
   Reg_DMCUB_SCRATCH15        : constant Unsigned_32 := 16#01F2#;
   Reg_DMCUB_CNTL             : constant Unsigned_32 := 16#01F6#;
   Reg_DMCUB_GPINT_DATAIN1    : constant Unsigned_32 := 16#01F8#;
   Reg_DMCUB_CNTL2            : constant Unsigned_32 := 16#0200#;
   Reg_MMHUBBUB_SOFT_RESET    : constant Unsigned_32 := 16#0342#;

   --  DMUB internal window virtual bases (dmub_srv.c).
   DMUB_CW3_Base              : constant Unsigned_32 := 16#6300_0000#;
   DMUB_CW4_Base              : constant Unsigned_32 := 16#6400_0000#;
   DMUB_CW5_Base              : constant Unsigned_32 := 16#6500_0000#;
   DMUB_CW6_Base              : constant Unsigned_32 := 16#6600_0000#;
   DMUB_Region5_Base          : constant Unsigned_32 := 16#A000_0000#;
   DMUB_RB_Size               : constant Unsigned_32 := 8_192;
   DMUB_Mailbox_Size          : constant Unsigned_32 := 16_384;
   DMUB_Trace_Size            : constant Unsigned_32 := 16#0001_0040#; -- >= 0x10010 meta
   DMUB_FW_State_Size         : constant Unsigned_32 := 16#0000_C840#; -- exact meta fw_reg
   DMUB_Trace_Entry_Offset    : constant Unsigned_32 := 16;
   DMUB_Region_Enable_Bit     : constant Unsigned_32 := 16#8000_0000#;
   DMUB_GPINT_Stop_FW_Cmd     : constant Unsigned_32 := 16#8002_0000#; -- status=1, code=2
   DMUB_GPINT_Stop_FW_Resp    : constant Unsigned_32 := 16#DEAD_DEAD#;

   --  Live DIO / DIG / HDMI / OTG clock registers (DMU seg 2, dcn_3_1_5_offset.h).
   Reg_OTG0_CLOCK_CONTROL         : constant Unsigned_32 := 16#1B86#;
   Reg_DIO_LINKA_CNTL             : constant Unsigned_32 := 16#1F04#; -- stride 1 for A..D
   Reg_DIG0_FE_CNTL               : constant Unsigned_32 := 16#208B#; -- stride 0x100 for DIG0..3
   Reg_DIG0_DIG_CLOCK_PATTERN     : constant Unsigned_32 := 16#208E#; -- stride 0x100 for DIG0..3
   Reg_DIG0_HDMI_CONTROL          : constant Unsigned_32 := 16#2093#; -- stride 0x100 for DIG0..3
   Reg_DIG0_HDMI_VBI_PACKET_CNTL  : constant Unsigned_32 := 16#2097#; -- stride 0x100 for DIG0..3
   Reg_DIG0_HDMI_GC               : constant Unsigned_32 := 16#209D#; -- stride 0x100 for DIG0..3
   Reg_DIG0_BE_CNTL               : constant Unsigned_32 := 16#20B0#; -- stride 0x100 for DIG0..3
   Reg_DIG0_BE_EN_CNTL            : constant Unsigned_32 := 16#20B1#; -- stride 0x100 for DIG0..3

   --  DCCG / DENTIST registers in DMU segment 1 (BASE_IDX = 1, dcn_3_1_5_offset.h).
   Reg_PHYPLLA_PIXCLK_RESYNC_CNTL : constant Unsigned_32 := 16#0040#;
   Reg_DCCG_GATE_DISABLE_CNTL4    : constant Unsigned_32 := 16#0049#;
   Reg_DENTIST_DISPCLK_CNTL       : constant Unsigned_32 := 16#0064#;
   Reg_DCCG_GATE_DISABLE_CNTL2    : constant Unsigned_32 := 16#007C#;
   Reg_OTG0_PIXEL_RATE_CNTL       : constant Unsigned_32 := 16#0080#;
   Reg_DPPCLK0_DTO_PARAM          : constant Unsigned_32 := 16#0099#;
   Reg_DPPCLK1_DTO_PARAM          : constant Unsigned_32 := 16#009A#;
   Reg_DPPCLK_DTO_CTRL            : constant Unsigned_32 := 16#00B6#;

   --  DCCG HDMI FRL / DTBCLK registers in DMU segment 2 (BASE_IDX = 2, dcn_3_1_5_offset.h).
   Reg_DTBCLK_DTO0_PHASE          : constant Unsigned_32 := 16#0018#;
   Reg_DTBCLK_DTO0_MODULO         : constant Unsigned_32 := 16#001F#;
   Reg_HDMICHARCLK0_CLOCK_CNTL    : constant Unsigned_32 := 16#004A#;
   Reg_PHYASYMCLK_CLOCK_CNTL      : constant Unsigned_32 := 16#0052#;
   Reg_HDMISTREAMCLK_CNTL         : constant Unsigned_32 := 16#0059#;
   Reg_DCCG_GATE_DISABLE_CNTL3    : constant Unsigned_32 := 16#005A#;
   Reg_HDMISTREAMCLK0_DTO_PARAM   : constant Unsigned_32 := 16#005B#;

   --  DIO_LINKA_CNTL & DCCG HDMI FRL bitfields (dcn_3_1_5_sh_mask.h, link_encoder.h).
   DIO_Link_Enc_Type_Mask         : constant Unsigned_32 := 16#0000_0003#;
   DIO_Link_Enc_Type_DIG          : constant Unsigned_32 := 16#0000_0000#;
   DIO_Link_Enc_Type_HDMI_FRL     : constant Unsigned_32 := 16#0000_0001#;
   DIO_Link_HPO_HDMI_Sel_Mask     : constant Unsigned_32 := 16#0000_0070#;
   DCCG4_HDMICHARCLK0_Root_Dis    : constant Unsigned_32 := 16#0002_0000#;
   DCCG2_HDMICHARCLK0_Gate_Dis    : constant Unsigned_32 := 16#0000_0100#;
   DCCG3_HDMISTREAMCLK0_Gate_Dis  : constant Unsigned_32 := 16#0000_0001#;
   HDMICHARCLK0_En_Bit            : constant Unsigned_32 := 16#0000_0001#;
   HDMICHARCLK0_Src_Sel_Mask      : constant Unsigned_32 := 16#0000_0070#;
   PHYASYMCLK_Force_En_Bit        : constant Unsigned_32 := 16#0000_0001#;
   PHYASYMCLK_Force_Src_Mask      : constant Unsigned_32 := 16#0000_0030#;
   PHYASYMCLK_Src_PHYD18CLK       : constant Unsigned_32 := 16#0000_0010#; -- 1 = 18-bit FRL
   HDMISTREAMCLK0_Src_DTBCLK0     : constant Unsigned_32 := 16#0000_0001#;
   HDMISTREAMCLK0_DTO_Bypass_Bit  : constant Unsigned_32 := 16#0001_0000#;
   OTG0_DTBCLK_DTO_En_Bit         : constant Unsigned_32 := 16#0000_0008#;
   OTG0_DTBCLK_DTO_Stat_Bit       : constant Unsigned_32 := 16#0000_0040#;
   OTG0_DTBCLK_DTO_Div_Mask       : constant Unsigned_32 := 16#F000_0000#;
   DPPCLK0_DTO_En_Bit             : constant Unsigned_32 := 16#0000_0001#;
   DPPCLK1_DTO_En_Bit             : constant Unsigned_32 := 16#0000_0010#;

   --  DMCUB_CNTL / CNTL2 / MMHUBBUB / DIG0 / DCCG bitfields (dcn_3_1_5_sh_mask.h).
   DMCUB_CNTL_Enable_Bit      : constant Unsigned_32 := 16#0001_0000#;
   DMCUB_CNTL_Traceport_Bit   : constant Unsigned_32 := 16#0008_0000#;
   DMCUB_CNTL_PWait_Bit       : constant Unsigned_32 := 16#0010_0000#;
   DMCUB_CNTL2_Soft_Reset_Bit : constant Unsigned_32 := 16#0000_0001#;
   MMHUBBUB_DMUIF_Reset_Bit   : constant Unsigned_32 := 16#0000_0100#;
   DIG_FE_Source_Sel_Mask     : constant Unsigned_32 := 16#0000_0007#;
   DIG_FE_Start_Bit           : constant Unsigned_32 := 16#0000_0400#;
   DIG_FE_Symclk_On_Bit       : constant Unsigned_32 := 16#0100_0000#;
   DIG_Clock_Pattern_TMDS     : constant Unsigned_32 := 16#0000_001F#;
   DIG_BE_FE_Sel_Mask         : constant Unsigned_32 := 16#0000_7F00#;
   DIG_BE_FE_Sel_DIG0         : constant Unsigned_32 := 16#0000_0100#;
   DIG_BE_Mode_Mask           : constant Unsigned_32 := 16#0007_0000#;
   DIG_BE_Mode_HDMI           : constant Unsigned_32 := 16#0003_0000#;
   DIG_BE_Enable_Bit          : constant Unsigned_32 := 16#0000_0001#;
   DIG_BE_Symclk_On_Bit       : constant Unsigned_32 := 16#0000_0100#;
   OTG0_Pipe_DTO_Src_Sel_Mask : constant Unsigned_32 := 16#0000_1000#;
   PHYPLLA_Deep_Color_Clear   : constant Unsigned_32 := 16#0000_0230#; -- DEEP_COLOR_CNTL | DOUBLE_RATE
   HDMI_Ctrl_Keepout_Bit      : constant Unsigned_32 := 16#0000_0001#;
   HDMI_Ctrl_Scramble_Bit     : constant Unsigned_32 := 16#0000_0002#;
   HDMI_Ctrl_Clock_Rate_Bit   : constant Unsigned_32 := 16#0000_0004#;
   HDMI_Ctrl_No_Extra_Null    : constant Unsigned_32 := 16#0000_0008#;
   HDMI_Ctrl_Pkt_Gen_V1_Bit   : constant Unsigned_32 := 16#0000_0010#;
   HDMI_Ctrl_Deep_Color_Mask  : constant Unsigned_32 := 16#3100_0000#;
   HDMI_VBI_GC_Null_Mask      : constant Unsigned_32 := 16#0000_0031#; -- GC_CONT | GC_SEND | NULL_SEND
   HDMI_VBI_ACP_Send_Bit      : constant Unsigned_32 := 16#0000_1000#;
   HDMI_GC_AVMute_Bit         : constant Unsigned_32 := 16#0000_0001#;

   --  Linux enc3_stream_encoder_hdmi_set_stream_attribute (dcn30_dio_stream_encoder.c).
   function Encode_HDMI_Control
     (Current_Reg : Unsigned_32;
      High_Rate   : Boolean) return Unsigned_32 is
     (if High_Rate then
        ((Current_Reg and not HDMI_Ctrl_Deep_Color_Mask)
         or HDMI_Ctrl_Keepout_Bit or HDMI_Ctrl_No_Extra_Null or HDMI_Ctrl_Pkt_Gen_V1_Bit
         or HDMI_Ctrl_Scramble_Bit or HDMI_Ctrl_Clock_Rate_Bit)
      else
        (((Current_Reg and not HDMI_Ctrl_Deep_Color_Mask)
          and not (HDMI_Ctrl_Scramble_Bit or HDMI_Ctrl_Clock_Rate_Bit))
         or HDMI_Ctrl_Keepout_Bit or HDMI_Ctrl_No_Extra_Null or HDMI_Ctrl_Pkt_Gen_V1_Bit));

   --  DMCUB_SCRATCH0 boot status bits (dmub_cmd.h: enum dmub_fw_boot_status_bit).
   DMUB_Boot_DAL_Firmware_Bit : constant Unsigned_32 := 16#0000_0001#;
   DMUB_Boot_Mailbox_Rdy_Bit  : constant Unsigned_32 := 16#0000_0002#;
   DMUB_Boot_Opt_Init_Bit     : constant Unsigned_32 := 16#0000_0004#;
   DMUB_Boot_HW_Power_Bit     : constant Unsigned_32 := 16#0000_0080#;

   type DMCUB_Boot_Status is record
      Enabled        : Boolean := False;
      DAL_Firmware   : Boolean := False;
      Mailbox_Ready  : Boolean := False;
      Optimized_Init : Boolean := False;
      HW_Power_Init  : Boolean := False;
   end record;

   function Decode_Boot_Status
     (CNTL_Reg     : Unsigned_32;
      Scratch0_Reg : Unsigned_32) return DMCUB_Boot_Status is
     ((Enabled        => (CNTL_Reg and DMCUB_CNTL_Enable_Bit) /= 0,
       DAL_Firmware   => (Scratch0_Reg and DMUB_Boot_DAL_Firmware_Bit) /= 0,
       Mailbox_Ready  => (Scratch0_Reg and DMUB_Boot_Mailbox_Rdy_Bit) /= 0,
       Optimized_Init => (Scratch0_Reg and DMUB_Boot_Opt_Init_Bit) /= 0,
       HW_Power_Init  => (Scratch0_Reg and DMUB_Boot_HW_Power_Bit) /= 0));

   function Inbox_Usable (St : DMCUB_Boot_Status) return Boolean is
     (St.Enabled and then St.DAL_Firmware and then St.Mailbox_Ready);

   ---------------------------------------------------------------------------
   --  DMCUB Inbox1 Ring Buffer (64-byte commands, 64-byte aligned pointers)
   ---------------------------------------------------------------------------
   DMUB_Cmd_Bytes   : constant := 64;
   DMUB_Cmd_Dwords  : constant := 16;
   DMUB_Max_Payload : constant := 60; -- 64 - 4-byte header

   type DMUB_Cmd_Words is array (0 .. DMUB_Cmd_Dwords - 1) of Unsigned_32;

   --  DMUB command types & VBIOS subtypes (dmub_cmd.h).
   DMUB_CMD_VBIOS                     : constant Unsigned_8 := 128;
   DMUB_VBIOS_DIGX_ENCODER_CONTROL    : constant Unsigned_8 := 0;
   DMUB_VBIOS_DIG1_TRANSMITTER_CNTL   : constant Unsigned_8 := 1;
   DMUB_VBIOS_SET_PIXEL_CLOCK         : constant Unsigned_8 := 2;
   DMUB_VBIOS_ENABLE_DISP_PWR_GATING  : constant Unsigned_8 := 3;

   --  ATOM / DMUB DIG transmitter & encoder actions (atomfirmware.h).
   ATOM_TX_Action_Disable        : constant Unsigned_8 := 0;
   ATOM_TX_Action_Enable         : constant Unsigned_8 := 1;
   ATOM_TX_Action_Init           : constant Unsigned_8 := 7;
   ATOM_TX_Action_Disable_Output : constant Unsigned_8 := 8;
   ATOM_TX_Action_Enable_Output  : constant Unsigned_8 := 9;
   ATOM_TX_Action_Setup          : constant Unsigned_8 := 10;
   ATOM_TX_Action_Setup_VSEMPH   : constant Unsigned_8 := 11;

   ATOM_Enc_Action_Disable       : constant Unsigned_8 := 0;
   ATOM_Enc_Action_Enable        : constant Unsigned_8 := 1;
   ATOM_Enc_Action_Stream_Setup  : constant Unsigned_8 := 16#0F#;

   --  ATOM PLL / encoder / connector / color-depth IDs (atomfirmware.h / ObjectID.h).
   ATOM_ComboPHY_PLL0            : constant Unsigned_8 := 20;
   ATOM_Enc_Obj_UNIPHY           : constant Unsigned_8 := 16#1E#;
   ATOM_Conn_Obj_HDMI_Type_A     : constant Unsigned_8 := 16#0C#;
   ATOM_Panel_8BPC               : constant Unsigned_8 := 2;

   --  ATOM encoder modes (command_table_helper2_dce112.c: SIGNAL_TYPE_HDMI_FRL => 4).
   ATOM_Mode_HDMI_TMDS : constant Unsigned_8 := 3;
   ATOM_Mode_HDMI_FRL  : constant Unsigned_8 := 4;

   function Encode_DMUB_Header
     (Cmd_Type      : Unsigned_8;
      Sub_Type      : Unsigned_8;
      Payload_Bytes : Natural;
      Ret_Status    : Boolean := False;
      Multi_Pending : Boolean := False) return Unsigned_32
     with Pre => Payload_Bytes <= DMUB_Max_Payload;

   --  Build 64-byte DMUB_CMD__VBIOS_SET_PIXEL_CLOCK command
   --  (exact struct set_pixel_clock_parameter_v1_7 layout, atomfirmware.h).
   function Build_Set_Pixel_Clock_Cmd
     (PixClk_10kHz : Unsigned_32;
      Transmitter  : Unsigned_8;
      Encoder_Mode : Unsigned_8;
      Pipe_ID      : Regs.Pipe_Index;
      Deep_Color   : Unsigned_8 := 0) return DMUB_Cmd_Words
     with Pre => PixClk_10kHz > 0 and then PixClk_10kHz <= 16#00FF_FFFF#;

   --  Build 64-byte DMUB_CMD__VBIOS_DIGX_ENCODER_CONTROL command
   --  (exact struct dig_encoder_stream_setup_parameters_v1_5 layout, atomfirmware.h).
   function Build_DIG_Encoder_Cmd
     (Action       : Unsigned_8;
      PixClk_10kHz : Unsigned_32;
      Encoder_Mode : Unsigned_8;
      Lane_Count   : Natural;
      Link_Gbps    : Natural) return DMUB_Cmd_Words
     with Pre => PixClk_10kHz <= 16#00FF_FFFF#
                 and then Lane_Count <= 4
                 and then Link_Gbps <= 12;

   --  18-bit FRL character clock in kHz (dcn30_hpo_frl_link_encoder.c:148-166).
   function FRL_Char_Clock_kHz (Rate : Cat.FRL_Rate) return Unsigned_32 is
     (case Rate is
         when 0      => 0,
         when 1      => 166_667, -- 3 Gbps / 18
         when 2 | 3  => 333_333, -- 6 Gbps / 18
         when 4      => 444_444, -- 8 Gbps / 18
         when 5      => 555_555, -- 10 Gbps / 18
         when 6      => 666_667); -- 12 Gbps / 18

   --  Build 64-byte DMUB_CMD__VBIOS_DIG1_TRANSMITTER_CONTROL command
   --  (exact struct dmub_dig_transmitter_control_data_v1_7 layout, dmub_cmd.h).
   --  For TMDS (FRL_Mode = False), SymClk_10kHz carries TMDS symbol clock in 10 kHz;
   --  for FRL (FRL_Mode = True), SymClk_10kHz (or FRL char clock / 10 from Link_Gbps)
   --  matches Linux dcn30_hpo_frl_link_encoder.c + command_table2.c:369.
   --  For ATOM_TX_Action_Setup_VSEMPH, TxFFE_Level is encoded in mode_laneset.txffe.
   function Build_DIG_Transmitter_Cmd
     (Action       : Unsigned_8;
      Transmitter  : Unsigned_8;
      Lane_Count   : Natural;
      Link_Gbps    : Natural;
      FRL_Mode     : Boolean;
      SymClk_10kHz : Unsigned_32 := 0;
      HPD_Sel      : Unsigned_8  := 1;
      DIG_FE_Mask  : Unsigned_8  := 0;
      HPO_Instance : Unsigned_8  := 0;
      TxFFE_Level  : Unsigned_8  := 0) return DMUB_Cmd_Words
     with Pre => Lane_Count <= 4 and then Link_Gbps <= 12;

   --  Pure-SPARK DMCUB Inbox1 ring tracker (byte-offset RPTR/WPTR per hardware).
   type Inbox1_Ring is record
      Initialized : Boolean     := False;
      Base_MC     : Unsigned_64 := 0;
      Size_Bytes  : Unsigned_32 := 0;
      WPTR_Bytes  : Unsigned_32 := 0;
      RPTR_Bytes  : Unsigned_32 := 0;
      Submitted   : Unsigned_64 := 0;
   end record;

   function Valid_Ring_Geometry (R : Inbox1_Ring) return Boolean is
     (R.Initialized
      and then R.Size_Bytes >= Unsigned_32 (DMUB_Cmd_Bytes * 2)
      and then R.Size_Bytes <= 65_536
      and then R.Size_Bytes mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
      and then R.WPTR_Bytes < R.Size_Bytes
      and then R.RPTR_Bytes < R.Size_Bytes
      and then R.WPTR_Bytes mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
      and then R.RPTR_Bytes mod Unsigned_32 (DMUB_Cmd_Bytes) = 0);

   function Next_Byte_Ptr (Ptr, Size_Bytes : Unsigned_32) return Unsigned_32 is
     (if Ptr + Unsigned_32 (DMUB_Cmd_Bytes) >= Size_Bytes
      then 0
      else Ptr + Unsigned_32 (DMUB_Cmd_Bytes))
     with Pre  => Size_Bytes >= Unsigned_32 (DMUB_Cmd_Bytes * 2)
                  and then Size_Bytes <= 65_536
                  and then Size_Bytes mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
                  and then Ptr < Size_Bytes
                  and then Ptr mod Unsigned_32 (DMUB_Cmd_Bytes) = 0,
          Post => Next_Byte_Ptr'Result < Size_Bytes
                  and then Next_Byte_Ptr'Result mod Unsigned_32 (DMUB_Cmd_Bytes) = 0;

   function Ring_Has_Space (R : Inbox1_Ring) return Boolean is
     (Valid_Ring_Geometry (R)
      and then Next_Byte_Ptr (R.WPTR_Bytes, R.Size_Bytes) /= R.RPTR_Bytes);

   procedure Init_Inbox1
     (R          : out Inbox1_Ring;
      Base_MC    : Unsigned_64;
      Size_Bytes : Unsigned_32;
      Init_RPTR  : Unsigned_32;
      Init_WPTR  : Unsigned_32)
     with Pre  => Size_Bytes >= Unsigned_32 (DMUB_Cmd_Bytes * 2)
                  and then Size_Bytes <= 65_536
                  and then Size_Bytes mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
                  and then Init_RPTR < Size_Bytes
                  and then Init_WPTR < Size_Bytes
                  and then Init_RPTR mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
                  and then Init_WPTR mod Unsigned_32 (DMUB_Cmd_Bytes) = 0,
          Post => Valid_Ring_Geometry (R);

   procedure Enqueue_Inbox1
     (R          : in out Inbox1_Ring;
      Write_Off  : out Unsigned_32;
      New_WPTR   : out Unsigned_32)
     with Pre  => Ring_Has_Space (R),
          Post => Valid_Ring_Geometry (R)
                  and then Write_Off < R.Size_Bytes
                  and then Write_Off mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
                  and then New_WPTR = R.WPTR_Bytes;

   procedure Sync_Inbox1_RPTR
     (R        : in out Inbox1_Ring;
      HW_RPTR  : Unsigned_32;
      Valid_HW : out Boolean)
     with Pre  => Valid_Ring_Geometry (R),
          Post => Valid_Ring_Geometry (R);

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 HPO HDMI 2.1 FRL Stream, Tri-Byte, VPG5 & Link Encoder (DMU seg 3)
   ---------------------------------------------------------------------------
   --  Exact dword offsets from dcn_3_1_5_offset.h (BASE_IDX = 3):
   Reg_HDMI_STREAM_ENC_CLK_CNTL   : constant Unsigned_32 := 16#08D3#;
   Reg_HDMI_STREAM_ENC_MUX_CNTL   : constant Unsigned_32 := 16#08D5#;
   Reg_HDMI_STREAM_ENC_FIFO_CTRL0 : constant Unsigned_32 := 16#08D6#;
   Reg_HDMI_STREAM_ENC_FIFO_CTRL1 : constant Unsigned_32 := 16#08D7#;
   Reg_HDMI_STREAM_ENC_FIFO_CTRL2 : constant Unsigned_32 := 16#08D8#;
   Reg_HDMI_TB_ENC_CONTROL        : constant Unsigned_32 := 16#08DF#;
   Reg_HDMI_TB_ENC_PIXEL_FORMAT   : constant Unsigned_32 := 16#08E0#;
   Reg_HDMI_TB_ENC_PACKET_CONTROL : constant Unsigned_32 := 16#08E1#;
   Reg_HDMI_TB_ENC_VBI_PKT_CTRL1  : constant Unsigned_32 := 16#08E3#;
   Reg_HDMI_TB_ENC_GC_CONTROL     : constant Unsigned_32 := 16#08E5#;
   Reg_HDMI_TB_ENC_GEN_PKT_CTRL0  : constant Unsigned_32 := 16#08E6#;
   Reg_HDMI_TB_ENC_GEN_PKT01_LINE : constant Unsigned_32 := 16#08E9#;
   Reg_HDMI_TB_ENC_GEN_PKT23_LINE : constant Unsigned_32 := 16#08EA#;
   Reg_HDMI_TB_ENC_DB_CONTROL     : constant Unsigned_32 := 16#08F1#;
   Reg_HDMI_TB_ENC_MEM_CTRL       : constant Unsigned_32 := 16#08FE#;
   Reg_HDMI_TB_ENC_H_ACTIVE_BLANK : constant Unsigned_32 := 16#0900#;
   Reg_HDMI_TB_ENC_HC_ACTIVE_BLNK : constant Unsigned_32 := 16#0901#;
   Reg_HDMI_TB_ENC_CRC_CNTL       : constant Unsigned_32 := 16#0903#;
   Reg_HDMI_TB_ENC_CRC_RESULT_0   : constant Unsigned_32 := 16#0904#;
   Reg_HDMI_TB_ENC_MODE           : constant Unsigned_32 := 16#0908#;
   Reg_HDMI_TB_ENC_INPUT_FIFO_ST  : constant Unsigned_32 := 16#0909#;
   Reg_HDMI_TB_ENC_CRC_RESULT_1   : constant Unsigned_32 := 16#090A#;
   Reg_VPG5_GENERIC_ACCESS_CTRL   : constant Unsigned_32 := 16#0931#;
   Reg_VPG5_GENERIC_PACKET_DATA   : constant Unsigned_32 := 16#0932#;
   Reg_VPG5_GSP_IMM_UPDATE_CTRL   : constant Unsigned_32 := 16#0934#;
   Reg_VPG5_GENERIC_STATUS        : constant Unsigned_32 := 16#0935#;
   Reg_VPG5_MEM_PWR               : constant Unsigned_32 := 16#0936#;
   Reg_HDMI_LINK_ENC_CONTROL      : constant Unsigned_32 := 16#095B#;
   Reg_HDMI_LINK_ENC_CLK_CTRL     : constant Unsigned_32 := 16#095C#;
   Reg_HDMI_FRL_ENC_CONFIG        : constant Unsigned_32 := 16#0965#;
   Reg_HDMI_FRL_ENC_CONFIG2       : constant Unsigned_32 := 16#0966#;
   Reg_HDMI_FRL_ENC_METER_STATUS  : constant Unsigned_32 := 16#0967#;
   Reg_HDMI_FRL_ENC_MEM_CTRL      : constant Unsigned_32 := 16#0968#;
   Reg_HPO_TOP_CLOCK_CONTROL      : constant Unsigned_32 := 16#0E43#;
   Reg_HPO_TOP_HW_CONTROL         : constant Unsigned_32 := 16#0E4A#;

   --  HPO_TOP / Stream / TB / Link encoder bitfields (dcn_3_1_5_sh_mask.h):
   HPO_Clock_HDMI_Ungate_Mask     : constant Unsigned_32 := 16#0000_3300#;
   HPO_IO_Enable_Bit              : constant Unsigned_32 := 16#0000_0001#;
   HDMI_Stream_Enc_Clk_En_Bit     : constant Unsigned_32 := 16#0000_0001#;
   HDMI_FIFO_Enable_Bit           : constant Unsigned_32 := 16#0000_0001#;
   HDMI_FIFO_Reset_Bit            : constant Unsigned_32 := 16#0000_0010#;
   HDMI_FIFO_Reset_Done_Bit       : constant Unsigned_32 := 16#0010_0000#;
   HDMI_FIFO_ODM_Shift            : constant := 12; -- 0=1seg, 1=2seg, 3=4seg
   HDMI_FIFO_DB_Disable_Bit       : constant Unsigned_32 := 16#0000_1000#;
   HDMI_TB_Enc_En_Bit             : constant Unsigned_32 := 16#0000_0001#;
   HDMI_TB_Reset_Bit              : constant Unsigned_32 := 16#0000_0010#;
   HDMI_TB_Reset_Done_Bit         : constant Unsigned_32 := 16#0000_0100#;
   HDMI_TB_DB_Disable_Bit         : constant Unsigned_32 := 16#0000_1000#;
   HDMI_TB_Mem_Pwr_Dis_Bit        : constant Unsigned_32 := 16#0000_0001#;
   HDMI_TB_Mem_Pwr_Force_Mask     : constant Unsigned_32 := 16#0000_0006#;
   HDMI_TB_Mem_Pwr_State_Mask     : constant Unsigned_32 := 16#0000_0030#;
   --  HDMI_TB_ENC_PACKET_CONTROL / HDMI_TB_ENC_MODE / HDMI_FRL_ENC_CONFIG2 bitfields
   --  (dcn_3_1_5_sh_mask.h, dcn30_hpo_frl_stream_encoder.c:271-276, dcn30_hpo_frl_link_encoder.c:255).
   HDMI_TB_Max_Pkts_Per_Line_Mask : constant Unsigned_32 := 16#0000_001F#;
   HDMI_TB_Max_Islands_Mask       : constant Unsigned_32 := 16#0000_0300#;
   HDMI_TB_Max_Islands_One        : constant Unsigned_32 := 16#0000_0100#;
   HDMI_TB_Pkt_Ctrl_Default       : constant Unsigned_32 := 16#0000_0101#;
   HDMI_TB_Borrow_Mode_Mask       : constant Unsigned_32 := 16#0000_0003#;
   HDMI_FRL_RC_Compress_Dis_Bit   : constant Unsigned_32 := 16#0200_0000#;
   HDMI_TB_VBI_GC_Send_Cont_Mask  : constant Unsigned_32 := 16#0000_0003#; -- GC_SEND | GC_CONT
   VPG_Generic_Conflict_Clr_Bit   : constant Unsigned_32 := 16#0000_0010#;
   VPG_Mem_Pwr_State_Bit          : constant Unsigned_32 := 16#0000_0100#;
   HDMI_Link_Enc_Enable_Bit       : constant Unsigned_32 := 16#0000_0001#;
   HDMI_Link_Enc_Reset_Bit        : constant Unsigned_32 := 16#0000_0010#;
   HDMI_Link_Enc_Clk_En_Bit       : constant Unsigned_32 := 16#0000_0001#;
   HDMI_FRL_Mem_Pwr_Dis_Bit       : constant Unsigned_32 := 16#0000_0001#;
   HDMI_FRL_Mem_Pwr_Force_Mask    : constant Unsigned_32 := 16#0000_0006#;
   HDMI_FRL_Mem_Pwr_State_Mask    : constant Unsigned_32 := 16#0000_0030#;

   --  Hardware LTP code stored in HDMI_FRL_ENC_CONFIG (0..7 = HDMI LTP1..LTP8 = req - 1).
   subtype FRL_LTP_Code is Natural range 0 .. 7;

   --  Encode regHDMI_FRL_ENC_CONFIG (0x0965, DMU seg 3):
   --  bit 0 = 4-lane mode (1 for FRL3..6, 0 for 3-lane FRL1..2),
   --  bit 1 = training enable, bit 2 = scrambler disable (0 = scrambler on),
   --  bits [31:16] = per-lane LTP pattern codes (0..7 = LTP1..LTP8, 4 bits x 4 lanes).
   function Encode_HDMI_FRL_Enc_Config
     (Four_Lanes   : Boolean;
      Training_En  : Boolean;
      LTP0         : FRL_LTP_Code := 0;
      LTP1         : FRL_LTP_Code := 0;
      LTP2         : FRL_LTP_Code := 0;
      LTP3         : FRL_LTP_Code := 0) return Unsigned_32;

   --  Pure-SPARK HDMI 2.1 FRL Tri-Byte borrow-mode calculation (uncompressed 8bpc RGB,
   --  integer equivalent of Linux dml1_frl_cap_chk_uncompressed):
   --  returns 0 (FRL_BORROW_MODE_NONE) when active time >= active min, else 1 (FROM_BLANK).
   function Compute_FRL_Borrow_Mode
     (PixClk_kHz : Unsigned_32;
      Rate       : Cat.FRL_Rate) return Unsigned_32
     with Pre  => PixClk_kHz > 0 and then PixClk_kHz <= 4_000_000 and then Rate in 1 .. 6,
          Post => Compute_FRL_Borrow_Mode'Result in 0 .. 1;

   type HPO_FRL_Link_Plan is record
      Valid               : Boolean        := False;
      FRL_Rate            : Cat.FRL_Rate   := 0;
      Four_Lanes          : Boolean        := False;
      Lane_Gbps           : Natural range 0 .. 12 := 0;
      Char_Clock_kHz      : Unsigned_32    := 0; -- 18-bit FRL character clock
      HPO_Top_Clock_Reg   : Unsigned_32    := 0;
      HPO_Top_HW_Reg      : Unsigned_32    := 0;
      Stream_Mux_Reg      : Unsigned_32    := 0;
      Link_Enc_Control    : Unsigned_32    := 0;
      FRL_Train_Config    : Unsigned_32    := 0;
      FRL_Active_Config   : Unsigned_32    := 0;
   end record;

   --  Synthesize the complete DCN 3.1.5 HPO HDMI 2.1 FRL register programming
   --  plan for a target FRL rate (1..6) and OTG pipe (0..3).
   function Build_HPO_FRL_Plan
     (Rate : Cat.FRL_Rate;
      Pipe : Regs.Pipe_Index) return HPO_FRL_Link_Plan
     with Post => (if Rate in 1 .. 6 then
                     Build_HPO_FRL_Plan'Result.Valid
                     and then Build_HPO_FRL_Plan'Result.FRL_Rate = Rate
                     and then Build_HPO_FRL_Plan'Result.Char_Clock_kHz > 0
                   else
                     not Build_HPO_FRL_Plan'Result.Valid);
end Radeon_GPU_DCN315_DMCUB;
