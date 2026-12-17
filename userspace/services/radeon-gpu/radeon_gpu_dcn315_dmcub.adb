------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of DCN 3.1.5 DMCUB Inbox1 ring management,
--  DMUB VBIOS/PHY commands, and HPO HDMI 2.1 FRL5/6 register synthesis.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_DCN315_DMCUB with SPARK_Mode is
   function Encode_DMUB_Header
     (Cmd_Type      : Unsigned_8;
      Sub_Type      : Unsigned_8;
      Payload_Bytes : Natural;
      Ret_Status    : Boolean := False;
      Multi_Pending : Boolean := False) return Unsigned_32
   is
      Flags : Unsigned_32 := 0;
   begin
      if Ret_Status then
         Flags := Flags or 16#01#;
      end if;
      if Multi_Pending then
         Flags := Flags or 16#02#;
      end if;
      return Unsigned_32 (Cmd_Type)
        or Shift_Left (Unsigned_32 (Sub_Type), 8)
        or Shift_Left (Flags, 16)
        or Shift_Left (Unsigned_32 (Payload_Bytes) and 16#3F#, 24);
   end Encode_DMUB_Header;

   function Build_Set_Pixel_Clock_Cmd
     (PixClk_10kHz : Unsigned_32;
      Transmitter  : Unsigned_8;
      Encoder_Mode : Unsigned_8;
      Pipe_ID      : Regs.Pipe_Index;
      Deep_Color   : Unsigned_8 := 0) return DMUB_Cmd_Words
   is
      W       : DMUB_Cmd_Words := [others => 0];
      PLL_ID  : constant Unsigned_8 :=
        (if Transmitter <= 5 then ATOM_ComboPHY_PLL0 + Transmitter else ATOM_ComboPHY_PLL0);
      --  set_pixel_clock_parameter_v1_7.pixclk_100hz is in 100 Hz units (10kHz * 100).
      Clk_100 : constant Unsigned_32 :=
        (if PixClk_10kHz <= Unsigned_32'Last / 100 then PixClk_10kHz * 100 else Unsigned_32'Last);
   begin
      --  dmub_rb_cmd_set_pixel_clock (payload = 16 bytes: set_pixel_clock_parameter_v1_7)
      W (0) := Encode_DMUB_Header (DMUB_CMD_VBIOS, DMUB_VBIOS_SET_PIXEL_CLOCK, 16);
      W (1) := Clk_100;
      --  pll_id | encoderobjid<<8 | encoder_mode<<16 | miscinfo<<24 (XTALIN ref=0)
      W (2) := Unsigned_32 (PLL_ID)
        or Shift_Left (Unsigned_32 (ATOM_Enc_Obj_UNIPHY), 8)
        or Shift_Left (Unsigned_32 (Encoder_Mode), 16);
      --  crtc_id | deep_color_ratio<<8 | reserved1[2]
      W (3) := Unsigned_32 (Pipe_ID)
        or Shift_Left (Unsigned_32 (Deep_Color), 8);
      return W;
   end Build_Set_Pixel_Clock_Cmd;

   function Build_DIG_Encoder_Cmd
     (Action       : Unsigned_8;
      PixClk_10kHz : Unsigned_32;
      Encoder_Mode : Unsigned_8;
      Lane_Count   : Natural;
      Link_Gbps    : Natural) return DMUB_Cmd_Words
   is
      W : DMUB_Cmd_Words := [others => 0];
      pragma Unreferenced (Link_Gbps);
   begin
      --  dmub_rb_cmd_digx_encoder_control (payload = 12 bytes: dig_encoder_stream_setup_parameters_v1_5)
      W (0) := Encode_DMUB_Header (DMUB_CMD_VBIOS, DMUB_VBIOS_DIGX_ENCODER_CONTROL, 12);
      --  digid(0) | action<<8 | digmode<<16 | lanenum<<24
      W (1) := Shift_Left (Unsigned_32 (Action), 8)
        or Shift_Left (Unsigned_32 (Encoder_Mode), 16)
        or Shift_Left (Unsigned_32 (Lane_Count), 24);
      W (2) := PixClk_10kHz;
      W (3) := Unsigned_32 (ATOM_Panel_8BPC);
      return W;
   end Build_DIG_Encoder_Cmd;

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
   is
      W         : DMUB_Cmd_Words := [others => 0];
      Mode_Byte : constant Unsigned_8 :=
        (if Action = ATOM_TX_Action_Setup_VSEMPH then
           TxFFE_Level
         elsif FRL_Mode then
           ATOM_Mode_HDMI_FRL
         else
           ATOM_Mode_HDMI_TMDS);
      FRL_Char_kHz : constant Unsigned_32 :=
        (case Link_Gbps is
            when 3      => 166_667,
            when 6      => 333_333,
            when 8      => 444_444,
            when 10     => 555_555,
            when 12     => 666_667,
            when others => (Unsigned_32 (Link_Gbps) * 1_000_000) / 18);
      Sym_Word  : constant Unsigned_32 :=
        (if SymClk_10kHz > 0 then
           SymClk_10kHz
         elsif FRL_Mode then
           --  Linux dcn30_hpo_frl_link_encoder.c + command_table2.c:369:
           --  symclk_10khz = char_clock_khz / 10 (55_555 for FRL5, 66_666 for FRL6).
           FRL_Char_kHz / 10
         else
           Unsigned_32 (Link_Gbps) * 100_000);
   begin
      --  dmub_rb_cmd_dig1_transmitter_control (dmub_dig_transmitter_control_data_v1_7, 60B payload)
      W (0) := Encode_DMUB_Header (DMUB_CMD_VBIOS, DMUB_VBIOS_DIG1_TRANSMITTER_CNTL, 60);
      --  phyid | action<<8 | digmode/txffe<<16 | lanenum<<24
      W (1) := Unsigned_32 (Transmitter)
        or Shift_Left (Unsigned_32 (Action), 8)
        or Shift_Left (Unsigned_32 (Mode_Byte), 16)
        or Shift_Left (Unsigned_32 (Lane_Count), 24);
      W (2) := Sym_Word;
      --  hpdsel | digfe_sel<<8 | connobj_id<<16 | HPO_instance<<24
      W (3) := Unsigned_32 (HPD_Sel)
        or Shift_Left (Unsigned_32 (DIG_FE_Mask), 8)
        or Shift_Left (Unsigned_32 (ATOM_Conn_Obj_HDMI_Type_A), 16)
        or Shift_Left (Unsigned_32 (HPO_Instance), 24);
      return W;
   end Build_DIG_Transmitter_Cmd;

   procedure Init_Inbox1
     (R          : out Inbox1_Ring;
      Base_MC    : Unsigned_64;
      Size_Bytes : Unsigned_32;
      Init_RPTR  : Unsigned_32;
      Init_WPTR  : Unsigned_32)
   is
   begin
      R :=
        (Initialized => True,
         Base_MC     => Base_MC,
         Size_Bytes  => Size_Bytes,
         WPTR_Bytes  => Init_WPTR,
         RPTR_Bytes  => Init_RPTR,
         Submitted   => 0);
   end Init_Inbox1;

   procedure Enqueue_Inbox1
     (R          : in out Inbox1_Ring;
      Write_Off  : out Unsigned_32;
      New_WPTR   : out Unsigned_32)
   is
   begin
      Write_Off    := R.WPTR_Bytes;
      R.WPTR_Bytes := Next_Byte_Ptr (R.WPTR_Bytes, R.Size_Bytes);
      New_WPTR     := R.WPTR_Bytes;
      if R.Submitted < Unsigned_64'Last then
         R.Submitted := R.Submitted + 1;
      end if;
   end Enqueue_Inbox1;

   procedure Sync_Inbox1_RPTR
     (R        : in out Inbox1_Ring;
      HW_RPTR  : Unsigned_32;
      Valid_HW : out Boolean)
   is
   begin
      if HW_RPTR < R.Size_Bytes
        and then HW_RPTR mod Unsigned_32 (DMUB_Cmd_Bytes) = 0
      then
         R.RPTR_Bytes := HW_RPTR;
         Valid_HW     := True;
      else
         Valid_HW := False;
      end if;
   end Sync_Inbox1_RPTR;

   function Encode_HDMI_FRL_Enc_Config
     (Four_Lanes   : Boolean;
      Training_En  : Boolean;
      LTP0         : FRL_LTP_Code := 0;
      LTP1         : FRL_LTP_Code := 0;
      LTP2         : FRL_LTP_Code := 0;
      LTP3         : FRL_LTP_Code := 0) return Unsigned_32
   is
      W : Unsigned_32 := 0;
   begin
      if Four_Lanes then
         W := W or 16#0000_0001#;
      end if;
      if Training_En then
         W := W or 16#0000_0002#;
      end if;
      W := W
        or Shift_Left (Unsigned_32 (LTP0), 16)
        or Shift_Left (Unsigned_32 (LTP1), 20)
        or Shift_Left (Unsigned_32 (LTP2), 24)
        or Shift_Left (Unsigned_32 (LTP3), 28);
      return W;
   end Encode_HDMI_FRL_Enc_Config;

   function Compute_FRL_Borrow_Mode
     (PixClk_kHz : Unsigned_32;
      Rate       : Cat.FRL_Rate) return Unsigned_32
   is
      Lanes        : constant Unsigned_64 := (if Rate >= 3 then 4 else 3);
      Char_kHz     : constant Unsigned_64 := Unsigned_64 (FRL_Char_Clock_kHz (Rate));
      --  Effective FRL character capacity after ~2.2% max overhead (978/1000).
      --  Uncompressed 8bpc RGB needs 1.5 FRL characters per pixel (= 3/2 * PixClk_kHz).
      --  t_active_ref >= t_active_min  <=>  Lanes * Char_kHz * 978 / 1000 >= 3 * PixClk_kHz / 2
      --  <=>  2 * Lanes * Char_kHz * 978 >= 3000 * PixClk_kHz.
      Cap_Scaled   : constant Unsigned_64 := 2 * Lanes * Char_kHz * 978;
      Req_Scaled   : constant Unsigned_64 := 3_000 * Unsigned_64 (PixClk_kHz);
   begin
      if Cap_Scaled >= Req_Scaled then
         return 0; -- FRL_BORROW_MODE_NONE
      else
         return 1; -- FRL_BORROW_MODE_FROM_BLANK
      end if;
   end Compute_FRL_Borrow_Mode;

   function Build_HPO_FRL_Plan
     (Rate : Cat.FRL_Rate;
      Pipe : Regs.Pipe_Index) return HPO_FRL_Link_Plan
   is
      Plan       : HPO_FRL_Link_Plan;
      Four_Lanes : Boolean;
      Gbps       : Natural range 0 .. 12;
      Char_kHz   : Unsigned_32;
   begin
      if Rate = 0 then
         return Plan;
      end if;

      Four_Lanes := Rate >= 3;
      case Rate is
         when 0 => Gbps := 0;
         when 1 => Gbps := 3;
         when 2 => Gbps := 6;
         when 3 => Gbps := 6;
         when 4 => Gbps := 8;
         when 5 => Gbps := 10;
         when 6 => Gbps := 12;
      end case;

      Char_kHz := FRL_Char_Clock_kHz (Rate);

      Plan :=
        (Valid             => True,
         FRL_Rate          => Rate,
         Four_Lanes        => Four_Lanes,
         Lane_Gbps         => Gbps,
         Char_Clock_kHz    => Char_kHz,
         HPO_Top_Clock_Reg => HPO_Clock_HDMI_Ungate_Mask,
         HPO_Top_HW_Reg    => HPO_IO_Enable_Bit,
         Stream_Mux_Reg    => Unsigned_32 (Pipe),
         Link_Enc_Control  => HDMI_Link_Enc_Enable_Bit,
         --  Initial training config: LTP5..LTP8 = HW codes 4..7 (req - 1).
         FRL_Train_Config  =>
           Encode_HDMI_FRL_Enc_Config (Four_Lanes, Training_En => True,
                                       LTP0 => 4, LTP1 => 5, LTP2 => 6, LTP3 => 7),
         FRL_Active_Config =>
           Encode_HDMI_FRL_Enc_Config (Four_Lanes, Training_En => False));
      return Plan;
   end Build_HPO_FRL_Plan;
end Radeon_GPU_DCN315_DMCUB;
