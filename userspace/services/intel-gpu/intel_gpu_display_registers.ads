with Interfaces; use Interfaces;
--  Display-engine registers outside the planes and cursor, as MMIO offsets
--  in the register BAR, for Alder Lake-P/N display version 13 (ADL-N is
--  SUBPLATFORM(alderlake_p, alderlake_n)). Offsets and fields are from the
--  Intel PRM (TGL/ADL-P Vol 2c) as Linux v6.16 i915 uses them (i915_reg.h,
--  intel_display_reg_defs.h, intel_dpll_mgr.c, intel_gmbus_regs.h); names
--  follow i915 so a reader can cross-check. Constants only: no access.
package Intel_GPU_Display_Registers with SPARK_Mode, Pure is
   subtype Register_Offset is Unsigned_32 range 0 .. 16#1F_FFFC#;
   Page_Bytes : constant := 4_096;

   ---------------------------------------------------------------------------
   --  Transcoders A..D, each feeding the pipe of the same letter (display
   --  version 12+ has no separate eDP transcoder).
   ---------------------------------------------------------------------------
   type Transcoder is (A, B, C, D);
   Transcoder_A_Base : constant := 16#6_0000#;
   Transcoder_Stride : constant := 16#1000#;
   function Transcoder_Base (Item : Transcoder) return Register_Offset is
     (Transcoder_A_Base + Transcoder_Stride * Transcoder'Pos (Item));

   --  Offsets within a transcoder's page.
   TRANS_HTOTAL : constant := 16#00#;
   TRANS_HBLANK : constant := 16#04#;
   TRANS_HSYNC : constant := 16#08#;
   TRANS_VTOTAL : constant := 16#0C#;
   TRANS_VBLANK : constant := 16#10#;
   TRANS_VSYNC : constant := 16#14#;
   PIPESRC : constant := 16#1C#;
   TRANS_VSYNCSHIFT : constant := 16#28#;
   TRANS_MULT : constant := 16#2C#;
   TRANS_DDI_FUNC_CTL : constant := 16#400#;
   TRANS_DDI_FUNC_CTL2 : constant := 16#404#;

   --  TRANS_DDI_FUNC_CTL fields.
   DDI_Function_Enable : constant Unsigned_32 := 16#8000_0000#;
   --  Bits 30:27 select the DDI as port number + 1 (zero: none).
   DDI_Select_Shift : constant := 27;
   DDI_Select_Mask : constant Unsigned_32 := 16#F#;
   DDI_Mode_Shift : constant := 24;
   DDI_Mode_Mask : constant Unsigned_32 := 7;
   DDI_BPC_Shift : constant := 20;
   DDI_BPC_Mask : constant Unsigned_32 := 7;
   DDI_Vsync_High : constant Unsigned_32 := 16#2_0000#;
   DDI_Hsync_High : constant Unsigned_32 := 16#1_0000#;
   DDI_High_TMDS_Char_Rate : constant Unsigned_32 := 16#10#;
   DDI_Port_Width_Shift : constant := 1;
   DDI_Port_Width_Mask : constant Unsigned_32 := 7;
   DDI_HDMI_Scrambling : constant Unsigned_32 := 16#1#;

   --  TRANSCONF lives in the pipe's page (Intel_GPU_Pipe_Pages): 0x70008.
   TRANSCONF : constant := 16#70008#;
   PIPE_MISC : constant := 16#70030#;
   Pipe_Stride : constant := 16#1000#;
   Transcoder_Enable : constant Unsigned_32 := 16#8000_0000#;
   Transcoder_State : constant Unsigned_32 := 16#4000_0000#;

   ---------------------------------------------------------------------------
   --  DDIs (ports). ADL-P/N wires A and B on combo PHYs and TC1..TC4 on
   --  Dekel Type-C PHYs (i915 PORT_TC1 = PORT_D).
   ---------------------------------------------------------------------------
   type DDI_Port is (Port_A, Port_B, Port_C, Port_TC1, Port_TC2, Port_TC3, Port_TC4);
   subtype Type_C_DDI_Port is DDI_Port range Port_TC1 .. Port_TC4;
   subtype TC_Index is Natural range 0 .. 3;
   function Is_Combo (Port : DDI_Port) return Boolean is (Port in Port_A .. Port_B);
   function Is_Type_C (Port : DDI_Port) return Boolean is (Port in Type_C_DDI_Port);
   function TC_Of (Port : Type_C_DDI_Port) return TC_Index is
     (DDI_Port'Pos (Port) - DDI_Port'Pos (Port_TC1));
   DDI_BUF_CTL_A : constant := 16#6_4000#;
   DDI_Stride : constant := 16#100#;
   function DDI_Buffer_Control (Port : DDI_Port) return Register_Offset is
     (DDI_BUF_CTL_A + DDI_Stride * DDI_Port'Pos (Port));
   DDI_Buffer_Enable : constant Unsigned_32 := 16#8000_0000#;
   DDI_Buffer_Idle : constant Unsigned_32 := 16#80#;
   DDI_Buffer_TC_PHY_Ownership : constant Unsigned_32 := 16#40#;
   DDI_Buffer_Width_Shift : constant := 1;
   DDI_Buffer_Width_Mask : constant Unsigned_32 := 7;

   --  DDI_CLK_SEL (same offsets as PORT_CLK_SEL, display page 0x46000):
   --  bits 31:28 select MG/Dekel PLL (0x8) or None (0x0) for Type-C ports.
   DDI_CLK_SEL_A : constant := 16#4_6100#;
   function DDI_Clock_Select (Port : DDI_Port) return Register_Offset is
     (DDI_CLK_SEL_A + 4 * DDI_Port'Pos (Port));
   DDI_CLK_SEL_None : constant Unsigned_32 := 16#0000_0000#;
   DDI_CLK_SEL_MG   : constant Unsigned_32 := 16#8000_0000#;

   --  ADL-P/ADL-N Type-C / Dekel PLL enable registers (0x46038 + 8 * tc_port).
   ADLP_PORTTC1_PLL_ENABLE : constant := 16#4_6038#;
   function ADLP_TC_PLL_Enable (TC : TC_Index) return Register_Offset is
     (ADLP_PORTTC1_PLL_ENABLE + 8 * Unsigned_32 (TC));

   --  TCSS_DDI_STATUS (0x161500 + 4 * tc_port): bit 2 = READY (IOM ready).
   TCSS_DDI_STATUS_1 : constant := 16#16_1500#;
   function TCSS_DDI_Status (TC : TC_Index) return Register_Offset is
     (TCSS_DDI_STATUS_1 + 4 * Unsigned_32 (TC));
   TCSS_DDI_Status_Ready : constant Unsigned_32 := 16#4#;

   --  ICL_DPCLKA_CFGCR0 Type-C port clock-off bits (i915 i915_reg.h).
   function DPCLKA_TC_Clock_Off (TC : TC_Index) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), (if TC < 3 then TC + 12 else 21)));

   --  DDI IO and AUX driver power-well controls (display page 0x45000).
   --  TGL/ADL-P/N TC1..TC4 use well indices 3..6 (request bit 2*idx+1, state bit 2*idx).
   ICL_PWR_WELL_CTL_AUX2 : constant := 16#4_5444#;
   ICL_PWR_WELL_CTL_DDI2 : constant := 16#4_5454#;
   function TC_Power_Well_Request (TC : TC_Index) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), 2 * (TC + 3) + 1));
   function TC_Power_Well_State (TC : TC_Index) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), 2 * (TC + 3)));

   --  Dekel PHY indirect 4 KiB bank selector (HIP_INDEX_REG0 at 0x1010A0),
   --  per-TC-port 4 KiB apertures (0x168000 .. 0x16B000), and Modular FIA
   --  TX lane enable / scratchpad (FIA1 = 0x163000, FIA2 = 0x16E000).
   HIP_INDEX_REG0 : constant := 16#10_10A0#;
   DKL_PHY1_Base  : constant := 16#16_8000#;
   function DKL_PHY_Base (TC : TC_Index) return Register_Offset is
     (DKL_PHY1_Base + 16#1000# * Unsigned_32 (TC));
   FIA1_Base                : constant := 16#16_3000#;
   FIA2_Base                : constant := 16#16_E000#;
   FIA_DFLEXDPSP_Offset     : constant := 16#8A0#;
   FIA_DFLEXDPMLE1_Offset   : constant := 16#8C0#;
   MODULAR_FIA_Mask         : constant Unsigned_32 := 16#0000_0010#;
   function DFLEXDPMLE1_Mask (Idx : TC_Index) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(16#F#), 4 * Idx));

   --  DBUF slice power controls and MBUS configuration (display pages 0x44000 / 0x45000)
   --  plus per-pipe MBUS DBOX credits (pipe page 0x70000 + pipe*0x1000 + 0x3C).
   DBUF_CTL_S0 : constant := 16#4_5008#;
   DBUF_CTL_S1 : constant := 16#4_4FE8#;
   DBUF_CTL_S2 : constant := 16#4_4300#;
   DBUF_CTL_S3 : constant := 16#4_4304#;
   DBUF_Power_Request : constant Unsigned_32 := 16#8000_0000#;
   DBUF_Power_State   : constant Unsigned_32 := 16#4000_0000#;
   MBUS_CTL           : constant := 16#4_438C#;
   MBUS_Join          : constant Unsigned_32 := 16#8000_0000#;
   MBUS_Hashing_1x4   : constant Unsigned_32 := 16#4000_0000#;
   MBUS_Join_Pipe_Mask : constant Unsigned_32 := 16#1C00_0000#;
   MBUS_Join_Pipe_None : constant Unsigned_32 := 16#1C00_0000#;
   PIPE_MBUS_DBOX_CTL : constant := 16#7_003C#;
   --  ADL-P/N unjoined (2+ active pipes) PIPE_MBUS_DBOX_CTL value from Linux v6.16
   --  skl_watermark.c pipe_mbus_dbox_ctl(): B2B_MAX=16 | B2B_DELAY=1 |
   --  REGULATE_B2B_EN | BW_CREDIT=2 | B_CREDIT=8 | A_CREDIT=4.
   ADLP_MBUS_DBOX_Unjoined : constant Unsigned_32 := 16#0103_8804#;

   --  TRANS_CLK_SEL (one per transcoder, display page 0x46000): bits 31:28
   --  select the DDI clock. On Display v13 (ADL-P/N, intel_ddi.c
   --  intel_ddi_enable_transcoder_clock), TC ports encode PHY + 1 where
   --  PORT_TC1..TC4 map to PHY_F..PHY_I (5..8), so TC1..TC4 encode 6..9.
   TRANS_CLK_SEL_A : constant := 16#4_6140#;
   Clock_Select_Stride : constant := 4;
   Transcoder_Clock_Shift : constant := 28;
   function ADLP_Transcoder_Clock_Code (Port : DDI_Port) return Unsigned_32 is
     (if Is_Type_C (Port) then Unsigned_32 (6 + TC_Of (Port))
      else Unsigned_32 (DDI_Port'Pos (Port) + 1));

   ---------------------------------------------------------------------------
   --  Combo PLLs DPLL0/DPLL1 (intel_dpll_mgr.c icl_dpll_write, TGL regs).
   ---------------------------------------------------------------------------
   type Combo_PLL is (DPLL0, DPLL1);
   DPLL_ENABLE_0 : constant := 16#4_6010#;
   DPLL_Enable_Stride : constant := 4;
   function DPLL_Enable (PLL : Combo_PLL) return Register_Offset is
     (DPLL_ENABLE_0 + DPLL_Enable_Stride * Combo_PLL'Pos (PLL));
   PLL_Enable : constant Unsigned_32 := 16#8000_0000#;
   PLL_Lock : constant Unsigned_32 := 16#4000_0000#;
   PLL_Power_Enable : constant Unsigned_32 := 16#0800_0000#;
   PLL_Power_State : constant Unsigned_32 := 16#0400_0000#;

   TGL_DPLL0_CFGCR0 : constant := 16#16_4284#;
   TGL_DPLL0_CFGCR1 : constant := 16#16_4288#;
   DPLL_CFGCR_Stride : constant := 8;
   function DPLL_CFGCR0 (PLL : Combo_PLL) return Register_Offset is
     (TGL_DPLL0_CFGCR0 + DPLL_CFGCR_Stride * Combo_PLL'Pos (PLL));
   function DPLL_CFGCR1 (PLL : Combo_PLL) return Register_Offset is
     (TGL_DPLL0_CFGCR1 + DPLL_CFGCR_Stride * Combo_PLL'Pos (PLL));
   --  CFGCR0: DCO integer 9:0, fraction 24:10 (units of 1/2**15).
   DCO_Integer_Mask : constant Unsigned_32 := 16#3FF#;
   DCO_Fraction_Shift : constant := 10;
   DCO_Fraction_Mask : constant Unsigned_32 := 16#7FFF#;
   DCO_Fraction_One : constant := 16#8000#;
   --  CFGCR1: Q divider ratio 17:10, Q mode 9, K divider 8:6, P divider
   --  5:2 (one-hot codes), central frequency select 1:0 (zero on TGL+:
   --  CFSELOVRD normal crystal).
   QDiv_Ratio_Shift : constant := 10;
   QDiv_Ratio_Mask : constant Unsigned_32 := 16#FF#;
   QDiv_Mode : constant Unsigned_32 := 16#200#;
   KDiv_Shift : constant := 6;
   KDiv_Mask : constant Unsigned_32 := 7;
   PDiv_Shift : constant := 2;
   PDiv_Mask : constant Unsigned_32 := 16#F#;

   --  DDI clock routing (ICL_DPCLKA_CFGCR0): per combo PHY a 2-bit DPLL
   --  select at bits 2*phy and a clock-off bit at 10 + phy.
   ICL_DPCLKA_CFGCR0 : constant := 16#16_4280#;
   DPCLKA_Select_Bits : constant := 2;
   DPCLKA_Select_Mask : constant Unsigned_32 := 3;
   DPCLKA_Clock_Off_First : constant := 10;

   ---------------------------------------------------------------------------
   --  Reference and CD clocks.
   ---------------------------------------------------------------------------
   SKL_DSSM : constant := 16#5_1004#;
   DSSM_Refclk_Shift : constant := 29;
   DSSM_Refclk_Mask : constant Unsigned_32 := 7;
   CDCLK_CTL : constant := 16#4_6000#;
   CD2X_Divider_Shift : constant := 22;
   CD2X_Divider_Mask : constant Unsigned_32 := 3;
   BXT_DE_PLL_ENABLE : constant := 16#4_6070#;
   DE_PLL_Ratio_Mask : constant Unsigned_32 := 16#FF#;
   DE_PLL_Lock : constant Unsigned_32 := 16#4000_0000#;

   ---------------------------------------------------------------------------
   --  GMBUS (PCH display, intel_gmbus_regs.h).
   ---------------------------------------------------------------------------
   GMBUS0 : constant := 16#C_5100#;
   GMBUS1 : constant := 16#C_5104#;
   GMBUS2 : constant := 16#C_5108#;
   GMBUS3 : constant := 16#C_510C#;
   GMBUS4 : constant := 16#C_5110#;
   GMBUS5 : constant := 16#C_5120#;
   GMBUS_Page : constant := 16#C_5000#;

   ---------------------------------------------------------------------------
   --  Hot-plug detection (DISP-009). The PCH (south display engine, ICP+ /
   --  ADP) senses the combo ports' HPD pins and the Type-C ports in legacy
   --  (static) mode; the north display engine senses Type-C ports in DP-alt
   --  and Thunderbolt mode. i915 v6.16 i915_reg.h / intel_hotplug_irq.c
   --  (hpd_icp, hpd_gen11) and intel_tc.c (adlp_tc_phy_hpd_live_status).
   --  An ISR bit is the live state of its pin; it means something only
   --  while the pin's detection enable bit is set in its HOTPLUG_CTL word.
   ---------------------------------------------------------------------------
   SDEISR : constant := 16#C_4000#;
   SDEIMR : constant := 16#C_4004#;
   SDEIIR : constant := 16#C_4008#;
   SDEIER : constant := 16#C_400C#;
   --  SDE_DDI_HOTPLUG_ICP (pin) = bit 16 + (pin - HPD_PORT_A);
   --  SDE_TC_HOTPLUG_ICP (pin) = bit 24 + (pin - HPD_PORT_TC1).
   SDE_DDI_Hotplug_First_Bit : constant := 16;
   SDE_TC_Hotplug_First_Bit : constant := 24;
   SHOTPLUG_CTL_DDI : constant := 16#C_4030#;
   SHOTPLUG_CTL_TC : constant := 16#C_4034#;
   GEN11_DE_HPD_ISR : constant := 16#4_4470#;
   GEN11_DE_HPD_IMR : constant := 16#4_4474#;
   GEN11_DE_HPD_IIR : constant := 16#4_4478#;
   GEN11_DE_HPD_IER : constant := 16#4_447C#;
   --  GEN11_TC_HOTPLUG (pin) = bit 16 + tc; GEN11_TBT_HOTPLUG (pin) = bit tc.
   GEN11_TC_Hotplug_First_Bit : constant := 16;
   GEN11_TBT_Hotplug_First_Bit : constant := 0;
   GEN11_TBT_HOTPLUG_CTL : constant := 16#4_4030#;
   GEN11_TC_HOTPLUG_CTL : constant := 16#4_4038#;
   --  Every HOTPLUG_CTL word gives each pin a 4-bit field: bit 3 enables
   --  detection (SHOTPLUG_CTL_DDI_HPD_ENABLE, GEN11_HOTPLUG_CTL_ENABLE),
   --  bits 1:0 latch the last pulse (no detect, short, long).
   Hotplug_Field_Bits : constant := 4;
   Hotplug_Enable_In_Field : constant := 3;

   ---------------------------------------------------------------------------
   --  PCH eDP panel power & backlight PWM control (ICP/TGP/ADP south display,
   --  Linux i915 intel_pps_regs.h & intel_backlight_regs.h).
   --  Clearing only PP_Backlight_Enable and BXT_BLC_PWM_Enable blanks the LCD
   --  backlight cleanly while keeping eDP panel power & link training intact
   --  for instant, flicker-free DPMS wake.
   ---------------------------------------------------------------------------
   PCH_PP_STATUS      : constant := 16#C_7200#;
   PCH_PP_CONTROL     : constant := 16#C_7204#;
   PP_Backlight_Enable : constant Unsigned_32 := 16#0000_0004#;
   BXT_BLC_PWM_CTL1   : constant := 16#C_8250#;
   BXT_BLC_PWM_CTL2   : constant := 16#C_8350#;
   BXT_BLC_PWM_Enable : constant Unsigned_32 := 16#8000_0000#;
end Intel_GPU_Display_Registers;
