with Interfaces; use Interfaces;
with Intel_GPU_Display_Registers;
--  Pure-SPARK Intel Display v12/v13 Dekel (DKL) PHY PLL divisor calculation
--  and register word encoding for Legacy Type-C HDMI/DVI outputs
--  (Linux v6.16 i915 intel_dpll_mgr.c: icl_mg_pll_find_divisors,
--  icl_calc_mg_pll_state with is_dkl=true, dkl_pll_write;
--  intel_dkl_phy_regs.h; intel_ddi.c: tgl_dkl_phy_set_signal_levels;
--  intel_ddi_buf_trans.c: _tgl_dkl_phy_trans_hdmi).
--  No MMIO: pure arithmetic and bitfield packing.
package Intel_GPU_Dekel_PLL with SPARK_Mode, Pure is
   package R renames Intel_GPU_Display_Registers;

   --  Supported crystal reference clocks (kHz).
   type Crystal_kHz is (Ref_19_200, Ref_24_000, Ref_38_400);
   function kHz (Item : Crystal_kHz) return Positive is
     (case Item is
        when Ref_19_200 => 19_200,
        when Ref_24_000 => 24_000,
        when Ref_38_400 => 38_400);

   --  TMDS pixel clock range accepted for HDMI/DVI (kHz).
   subtype HDMI_Clock_kHz is Natural range 25_000 .. 600_000;

   --  Dekel PHY internal register bank (4 KiB window selected via HIP_INDEX_REG0)
   --  and offset within that 4 KiB window.
   subtype Bank_Index is Unsigned_32 range 0 .. 15;
   subtype Bank_Offset is Unsigned_32 range 0 .. 16#FFC#;

   type Reg_Address is record
      Bank   : Bank_Index  := 0;
      Offset : Bank_Offset := 0;
   end record;

   --  HIP_INDEX_REG0 value for selecting Bank on TC port TC (0..3).
   function HIP_Value (TC : R.TC_Index; Bank : Bank_Index) return Unsigned_32 is
     (Shift_Left (Bank, 8 * TC));

   function MMIO_Offset (TC : R.TC_Index; Reg : Reg_Address) return R.Register_Offset is
     (R.DKL_PHY_Base (TC) + Reg.Offset);

   --  Bank 2: Dekel PLL and clktop2 registers (intel_dkl_phy_regs.h).
   DKL_CLKTOP2_HSCLKCTL    : constant Reg_Address := (Bank => 2, Offset => 16#0D4#);
   DKL_CLKTOP2_CORECLKCTL1 : constant Reg_Address := (Bank => 2, Offset => 16#0D8#);
   DKL_REFCLKIN_CTL        : constant Reg_Address := (Bank => 2, Offset => 16#12C#);
   DKL_PLL_DIV0            : constant Reg_Address := (Bank => 2, Offset => 16#200#);
   DKL_PLL_DIV1            : constant Reg_Address := (Bank => 2, Offset => 16#204#);
   DKL_PLL_SSC             : constant Reg_Address := (Bank => 2, Offset => 16#210#);
   DKL_PLL_BIAS            : constant Reg_Address := (Bank => 2, Offset => 16#214#);
   DKL_PLL_TDC_COLDST_BIAS : constant Reg_Address := (Bank => 2, Offset => 16#218#);
   DKL_CMN_UC_DW_27        : constant Reg_Address := (Bank => 2, Offset => 16#36C#);
   UC_Health_Bit           : constant Unsigned_32 := 16#0000_8000#;

   --  Bank 0 (lane 0) and Bank 1 (lane 1): Dekel DP mode, PCS & TX signal levels.
   subtype Lane_Index is Natural range 0 .. 1;
   function DKL_PCS_DW5 (Ln : Lane_Index) return Reg_Address is
     ((Bank => Bank_Index (Ln), Offset => 16#014#));
   PCS_DW5_Core_Softreset  : constant Unsigned_32 := 16#0000_0800#;
   function DKL_DP_MODE (Ln : Lane_Index) return Reg_Address is
     ((Bank => Bank_Index (Ln), Offset => 16#0A0#));
   function DKL_TX_DPCNTL0 (Ln : Lane_Index) return Reg_Address is
     ((Bank => Bank_Index (Ln), Offset => 16#2C0#));
   function DKL_TX_DPCNTL1 (Ln : Lane_Index) return Reg_Address is
     ((Bank => Bank_Index (Ln), Offset => 16#2C4#));
   function DKL_TX_DPCNTL2 (Ln : Lane_Index) return Reg_Address is
     ((Bank => Bank_Index (Ln), Offset => 16#2C8#));
   function DKL_TX_PMD_LANE_SUS (Ln : Lane_Index) return Reg_Address is
     ((Bank => Bank_Index (Ln), Offset => 16#D00#));

   --  RMW clear masks (matching dkl_pll_write in Linux v6.16 intel_dpll_mgr.c).
   REFCLKIN_CTL_Mask       : constant Unsigned_32 := 16#0000_0700#;
   CORECLKCTL1_Mask        : constant Unsigned_32 := 16#0000_FF00#;
   HSCLKCTL_Mask           : constant Unsigned_32 := 16#0001_FF00#;
   PLL_DIV0_Mask           : constant Unsigned_32 := 16#001F_FFFF#;
   PLL_DIV1_Mask           : constant Unsigned_32 := 16#001F_00FF#;
   PLL_SSC_Mask            : constant Unsigned_32 := 16#E0FF_3A00#;
   PLL_BIAS_Mask           : constant Unsigned_32 := 16#7FFF_FF00#;
   PLL_TDC_COLDST_Mask     : constant Unsigned_32 := 16#0000_FFFF#;

   --  DKL_DP_MODE bits (legacy 4-lane HDMI sets X2_MODE on both lanes).
   DP_MODE_X1_Bit          : constant Unsigned_32 := 16#0000_0040#;
   DP_MODE_X2_Bit          : constant Unsigned_32 := 16#0000_0080#;
   DP_MODE_Mask            : constant Unsigned_32 := 16#0000_00C0#;

   --  DKL_TX_DPCNTL0 / 1 default HDMI preset 10 (full swing, -3 dB: vswing=0,
   --  preshoot=0, de_emphasis=0xA from _tgl_dkl_phy_trans_hdmi[9]).
   TX_DPCNTL01_Mask        : constant Unsigned_32 := 16#0003_FF07#;
   TX_DPCNTL01_HDMI_Default : constant Unsigned_32 := 16#0000_0A00#;

   --  DKL_TX_DPCNTL2 ADL-P/N HDMI loadgen select (tgl_dkl_phy_set_signal_levels).
   TX_DPCNTL2_DP20_Bit     : constant Unsigned_32 := 16#0000_0004#;
   TX_DPCNTL2_Loadgen_Mask : constant Unsigned_32 := 16#0000_0078#;
   function TX_DPCNTL2_HDMI_ADLP (Ln : Lane_Index) return Unsigned_32 is
     (if Ln = 0 then 16#0000_0040# else 16#0000_0078#);

   --  Encoded register words for programming one Dekel PHY PLL in HDMI mode.
   type PLL_Words is record
      Refclkin_Ctl    : Unsigned_32 := 0;
      Coreclkctl1     : Unsigned_32 := 0;
      Hsclkctl        : Unsigned_32 := 0;
      PLL_Div0        : Unsigned_32 := 0;
      PLL_Div1        : Unsigned_32 := 0;
      PLL_SSC         : Unsigned_32 := 0;
      PLL_Bias        : Unsigned_32 := 0;
      PLL_TDC_Coldst  : Unsigned_32 := 0;
      DCO_kHz         : Unsigned_32 := 0;
      Div1            : Positive range 2 .. 7 := 2;
      Div2            : Positive range 1 .. 10 := 1;
   end record;

   type Compute_Result (Found : Boolean := False) is record
      case Found is
         when True  => Value : PLL_Words;
         when False => null;
      end case;
   end record;

   --  Compute exact Display v12/v13 Dekel PHY PLL register words for an HDMI
   --  TMDS clock (no SSC). Every field stays within its RMW mask.
   function Compute_HDMI
     (Clock_kHz : HDMI_Clock_kHz;
      Ref       : Crystal_kHz) return Compute_Result
     with Post =>
       (if Compute_HDMI'Result.Found then
          Compute_HDMI'Result.Value.DCO_kHz in 7_992_000 .. 10_000_000
          and then (Compute_HDMI'Result.Value.Refclkin_Ctl and not REFCLKIN_CTL_Mask) = 0
          and then (Compute_HDMI'Result.Value.Coreclkctl1 and not CORECLKCTL1_Mask) = 0
          and then (Compute_HDMI'Result.Value.Hsclkctl and not HSCLKCTL_Mask) = 0
          and then (Compute_HDMI'Result.Value.PLL_Div0 and not PLL_DIV0_Mask) = 0
          and then (Compute_HDMI'Result.Value.PLL_Div1 and not PLL_DIV1_Mask) = 0
          and then (Compute_HDMI'Result.Value.PLL_SSC and not PLL_SSC_Mask) = 0
          and then (Compute_HDMI'Result.Value.PLL_Bias and not PLL_BIAS_Mask) = 0
          and then (Compute_HDMI'Result.Value.PLL_TDC_Coldst and not PLL_TDC_COLDST_Mask) = 0);
end Intel_GPU_Dekel_PLL;
