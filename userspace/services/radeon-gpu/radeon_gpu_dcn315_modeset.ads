------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK DCN 3.1.5 HDMI 2.1 (TMDS / FRL + DSC 1.2a) modesetting planner,
--  OPTC/OTG + DCCG + HUBP register synthesizer, and snapshot/rollback engine
--  (Linux reference: dcn10_optc.c, dcn31_dccg.c, dcn315_resource.c).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Monitor_EDID;
with CuBit.Monitor_EDID.Catalog;
with Radeon_GPU_DCN315_Regs;
with Radeon_GPU_Flip_Queue;

package Radeon_GPU_DCN315_Modeset with SPARK_Mode, Pure is
   package EDID renames CuBit.Monitor_EDID;
   package Cat  renames CuBit.Monitor_EDID.Catalog;
   package Regs renames Radeon_GPU_DCN315_Regs;
   package FQ   renames Radeon_GPU_Flip_Queue;

   ---------------------------------------------------------------------------
   --  Additional DCN 3.1.5 OPTC, HUBP, DIG, and DCCG register offsets
   --  (all in DMU segment 2 relative to DMU_Base_2 = 0x34C0, except DCCG seg 0).
   ---------------------------------------------------------------------------
   --  HUBP viewport registers (stride Regs.HUBP_Stride = 0xDC).
   Reg_HUBP0_PRI_VIEWPORT_START : constant Unsigned_32 := 16#05E9#;
   Reg_HUBP0_PRI_VIEWPORT_DIM   : constant Unsigned_32 := 16#05EA#;

   --  OPTC / OTG timing programming registers (stride Regs.OTG_Stride = 0x80).
   Reg_OTG0_H_SYNC_A            : constant Unsigned_32 := 16#1B2C#;
   Reg_OTG0_H_SYNC_A_CNTL       : constant Unsigned_32 := 16#1B2D#;
   Reg_OTG0_V_TOTAL_MIN         : constant Unsigned_32 := 16#1B30#;
   Reg_OTG0_V_TOTAL_MAX         : constant Unsigned_32 := 16#1B31#;
   Reg_OTG0_V_TOTAL_MID         : constant Unsigned_32 := 16#1B32#;
   Reg_OTG0_V_TOTAL_CONTROL     : constant Unsigned_32 := 16#1B33#;
   Reg_OTG0_V_SYNC_A            : constant Unsigned_32 := 16#1B37#;
   Reg_OTG0_V_SYNC_A_CNTL       : constant Unsigned_32 := 16#1B38#;
   Reg_OTG0_DOUBLE_BUFFER_CNTL  : constant Unsigned_32 := 16#1B5B#;
   Reg_OTG0_MASTER_UPDATE_LOCK  : constant Unsigned_32 := 16#1B8B#;

   --  OTG_MASTER_UPDATE_LOCK bits.
   OTG_LOCK_BIT        : constant Unsigned_32 := 16#0000_0001#;
   OTG_LOCK_STATUS_BIT : constant Unsigned_32 := 16#0000_0100#;

   --  OTG_DOUBLE_BUFFER_CONTROL bits.
   OTG_UPDATE_PENDING_BIT : constant Unsigned_32 := 16#0000_0001#;

   --  DIO HDMI / TMDS & VPG0 InfoFrame registers (DMU segment 2).
   Reg_VPG0_GENERIC_ACCESS_CTRL : constant Unsigned_32 := 16#2068#;
   Reg_VPG0_GENERIC_PACKET_DATA : constant Unsigned_32 := 16#2069#;
   Reg_VPG0_GSP_IMM_UPDATE_CTRL : constant Unsigned_32 := 16#206B#;
   Reg_VPG0_GENERIC_STATUS      : constant Unsigned_32 := 16#206C#;
   Reg_DIG0_DIG_FE_CNTL         : constant Unsigned_32 := 16#208B#;
   Reg_DIG0_HDMI_CONTROL        : constant Unsigned_32 := 16#2093#;
   Reg_DIG0_HDMI_GEN_PKT_CTRL0  : constant Unsigned_32 := 16#209A#;
   Reg_DIG0_HDMI_GC             : constant Unsigned_32 := 16#209D#;
   Reg_DIG0_DIG_BE_CNTL         : constant Unsigned_32 := 16#20B0#;
   Reg_DIG0_TMDS_CNTL           : constant Unsigned_32 := 16#20D7#;

   --  DCCG DTBCLK DTO registers (DMU segment 0 relative to DMU_Base_0 = 0x12).
   Reg_DTBCLK_DTO0_PHASE        : constant Unsigned_32 := 16#0018#; -- +1 per OTG
   Reg_DTBCLK_DTO0_MODULO       : constant Unsigned_32 := 16#001F#; -- +1 per OTG
   Reg_HDMISTREAMCLK0_DTO_PARAM : constant Unsigned_32 := 16#005B#;

   --  SCDC (I2C 0x54) register addresses & flags (HDMI 2.0/2.1 specification).
   SCDC_Update_0_Reg       : constant Unsigned_8 := 16#10#; -- bit 5 = FLT_update, bit 4 = FRL_start
   SCDC_TMDS_Config_Reg    : constant Unsigned_8 := 16#20#;
   SCDC_Config_1_Reg       : constant Unsigned_8 := 16#31#; -- FRL_Rate[3:0] | FFE_Levels[7:4]
   SCDC_Status_Flags_0_Reg : constant Unsigned_8 := 16#40#; -- bit 6 = FLT_ready, bits 4:1 = LN3..0_lock
   SCDC_Status_Flags_1_Reg : constant Unsigned_8 := 16#41#;

   SCDC_Update_FRL_Start_Bit  : constant Unsigned_8 := 16#10#;
   SCDC_Update_FLT_Update_Bit : constant Unsigned_8 := 16#20#;
   SCDC_Status_FLT_Ready_Bit  : constant Unsigned_8 := 16#40#;
   SCDC_Status_LN0_Lock_Bit   : constant Unsigned_8 := 16#02#;
   SCDC_Status_LN1_Lock_Bit   : constant Unsigned_8 := 16#04#;
   SCDC_Status_LN2_Lock_Bit   : constant Unsigned_8 := 16#08#;
   SCDC_Status_LN3_Lock_Bit   : constant Unsigned_8 := 16#10#;

   --  OPTC ODM combine control (DCN 3.1.5, relative to DMU base[2] = 0x34C0).
   Reg_OPTC0_DATA_SOURCE_SELECT : constant Unsigned_32 := 16#1B07#;
   Reg_OPTC0_WIDTH_CONTROL      : constant Unsigned_32 := 16#1B16#;
   Reg_HDMI_FRL_CONTROL         : constant Unsigned_32 := 16#2110#;

   function Encode_SCDC_Config_1 (Rate : Cat.FRL_Rate; Max_FFE : Natural := 0) return Unsigned_8 is
     (Unsigned_8 (Rate) or Shift_Left (Unsigned_8 (Natural'Min (Max_FFE, 3)), 4));

   function SCDC_Lanes_Locked (Status0 : Unsigned_8; Lanes : Natural) return Boolean is
     (if Lanes >= 4
      then (Status0 and 16#1E#) = 16#1E#
      elsif Lanes = 3
      then (Status0 and 16#0E#) = 16#0E#
      else False);

   type FRL_Train_Phase is
     (FRL_Idle, FRL_Wait_Ready, FRL_Configure_Rate, FRL_Wait_Lock, FRL_Wait_Start,
      FRL_Trained, FRL_Failed);

   type FRL_Train_State is record
      Phase       : FRL_Train_Phase := FRL_Idle;
      Target_Rate : Cat.FRL_Rate    := 0;
      Target_Lanes : Natural range 0 .. 4 := 0;
      Attempts    : Natural         := 0;
   end record;

   procedure Begin_FRL_Training
     (State : out FRL_Train_State;
      Rate  : Cat.FRL_Rate)
     with Pre  => Rate in 1 .. Max_FRL_Rate_HW,
          Post => State.Phase = FRL_Wait_Ready and then State.Target_Rate = Rate;

   procedure Step_FRL_Training
     (State      : in out FRL_Train_State;
      Status0    : Unsigned_8;
      Update0    : Unsigned_8;
      Timed_Out  : Boolean;
      Write_Cfg1 : out Boolean;
      Clear_Upd0 : out Boolean)
     with Post => (if Timed_Out then State.Phase = FRL_Failed);

   --  DCN 3.1.5 silicon ceilings (from dcn315_resource.c).
   Max_Width_Px        : constant := 7_680;
   Max_Height_Px       : constant := 4_320;
   Max_TMDS_kHz        : constant := 600_000;   -- HDMI 2.0b 600 MHz TMDS
   Scramble_TMDS_kHz   : constant := 340_000;   -- HDMI 2.0 scrambling threshold
   Max_Single_Pipe_kHz : constant := 1_100_000; -- > 1.1 GHz requires ODM 2:1 combine
   Max_FRL_Rate_HW     : constant Cat.FRL_Rate := 6; -- FRL6 (4x12 Gbps = 48 Gbps)
   Ref_DTBClk_kHz      : constant := 600_000;   -- 600 MHz nominal DCN 3.1.5 DTBCLK

   ---------------------------------------------------------------------------
   --  Transport, DSC, ODM, and Admission types
   ---------------------------------------------------------------------------
   type Link_Transport is (HDMI_TMDS, HDMI_FRL);

   type Admission_Verdict is
     (Admitted,
      Invalid_Timing,
      Frame_Too_Large,
      Clock_Too_High,
      Needs_FRL_Or_DSC,
      Needs_DSC);

   subtype ODM_Count is Positive range 1 .. 4
     with Static_Predicate => ODM_Count in 1 | 2 | 4;

   type DTBCLK_DTO_Config is record
      Div_Code     : Unsigned_32 := 8; -- 8 (1:1), 4 (2:1), 2 (4:1)
      Phase_kHz    : Unsigned_32 := 0;
      Modulo_kHz   : Unsigned_32 := Ref_DTBClk_kHz;
   end record;

   type OTG_Timing_Regs is record
      H_Total        : Unsigned_32 := 0;
      H_Blank        : Unsigned_32 := 0;
      H_Sync         : Unsigned_32 := 0;
      H_Sync_Cntl    : Unsigned_32 := 0;
      V_Total        : Unsigned_32 := 0;
      V_Total_Min    : Unsigned_32 := 0;
      V_Total_Max    : Unsigned_32 := 0;
      V_Blank        : Unsigned_32 := 0;
      V_Sync         : Unsigned_32 := 0;
      V_Sync_Cntl    : Unsigned_32 := 0;
   end record;

   type HUBP_Surface_Regs is record
      Pitch_Pixels   : Positive    := 64;
      Pitch_Bytes    : Positive    := 256;
      Frame_Bytes    : Unsigned_64 := 0;
      Pitch_Reg      : Unsigned_32 := 0;
      Viewport_Start : Unsigned_32 := 0;
      Viewport_Dim   : Unsigned_32 := 0;
   end record;

   type Mode_Plan is record
      Verdict           : Admission_Verdict := Invalid_Timing;
      Transport         : Link_Transport    := HDMI_TMDS;
      PixClk_kHz        : Unsigned_32       := 0;
      Refresh_mHz       : Unsigned_32       := 0;
      Raw_Link_Mbps     : Unsigned_32       := 0;
      Effective_Mbps    : Unsigned_32       := 0;
      TMDS_Scrambling   : Boolean           := False;
      SCDC_TMDS_Config  : Unsigned_8        := 0;
      FRL_Rate          : Cat.FRL_Rate      := 0;
      FRL_Lanes         : Natural range 0 .. 4 := 0;
      FRL_Lane_Gbps     : Natural range 0 .. 12 := 0;
      Use_DSC           : Boolean           := False;
      DSC_BPP           : Natural range 0 .. 24 := 0;
      DSC_Slices        : Natural range 0 .. 8  := 0;
      ODM_Segments      : ODM_Count         := 1;
      Requires_PHY_Link : Boolean           := False;
      DTO               : DTBCLK_DTO_Config;
      OTG               : OTG_Timing_Regs;
      HUBP              : HUBP_Surface_Regs;
   end record;

   --  Usable video payload bandwidth (Mbps) per HDMI 2.1 FRL rate after
   --  16b/18b + RS FEC + FRL framing overhead (~85% efficiency).
   function FRL_Video_Capacity_Mbps (Rate : Cat.FRL_Rate) return Unsigned_32 is
     (case Rate is
         when 0 => 0,
         when 1 => 7_600,   -- 3x3 Gbps = 9 Gbps
         when 2 => 15_300,  -- 3x6 Gbps = 18 Gbps
         when 3 => 20_400,  -- 4x6 Gbps = 24 Gbps
         when 4 => 27_200,  -- 4x8 Gbps = 32 Gbps
         when 5 => 34_000,  -- 4x10 Gbps = 40 Gbps
         when 6 => 40_800); -- 4x12 Gbps = 48 Gbps

   function FRL_Lane_Count (Rate : Cat.FRL_Rate) return Natural is
     (case Rate is
         when 0      => 0,
         when 1 .. 2 => 3,
         when 3 .. 6 => 4);

   function FRL_Per_Lane_Gbps (Rate : Cat.FRL_Rate) return Natural is
     (case Rate is
         when 0 => 0,
         when 1 => 3,
         when 2 => 6,
         when 3 => 6,
         when 4 => 8,
         when 5 => 10,
         when 6 => 12);

   function Horizontal_Total (T : EDID.Timing) return Positive is
     (Positive (T.Width) + Positive (T.Horizontal_Blank));

   function Vertical_Total (T : EDID.Timing) return Positive is
     (Positive (T.Height) + Positive (T.Vertical_Blank));

   function Valid_Digital_Timing (T : EDID.Timing) return Boolean is
     (T.Sync.Kind in EDID.Digital_Separate and then
      T.Horizontal_Front_Porch + T.Horizontal_Sync_Width <= T.Horizontal_Blank and then
      T.Vertical_Front_Porch + T.Vertical_Sync_Width <= T.Vertical_Blank);

   --  Exact refresh rate in millihertz (for CuBit.Output_Modes.List_Mode).
   function Refresh_Millihertz (T : EDID.Timing) return Unsigned_32;

   --  Build OPTC/OTG timing registers matching Linux optc1_program_timing,
   --  with proved round-trip active width and height decoding.
   function Build_OTG_Regs (T : EDID.Timing) return OTG_Timing_Regs
     with Pre  => Valid_Digital_Timing (T) and then
                  Horizontal_Total (T) <= 16_384 and then
                  Vertical_Total (T) <= 16_384,
          Post => Regs.Decode_Active_Span
                    (Build_OTG_Regs'Result.H_Blank, Build_OTG_Regs'Result.H_Total)
                    = Natural (T.Width) and then
                  Regs.Decode_Active_Span
                    (Build_OTG_Regs'Result.V_Blank, Build_OTG_Regs'Result.V_Total)
                    = Natural (T.Height);

   function Build_HUBP_Regs (Width, Height : Positive) return HUBP_Surface_Regs
     with Pre  => Width <= Max_Width_Px and then Height <= Max_Height_Px,
          Post => Build_HUBP_Regs'Result.Pitch_Pixels >= Width and then
                  Build_HUBP_Regs'Result.Pitch_Pixels mod 64 = 0 and then
                  Build_HUBP_Regs'Result.Pitch_Bytes = Build_HUBP_Regs'Result.Pitch_Pixels * 4;

   function Compute_DTBCLK_DTO
     (PixClk_kHz   : Unsigned_32;
      ODM_Segments : ODM_Count;
      Ref_kHz      : Unsigned_32 := Ref_DTBClk_kHz) return DTBCLK_DTO_Config
     with Pre  => Ref_kHz > 0,
          Post => Compute_DTBCLK_DTO'Result.Phase_kHz <= Compute_DTBCLK_DTO'Result.Modulo_kHz;

   --  Evaluate and plan a candidate EDID/DisplayID mode against DCN 3.1.5
   --  silicon limits, 32 MiB BAR0 VRAM scanout slot ceiling, and the monitor's
   --  advertised HDMI 2.1 FRL / DSC capabilities.
   function Plan_Mode
     (T                : EDID.Timing;
      HDMI             : Cat.Sink_Limits;
      Live_Width       : Natural := 0;
      Live_Height      : Natural := 0;
      Live_Clock_10kHz : Natural := 0) return Mode_Plan;

   --  Returns True when switching from Live to Plan only changes timing/geometry
   --  on the same pixel clock (no PHY/PLL link retrain required, safe to apply
   --  directly via double-buffered OTG_MASTER_UPDATE_LOCK).
   function Timing_Matches_Live_Link
     (Plan : Mode_Plan; Live_Clock_10kHz : Natural) return Boolean is
     (Plan.Verdict = Admitted and then not Plan.Requires_PHY_Link and then
      Live_Clock_10kHz > 0 and then
      Unsigned_32 (Live_Clock_10kHz) * 10 = Plan.PixClk_kHz);

   ---------------------------------------------------------------------------
   --  DCN 3.1.5 FreeSync / HDMI 2.1 VRR & LFC (RADEON-001.9)
   ---------------------------------------------------------------------------
   --  OTG0_OTG_V_TOTAL_CONTROL bit definitions (dcn_3_1_5_sh_mask.h):
   OTG_V_Total_Min_Sel_Bit        : constant Unsigned_32 := 16#0000_0001#;
   OTG_V_Total_Max_Sel_Bit        : constant Unsigned_32 := 16#0000_0002#;
   OTG_Force_Lock_On_Event_Bit    : constant Unsigned_32 := 16#0000_0010#;
   OTG_Set_V_Total_Min_Mask_Bit0  : constant Unsigned_32 := 16#0001_0000#;
   Max_VRR_V_Total_Reg            : constant Unsigned_32 := 16#0000_FFFF#;

   function Encode_OTG_V_Total_Control
     (VRR_Enabled         : Boolean;
      Force_Lock_On_Event : Boolean := True) return Unsigned_32 is
     (if not VRR_Enabled then 0
      else OTG_V_Total_Min_Sel_Bit
           or OTG_V_Total_Max_Sel_Bit
           or OTG_Set_V_Total_Min_Mask_Bit0
           or (if Force_Lock_On_Event then OTG_Force_Lock_On_Event_Bit else 0));

   type VRR_Plan is record
      Supported           : Boolean        := False;
      FreeSync            : Boolean        := False;
      LFC_Capable         : Boolean        := False;
      Min_Hz              : Cat.Refresh_Hz := 0;
      Max_Hz              : Cat.Refresh_Hz := 0;
      V_Total_Min_Reg     : Unsigned_32    := 0;
      V_Total_Max_Reg     : Unsigned_32    := 0;
      V_Total_Control_Reg : Unsigned_32    := 0;
   end record;

   --  Compute bounded DCN 3.1.5 OTG V_TOTAL_MIN / V_TOTAL_MAX / V_TOTAL_CONTROL
   --  values for a live mode + EDID sink limits. Guarantees V_Total_Max_Reg >=
   --  V_Total_Min_Reg and V_Total_Max_Reg <= 65535 whenever Supported = True.
   function Compute_VRR_Plan
     (Nominal_V_Total     : Positive;
      Nominal_Refresh_mHz : Unsigned_32;
      Sink                : Cat.Sink_Limits) return VRR_Plan
     with Pre  => Nominal_V_Total <= 16_384,
          Post => (if Compute_VRR_Plan'Result.Supported then
                     Compute_VRR_Plan'Result.Min_Hz > 0
                     and then Compute_VRR_Plan'Result.Max_Hz > Compute_VRR_Plan'Result.Min_Hz
                     and then Compute_VRR_Plan'Result.V_Total_Max_Reg
                              >= Compute_VRR_Plan'Result.V_Total_Min_Reg
                     and then Compute_VRR_Plan'Result.V_Total_Max_Reg <= Max_VRR_V_Total_Reg
                     and then Compute_VRR_Plan'Result.V_Total_Control_Reg /= 0
                   else
                     Compute_VRR_Plan'Result.V_Total_Control_Reg = 0);

   --  Low Framerate Compensation (LFC) frame-repeat multiplier: returns 1 when
   --  Target_Frame_Us is inside the panel's native VRR window, or 2 .. 8 so
   --  the panel refreshes within [Min_Hz, Max_Hz] during slow frames.
   function Compute_LFC_Multiplier
     (Target_Frame_Us : Unsigned_64;
      Min_Hz          : Positive;
      Max_Hz          : Positive) return Positive
     with Pre  => Min_Hz <= 1_023 and then Max_Hz <= 1_023 and then Max_Hz >= Min_Hz,
          Post => Compute_LFC_Multiplier'Result in 1 .. 8;

   --  9 x 32-bit VPG0 Generic InfoFrame words (word 0 = HB0..HB3, words 1..8 = SB0..SB31).
   type HDMI_InfoFrame_Words is array (0 .. 8) of Unsigned_32;

   --  Build the standard AMD FreeSync v1 Vendor-Specific SPD InfoFrame (HDMI):
   --  HB0=0x83 (SPD), HB1=0x01, HB2=0x08, SB1..3=OUI 0x00001A, SB6=flags,
   --  SB7=Min_Hz, SB8=Max_Hz, SB0=two's-complement checksum (Linux freesync.c).
   function Build_FreeSync_SPD_InfoFrame
     (Min_Hz    : Cat.Refresh_Hz;
      Max_Hz    : Cat.Refresh_Hz;
      Supported : Boolean := True;
      Enabled   : Boolean := True;
      Active    : Boolean := True) return HDMI_InfoFrame_Words
     with Pre  => Min_Hz <= 255 and then Max_Hz <= 255,
          Post => (Build_FreeSync_SPD_InfoFrame'Result (0) and 16#00FF_FFFF#) = 16#0008_0183#;

   ---------------------------------------------------------------------------
   --  Live Pipe Snapshot & Modeset Rollback State Machine
   ---------------------------------------------------------------------------
   type Pipe_Snapshot is record
      Valid           : Boolean := False;
      Pipe            : Regs.Pipe_Index := 0;
      Width           : Positive := 1;
      Height          : Positive := 1;
      Pitch_Bytes     : Positive := 4;
      OTG             : OTG_Timing_Regs;
      V_Total_Control : Unsigned_32 := 0;
      HUBP_Pitch      : Unsigned_32 := 0;
      HUBP_Start      : Unsigned_32 := 0;
      HUBP_Dim        : Unsigned_32 := 0;
   end record;

   type Modeset_Phase is
     (Idle,
      Applying,
      Verifying_Latch,
      Committed,
      Rolled_Back);

   type Modeset_Tracker is record
      Phase          : Modeset_Phase := Idle;
      Saved          : Pipe_Snapshot;
      Start_Frame    : Unsigned_32   := 0;
      Attempts       : Unsigned_64   := 0;
      Commits        : Unsigned_64   := 0;
      Rollbacks      : Unsigned_64   := 0;
   end record;

   procedure Begin_Modeset
     (T           : in out Modeset_Tracker;
      Snapshot    : Pipe_Snapshot;
      Frame_Count : Unsigned_32)
     with Pre  => Snapshot.Valid,
          Post => T.Phase = Applying and then T.Saved = Snapshot;

   procedure Enter_Verify (T : in out Modeset_Tracker)
     with Pre  => T.Phase = Applying,
          Post => T.Phase = Verifying_Latch;

   --  Check whether OTG_UPDATE_PENDING cleared and OTG_FRAME_COUNT advanced.
   procedure Check_Verify
     (T              : in out Modeset_Tracker;
      Double_Buf_Reg : Unsigned_32;
      Frame_Count    : Unsigned_32;
      Timed_Out      : Boolean;
      Should_Rollback : out Boolean)
     with Pre => T.Phase = Verifying_Latch;

   procedure Mark_Rolled_Back (T : in out Modeset_Tracker)
     with Pre  => T.Phase in Applying | Verifying_Latch,
          Post => T.Phase = Rolled_Back;
end Radeon_GPU_DCN315_Modeset;
