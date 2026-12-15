------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK implementation of DCN 3.1.5 HDMI 2.1 (TMDS/FRL + DSC 1.2a) modeset
--  planning, OPTC/HUBP/DCCG register synthesis, and snapshot/rollback tracking.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_DCN315_Modeset with SPARK_Mode is
   function Refresh_Millihertz (T : EDID.Timing) return Unsigned_32 is
      Val : constant Unsigned_64 := EDID.Refresh_Millihertz (T);
   begin
      if Val > Unsigned_64 (Unsigned_32'Last) then
         return Unsigned_32'Last;
      end if;
      return Unsigned_32 (Val);
   end Refresh_Millihertz;

   function Pack_Blank_Word (Blank_Start, Blank_End : Natural) return Unsigned_32
     with Pre  => Blank_Start <= 16#7FFF# and then Blank_End <= 16#7FFF#,
          Post => Natural (Pack_Blank_Word'Result mod 32_768) = Blank_Start and then
                  Natural ((Pack_Blank_Word'Result / 65_536) mod 32_768) = Blank_End;

   function Pack_Blank_Word (Blank_Start, Blank_End : Natural) return Unsigned_32 is
      Lo     : constant Unsigned_32 := Unsigned_32 (Blank_Start);
      Hi     : constant Unsigned_32 := Unsigned_32 (Blank_End);
      Res    : constant Unsigned_32 := Lo + Hi * 65_536;
      Lo_Out : constant Unsigned_32 := Res mod 32_768;
      Hi_Out : constant Unsigned_32 := (Res / 65_536) mod 32_768;
   begin
      pragma Assert (Lo_Out = Lo);
      pragma Assert (Hi_Out = Hi);
      pragma Assert (Natural (Lo_Out) = Natural (Lo));
      pragma Assert (Natural (Hi_Out) = Natural (Hi));
      pragma Assert (Natural (Lo) = Blank_Start);
      pragma Assert (Natural (Hi) = Blank_End);
      return Res;
   end Pack_Blank_Word;

   function Build_OTG_Regs (T : EDID.Timing) return OTG_Timing_Regs is
      HTot          : constant Natural := Horizontal_Total (T);
      VTot          : constant Natural := Vertical_Total (T);
      H_Blank_Start : constant Natural := HTot - Natural (T.Horizontal_Front_Porch);
      H_Blank_End   : constant Natural := H_Blank_Start - Natural (T.Width);
      V_Blank_Start : constant Natural := VTot - Natural (T.Vertical_Front_Porch);
      V_Blank_End   : constant Natural := V_Blank_Start - Natural (T.Height);
      V_Tot_Reg     : constant Unsigned_32 := Unsigned_32 (VTot - 1);
      H_Blank_Word  : constant Unsigned_32 := Pack_Blank_Word (H_Blank_Start, H_Blank_End);
      V_Blank_Word  : constant Unsigned_32 := Pack_Blank_Word (V_Blank_Start, V_Blank_End);
      Result        : constant OTG_Timing_Regs :=
        (H_Total     => Unsigned_32 (HTot - 1),
         H_Blank     => H_Blank_Word,
         H_Sync      => Shift_Left (Unsigned_32 (T.Horizontal_Sync_Width), 16),
         H_Sync_Cntl => (if T.Sync.Horizontal_Positive then 0 else 1),
         V_Total     => V_Tot_Reg,
         V_Total_Min => V_Tot_Reg,
         V_Total_Max => V_Tot_Reg,
         V_Blank     => V_Blank_Word,
         V_Sync      => Shift_Left (Unsigned_32 (T.Vertical_Sync_Width), 16),
         V_Sync_Cntl => (if T.Sync.Vertical_Positive then 0 else 1));
   begin
      pragma Assert (H_Blank_Start > H_Blank_End);
      pragma Assert (V_Blank_Start > V_Blank_End);
      pragma Assert (Regs.Decode_Active_Span (H_Blank_Word, Result.H_Total) = Natural (T.Width));
      pragma Assert (Regs.Decode_Active_Span (V_Blank_Word, Result.V_Total) = Natural (T.Height));
      return Result;
   end Build_OTG_Regs;

   function Build_HUBP_Regs (Width, Height : Positive) return HUBP_Surface_Regs is
      Aligned_Px : constant Positive := ((Width + 63) / 64) * 64;
      Pitch_B    : constant Positive := Aligned_Px * 4;
      Frame_B    : constant Unsigned_64 :=
        Unsigned_64 (Pitch_B) * Unsigned_64 (Height);
   begin
      return
        (Pitch_Pixels   => Aligned_Px,
         Pitch_Bytes    => Pitch_B,
         Frame_Bytes    => Frame_B,
         Pitch_Reg      => Unsigned_32 (Aligned_Px - 1),
         Viewport_Start => 0,
         Viewport_Dim   => Unsigned_32 (Width)
                           or Shift_Left (Unsigned_32 (Height), 16));
   end Build_HUBP_Regs;

   function Compute_DTBCLK_DTO
     (PixClk_kHz   : Unsigned_32;
      ODM_Segments : ODM_Count;
      Ref_kHz      : Unsigned_32 := Ref_DTBClk_kHz) return DTBCLK_DTO_Config
   is
      Div_Code : constant Unsigned_32 :=
        (case ODM_Segments is
            when 1 => 8,
            when 2 => 4,
            when 4 => 2);
      Req_kHz : constant Unsigned_32 := PixClk_kHz / Unsigned_32 (ODM_Segments);
   begin
      return
        (Div_Code   => Div_Code,
         Phase_kHz  => Unsigned_32'Min (Req_kHz, Ref_kHz),
         Modulo_kHz => Ref_kHz);
   end Compute_DTBCLK_DTO;

   function Find_Min_FRL_Rate
     (Needed_Mbps : Unsigned_32; Max_Rate : Cat.FRL_Rate) return Cat.FRL_Rate
   is
   begin
      if Max_Rate = 0 then
         return 0;
      end if;
      for R in Cat.FRL_Rate range 1 .. Max_Rate loop
         if FRL_Video_Capacity_Mbps (R) >= Needed_Mbps then
            return R;
         end if;
      end loop;
      return 0;
   end Find_Min_FRL_Rate;

   function Plan_Mode
     (T                : EDID.Timing;
      HDMI             : Cat.Sink_Limits;
      Live_Width       : Natural := 0;
      Live_Height      : Natural := 0;
      Live_Clock_10kHz : Natural := 0) return Mode_Plan
   is
      Plan : Mode_Plan;
   begin
      if not Valid_Digital_Timing (T)
        or else Horizontal_Total (T) > 16_384
        or else Vertical_Total (T) > 16_384
      then
         Plan.Verdict := Invalid_Timing;
         return Plan;
      end if;

      if T.Width > Max_Width_Px or else T.Height > Max_Height_Px then
         Plan.Verdict := Frame_Too_Large;
         return Plan;
      end if;

      Plan.PixClk_kHz    := Unsigned_32 (T.Clock) * 10;
      Plan.Refresh_mHz   := Refresh_Millihertz (T);
      --  8 bpc RGB 4:4:4 = 24 bits/pixel => Mbps = PixClk_kHz * 24 / 1000.
      Plan.Raw_Link_Mbps := Unsigned_32
        ((Unsigned_64 (Plan.PixClk_kHz) * 24 + 999) / 1_000);
      Plan.HUBP          := Build_HUBP_Regs (Positive (T.Width), Positive (T.Height));
      Plan.OTG           := Build_OTG_Regs (T);

      if Plan.HUBP.Frame_Bytes > FQ.Slot_Stride_Bytes then
         Plan.Verdict := Frame_Too_Large;
         return Plan;
      end if;

      if Plan.PixClk_kHz <= Max_TMDS_kHz then
         --  Fits HDMI 1.4 / 2.0b TMDS (uncompressed 8 bpc RGB 4:4:4).
         Plan.Transport        := HDMI_TMDS;
         Plan.Effective_Mbps   := Plan.Raw_Link_Mbps;
         Plan.TMDS_Scrambling  := Plan.PixClk_kHz > Scramble_TMDS_kHz;
         Plan.SCDC_TMDS_Config := (if Plan.TMDS_Scrambling then 16#03# else 16#00#);
         Plan.ODM_Segments     := 1;
         Plan.DTO              := Compute_DTBCLK_DTO (Plan.PixClk_kHz, 1);
         Plan.Verdict          := Admitted;
      else
         --  Exceeds 600 MHz TMDS ceiling: requires HDMI 2.1 FRL (+ DSC if > FRL6).
         declare
            Max_R    : constant Cat.FRL_Rate := HDMI.Max_FRL_Rate;
            Rate_Raw : constant Cat.FRL_Rate := Find_Min_FRL_Rate (Plan.Raw_Link_Mbps, Max_R);
         begin
            if Max_R = 0 then
               Plan.Verdict := Needs_FRL_Or_DSC;
               return Plan;
            end if;

            Plan.Transport    := HDMI_FRL;
            Plan.ODM_Segments :=
              (if Plan.PixClk_kHz > Max_Single_Pipe_kHz then 2 else 1);

            if Rate_Raw > 0 then
               --  Fits uncompressed HDMI 2.1 FRL (e.g. 1440p@240Hz on FRL4, 4K@144Hz on FRL5).
               Plan.FRL_Rate       := Rate_Raw;
               Plan.FRL_Lanes      := FRL_Lane_Count (Rate_Raw);
               Plan.FRL_Lane_Gbps  := FRL_Per_Lane_Gbps (Rate_Raw);
               Plan.Effective_Mbps := Plan.Raw_Link_Mbps;
               Plan.Use_DSC        := False;
               Plan.DTO            := Compute_DTBCLK_DTO (Plan.PixClk_kHz, Plan.ODM_Segments);
               Plan.Verdict        := Admitted;
            elsif HDMI.DSC_1p2 then
               --  Try visually-lossless 12 bpp DSC 1.2a first, then 8 bpp DSC 1.2a.
               declare
                  Mbps_12 : constant Unsigned_32 := Unsigned_32
                    ((Unsigned_64 (Plan.PixClk_kHz) * 12 + 999) / 1_000);
                  Mbps_8  : constant Unsigned_32 := Unsigned_32
                    ((Unsigned_64 (Plan.PixClk_kHz) * 8 + 999) / 1_000);
                  Rate_12 : constant Cat.FRL_Rate := Find_Min_FRL_Rate (Mbps_12, Max_R);
                  Rate_8  : constant Cat.FRL_Rate := Find_Min_FRL_Rate (Mbps_8, Max_R);
                  Slices  : constant Natural :=
                    (if Natural (T.Width) >= 3_840 then 4
                     elsif Natural (T.Width) >= 1_920 then 2
                     else 1);
               begin
                  if Rate_12 > 0 then
                     Plan.FRL_Rate       := Rate_12;
                     Plan.FRL_Lanes      := FRL_Lane_Count (Rate_12);
                     Plan.FRL_Lane_Gbps  := FRL_Per_Lane_Gbps (Rate_12);
                     Plan.Use_DSC        := True;
                     Plan.DSC_BPP        := 12;
                     Plan.DSC_Slices     := Slices;
                     Plan.Effective_Mbps := Mbps_12;
                     Plan.DTO            := Compute_DTBCLK_DTO (Plan.PixClk_kHz, Plan.ODM_Segments);
                     Plan.Verdict        := Admitted;
                  elsif Rate_8 > 0 then
                     Plan.FRL_Rate       := Rate_8;
                     Plan.FRL_Lanes      := FRL_Lane_Count (Rate_8);
                     Plan.FRL_Lane_Gbps  := FRL_Per_Lane_Gbps (Rate_8);
                     Plan.Use_DSC        := True;
                     Plan.DSC_BPP        := 8;
                     Plan.DSC_Slices     := Slices;
                     Plan.Effective_Mbps := Mbps_8;
                     Plan.DTO            := Compute_DTBCLK_DTO (Plan.PixClk_kHz, Plan.ODM_Segments);
                     Plan.Verdict        := Admitted;
                  else
                     Plan.Verdict := Clock_Too_High;
                     return Plan;
                  end if;
               end;
            else
               Plan.Verdict := Needs_DSC;
               return Plan;
            end if;
         end;
      end if;

      --  Check whether switching to this mode requires PHY/PLL link retraining
      --  (either pixel clock or active geometry differs from live firmware link).
      Plan.Requires_PHY_Link :=
        not (Live_Clock_10kHz > 0
             and then Live_Width = Natural (T.Width)
             and then Live_Height = Natural (T.Height)
             and then Live_Clock_10kHz = Natural (T.Clock));
      return Plan;
   end Plan_Mode;

   procedure Begin_Modeset
     (T           : in out Modeset_Tracker;
      Snapshot    : Pipe_Snapshot;
      Frame_Count : Unsigned_32)
   is
   begin
      T.Saved       := Snapshot;
      T.Start_Frame := Frame_Count;
      T.Phase       := Applying;
      if T.Attempts < Unsigned_64'Last then
         T.Attempts := T.Attempts + 1;
      end if;
   end Begin_Modeset;

   procedure Enter_Verify (T : in out Modeset_Tracker) is
   begin
      T.Phase := Verifying_Latch;
   end Enter_Verify;

   procedure Check_Verify
     (T               : in out Modeset_Tracker;
      Double_Buf_Reg  : Unsigned_32;
      Frame_Count     : Unsigned_32;
      Timed_Out       : Boolean;
      Should_Rollback : out Boolean)
   is
      Pending : constant Boolean := (Double_Buf_Reg and OTG_UPDATE_PENDING_BIT) /= 0;
   begin
      Should_Rollback := False;
      if not Pending and then Frame_Count /= T.Start_Frame then
         T.Phase := Committed;
         if T.Commits < Unsigned_64'Last then
            T.Commits := T.Commits + 1;
         end if;
      elsif Timed_Out then
         Should_Rollback := True;
      end if;
   end Check_Verify;

   procedure Mark_Rolled_Back (T : in out Modeset_Tracker) is
   begin
      T.Phase := Rolled_Back;
      if T.Rollbacks < Unsigned_64'Last then
         T.Rollbacks := T.Rollbacks + 1;
      end if;
   end Mark_Rolled_Back;

   procedure Begin_FRL_Training
     (State : out FRL_Train_State;
      Rate  : Cat.FRL_Rate)
   is
   begin
      State :=
        (Phase        => FRL_Wait_Ready,
         Target_Rate  => Rate,
         Target_Lanes => FRL_Lane_Count (Rate),
         Attempts     => 0);
   end Begin_FRL_Training;

   function Compute_VRR_Plan
     (Nominal_V_Total     : Positive;
      Nominal_Refresh_mHz : Unsigned_32;
      Sink                : Cat.Sink_Limits) return VRR_Plan
   is
      Result     : VRR_Plan;
      Nominal_Hz : Natural;
      Eff_Min    : Natural;
      Eff_Max    : Natural;
      VT_Min     : constant Unsigned_32 := Unsigned_32 (Nominal_V_Total - 1);
      VT_Max_U64 : Unsigned_64;
      VT_Max     : Unsigned_32;
   begin
      if not Sink.VRR_Supported or else Nominal_Refresh_mHz < 24_000 then
         return Result;
      end if;

      Nominal_Hz :=
        Natural (Unsigned_32'Min ((Nominal_Refresh_mHz + 500) / 1_000, Unsigned_32 (Cat.Refresh_Hz'Last)));
      Eff_Min    := Sink.VRR_Min_Hz;
      Eff_Max    := (if Sink.VRR_Max_Hz > 0 then Sink.VRR_Max_Hz else Nominal_Hz);
      if Eff_Max > Nominal_Hz then
         Eff_Max := Nominal_Hz;
      end if;

      --  Require a genuine adaptive window (>= 24 Hz floor and Max > Min).
      if Eff_Min < 24 or else Eff_Max <= Eff_Min then
         return Result;
      end if;

      --  V_TOTAL_MAX = floor(Nominal_V_Total * Nominal_Refresh_mHz / (Eff_Min * 1000)) - 1,
      --  clamped safely to [VT_Min, Max_VRR_V_Total_Reg].
      VT_Max_U64 :=
        (Unsigned_64 (Nominal_V_Total) * Unsigned_64 (Nominal_Refresh_mHz))
        / (Unsigned_64 (Eff_Min) * 1_000);
      if VT_Max_U64 <= Unsigned_64 (VT_Min) + 1 then
         VT_Max := VT_Min;
      elsif VT_Max_U64 - 1 > Unsigned_64 (Max_VRR_V_Total_Reg) then
         VT_Max := Max_VRR_V_Total_Reg;
      else
         VT_Max := Unsigned_32 (VT_Max_U64 - 1);
      end if;

      Result :=
        (Supported           => True,
         FreeSync            => Sink.FreeSync_Supported,
         LFC_Capable         => Eff_Max >= 2 * Eff_Min,
         Min_Hz              => Eff_Min,
         Max_Hz              => Eff_Max,
         V_Total_Min_Reg     => VT_Min,
         V_Total_Max_Reg     => VT_Max,
         V_Total_Control_Reg => Encode_OTG_V_Total_Control (True, Force_Lock_On_Event => True));
      return Result;
   end Compute_VRR_Plan;

   function Compute_LFC_Multiplier
     (Target_Frame_Us : Unsigned_64;
      Min_Hz          : Positive;
      Max_Hz          : Positive) return Positive
   is
      Max_Period_Us : constant Unsigned_64 := 1_000_000 / Unsigned_64 (Min_Hz);
      Min_Period_Us : constant Unsigned_64 := 1_000_000 / Unsigned_64 (Max_Hz);
   begin
      if Target_Frame_Us <= Max_Period_Us or else Max_Hz < 2 * Min_Hz then
         return 1;
      end if;
      for Mult in Positive range 2 .. 8 loop
         declare
            Sub_Period : constant Unsigned_64 := Target_Frame_Us / Unsigned_64 (Mult);
         begin
            if Sub_Period <= Max_Period_Us and then Sub_Period >= Min_Period_Us then
               return Mult;
            end if;
         end;
      end loop;
      return 2;
   end Compute_LFC_Multiplier;

   function Build_FreeSync_SPD_InfoFrame
     (Min_Hz    : Cat.Refresh_Hz;
      Max_Hz    : Cat.Refresh_Hz;
      Supported : Boolean := True;
      Enabled   : Boolean := True;
      Active    : Boolean := True) return HDMI_InfoFrame_Words
   is
      HB0   : constant Unsigned_8 := 16#83#; -- HDMI SPD InfoFrame
      HB1   : constant Unsigned_8 := 16#01#; -- Version 1
      HB2   : constant Unsigned_8 := 16#08#; -- Payload length = 8 bytes (PB1..PB8)
      Flags : Unsigned_8 := 0;
      SB1   : constant Unsigned_8 := 16#1A#; -- AMD IEEE OUI 0x00001A LSB
      SB7   : constant Unsigned_8 := Unsigned_8 (Min_Hz);
      SB8   : constant Unsigned_8 := Unsigned_8 (Max_Hz);
      Sum   : Unsigned_8;
      SB0   : Unsigned_8;
      W     : HDMI_InfoFrame_Words := [others => 0];
   begin
      if Supported then
         Flags := Flags or 16#01#;
      end if;
      if Enabled then
         Flags := Flags or 16#02#;
      end if;
      if Active then
         Flags := Flags or 16#04#;
      end if;
      Sum := HB0 + HB1 + HB2 + SB1 + Flags + SB7 + SB8;
      SB0 := 0 - Sum; -- modulo-256 two's complement so total sum mod 256 = 0
      W (0) := Unsigned_32 (HB0)
        or Shift_Left (Unsigned_32 (HB1), 8)
        or Shift_Left (Unsigned_32 (HB2), 16);
      --  SB0..SB3: checksum, OUI 0x1A, 0x00, 0x00
      W (1) := Unsigned_32 (SB0) or Shift_Left (Unsigned_32 (SB1), 8);
      --  SB4..SB7: reserved(0), reserved(0), Flags, Min_Hz
      W (2) := Shift_Left (Unsigned_32 (Flags), 16)
        or Shift_Left (Unsigned_32 (SB7), 24);
      --  SB8..SB11: Max_Hz, 0, 0, 0
      W (3) := Unsigned_32 (SB8);
      return W;
   end Build_FreeSync_SPD_InfoFrame;

   procedure Step_FRL_Training
     (State      : in out FRL_Train_State;
      Status0    : Unsigned_8;
      Update0    : Unsigned_8;
      Timed_Out  : Boolean;
      Write_Cfg1 : out Boolean;
      Clear_Upd0 : out Boolean)
   is
   begin
      Write_Cfg1 := False;
      Clear_Upd0 := False;
      if Timed_Out then
         State.Phase := FRL_Failed;
         return;
      end if;
      if State.Attempts < Natural'Last then
         State.Attempts := State.Attempts + 1;
      end if;
      case State.Phase is
         when FRL_Wait_Ready =>
            if (Status0 and SCDC_Status_FLT_Ready_Bit) /= 0 then
               State.Phase := FRL_Configure_Rate;
               Write_Cfg1  := True;
            end if;
         when FRL_Configure_Rate =>
            State.Phase := FRL_Wait_Lock;
         when FRL_Wait_Lock =>
            if SCDC_Lanes_Locked (Status0, State.Target_Lanes) then
               State.Phase := FRL_Wait_Start;
               Clear_Upd0  := (Update0 and SCDC_Update_FLT_Update_Bit) /= 0;
            elsif (Update0 and SCDC_Update_FLT_Update_Bit) /= 0 then
               Clear_Upd0 := True;
            end if;
         when FRL_Wait_Start =>
            if (Update0 and SCDC_Update_FRL_Start_Bit) /= 0 then
               Clear_Upd0  := True;
               State.Phase := FRL_Trained;
            end if;
         when FRL_Idle | FRL_Trained | FRL_Failed =>
            null;
      end case;
   end Step_FRL_Training;
end Radeon_GPU_DCN315_Modeset;
