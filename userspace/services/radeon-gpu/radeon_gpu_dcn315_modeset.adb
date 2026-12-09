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
end Radeon_GPU_DCN315_Modeset;
