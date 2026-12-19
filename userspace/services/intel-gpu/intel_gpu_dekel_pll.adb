package body Intel_GPU_Dekel_PLL with SPARK_Mode is
   function Compute_HDMI
     (Clock_kHz : HDMI_Clock_kHz;
      Ref       : Crystal_kHz) return Compute_Result
   is
      type Div1_Array is array (1 .. 4) of Positive range 2 .. 7;
      Div1_Vals : constant Div1_Array := [7, 5, 3, 2];
      DCO_Min   : constant Unsigned_64 := 7_992_000;
      DCO_Max   : constant Unsigned_64 := 10_000_000;

      Found_Div : Boolean := False;
      Best_DCO  : Unsigned_64 := 0;
      Best_D1   : Positive range 2 .. 7 := 2;
      Best_D2   : Positive range 1 .. 10 := 1;
   begin
      for I in Div1_Vals'Range loop
         declare
            D1 : constant Positive range 2 .. 7 := Div1_Vals (I);
         begin
            for D2 in reverse 1 .. 10 loop
               declare
                  DCO : constant Unsigned_64 :=
                    Unsigned_64 (D1) * Unsigned_64 (D2) * Unsigned_64 (Clock_kHz) * 5;
               begin
                  if DCO >= DCO_Min and then DCO <= DCO_Max then
                     Found_Div := True;
                     Best_DCO  := DCO;
                     Best_D1   := D1;
                     Best_D2   := D2;
                     exit;
                  end if;
               end;
            end loop;
         end;
         exit when Found_Div;
      end loop;

      if not Found_Div then
         return (Found => False);
      end if;

      declare
         Ref_kHz        : constant Unsigned_64 := Unsigned_64 (kHz (Ref));
         M1_Div         : constant Unsigned_64 := 2;
         Denom          : constant Unsigned_64 := Ref_kHz * M1_Div;
         M2_Int         : constant Unsigned_64 := Best_DCO / Denom;
         M2_Rem         : constant Unsigned_64 := Best_DCO mod Denom;
         M2_Frac        : Unsigned_64;
         Iref_Ndiv      : Unsigned_32;
         Iref_Trim      : Unsigned_32;
         TDC_Target_Cnt : Unsigned_32;
         Feed_Fw_Gain   : Unsigned_32;
         Prop_Coeff     : Unsigned_32;
         Int_Coeff      : Unsigned_32;
         A_Divratio     : constant Unsigned_32 := 5;
         Tlinedrv       : constant Unsigned_32 := (if Best_D2 >= 2 then 1 else 0);
         Input_Sel      : constant Unsigned_32 := 1; -- HDMI
         Hsdiv_Bits     : constant Unsigned_32 :=
           (case Best_D1 is
              when 2 => Shift_Left (Unsigned_32'(0), 12),
              when 3 => Shift_Left (Unsigned_32'(1), 12),
              when 5 => Shift_Left (Unsigned_32'(2), 12),
              when others => Shift_Left (Unsigned_32'(3), 12));
      begin
         if M2_Int > 255 then
            return (Found => False);
         end if;

         --  M2_Rem < Denom <= 76_800, so M2_Rem * 2**22 fits comfortably in Unsigned_64
         --  and M2_Frac < 2**22 = 16#40_0000#.
         pragma Assert (M2_Rem < Denom);
         pragma Assert (M2_Rem * 4_194_304 < Denom * 4_194_304);
         M2_Frac := (M2_Rem * 4_194_304) / Denom;
         pragma Assert (M2_Frac < 4_194_304);

         case Ref is
            when Ref_19_200 =>
               Iref_Ndiv := 1;
               Iref_Trim := 28;
            when Ref_24_000 =>
               Iref_Ndiv := 1;
               Iref_Trim := 25;
            when Ref_38_400 =>
               Iref_Ndiv := 2;
               Iref_Trim := 28;
         end case;

         --  tdc_targetcnt = (2 * 1000 * 100000 * 10 / (132 * refclk_khz) + 5) / 10
         --  For 19.2 / 24.0 / 38.4 MHz this evaluates to 79 / 63 / 39 (all <= 255).
         TDC_Target_Cnt :=
           Unsigned_32 ((2_000_000_000 / (132 * Ref_kHz) + 5) / 10);

         --  feedfwgain = (m2div_rem > 0) ? m1div * 100_000_000 / (dco_khz * 3 / 10) : 0
         --  For DCO in 7_992_000 .. 10_000_000 this is in 66 .. 83 (all <= 255).
         if M2_Rem > 0 then
            Feed_Fw_Gain := Unsigned_32 ((M1_Div * 100_000_000) / ((Best_DCO * 3) / 10));
         else
            Feed_Fw_Gain := 0;
         end if;

         if Best_DCO >= 9_000_000 then
            Prop_Coeff := 5;
            Int_Coeff  := 10;
         else
            Prop_Coeff := 4;
            Int_Coeff  := 8;
         end if;

         return
           (Found => True,
            Value =>
              (Refclkin_Ctl   => Shift_Left (Unsigned_32'(1), 8),
               Coreclkctl1    => Shift_Left (A_Divratio, 8),
               Hsclkctl       =>
                 Shift_Left (Input_Sel, 16)
                 or Shift_Left (Tlinedrv, 14)
                 or Hsdiv_Bits
                 or Shift_Left (Unsigned_32 (Best_D2), 8),
               PLL_Div0       =>
                 Shift_Left (Int_Coeff, 16)
                 or Shift_Left (Prop_Coeff, 12)
                 or Shift_Left (Unsigned_32 (M1_Div), 8)
                 or Unsigned_32 (M2_Int),
               PLL_Div1       =>
                 Shift_Left (Iref_Trim, 16)
                 or TDC_Target_Cnt,
               PLL_SSC        =>
                 Shift_Left (Iref_Ndiv, 29)
                 or Shift_Left (Unsigned_32'(4), 11), -- ssc_steplog = 4, ssc disabled
               PLL_Bias       =>
                 (if M2_Frac > 0 then Shift_Left (Unsigned_32'(1), 30) else 0)
                 or Shift_Left (Unsigned_32 (M2_Frac), 8),
               PLL_TDC_Coldst => Feed_Fw_Gain,
               DCO_kHz        => Unsigned_32 (Best_DCO),
               Div1           => Best_D1,
               Div2           => Best_D2));
      end;
   end Compute_HDMI;
end Intel_GPU_Dekel_PLL;
