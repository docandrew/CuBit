------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Implementation of SPARK-proved low-power protection policy, charge-based
--  CPU profile step-up ladder, and config parsers.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Power_Protection_Policy with SPARK_Mode => On is

   function Min_Profile (A, B : ABI.CPU_Profile) return ABI.CPU_Profile is
     (if Profile_Rank (A) <= Profile_Rank (B) then A else B);

   function Evaluate
     (Policy            : Protection_Policy;
      Preferred_Profile : ABI.CPU_Profile;
      Summary           : PS.Summary) return Policy_Verdict
   is
      Verdict : Policy_Verdict :=
        (Desired_Profile  => Preferred_Profile,
         Profile_Override => False,
         Reason           => Preferred,
         Trigger_Shutdown => False);
      Threshold_Per_Mille : constant Unsigned_32 := Unsigned_32 (Policy.Low_Percent) * 10;
   begin
      if Policy.Auto_Efficiency_On_Battery then
         if Summary.Runs_On = PS.Battery then
            Verdict.Desired_Profile  := ABI.Efficiency;
            Verdict.Profile_Override := Preferred_Profile /= ABI.Efficiency;
            Verdict.Reason           :=
              (if Verdict.Profile_Override then On_Battery_Efficiency else Preferred);
         elsif Summary.Runs_On = PS.Mains
           and then Summary.Batteries > 0
           and then Summary.Charge.Known
           and then Summary.State /= PS.Full
         then
            declare
               Charge_Pct : constant Charge_Percent :=
                 Charge_Percent (Summary.Charge.Value / 10);
               Perf_Threshold : constant Charge_Percent :=
                 Charge_Percent'Max (Policy.Balanced_Percent, Policy.Performance_Percent);
               Allowed : constant ABI.CPU_Profile :=
                 (if Charge_Pct >= Perf_Threshold then ABI.Performance
                  elsif Charge_Pct >= Policy.Balanced_Percent then ABI.Balanced
                  else ABI.Efficiency);
               Chosen : constant ABI.CPU_Profile := Min_Profile (Preferred_Profile, Allowed);
            begin
               Verdict.Desired_Profile  := Chosen;
               Verdict.Profile_Override := Chosen /= Preferred_Profile;
               Verdict.Reason           :=
                 (if Verdict.Profile_Override then Charging_Step_Up else Preferred);
            end;
         end if;
      end if;

      if Policy.Enabled
        and then Summary.Runs_On = PS.Battery
        and then Summary.State = PS.Discharging
      then
         if Summary.Low = PS.Set then
            Verdict.Trigger_Shutdown := True;
         elsif Summary.Fresh = PS.Fresh
           and then Summary.Charge.Known
           and then Summary.Charge.Value <= Threshold_Per_Mille
         then
            Verdict.Trigger_Shutdown := True;
         end if;
      end if;

      return Verdict;
   end Evaluate;

   function Parse_Profile
     (Text : String; Default : ABI.CPU_Profile := ABI.Balanced) return ABI.CPU_Profile
   is
   begin
      if Text = "efficiency" or else Text = "Efficiency" or else Text = "EFFICIENCY" then
         return ABI.Efficiency;
      elsif Text = "balanced" or else Text = "Balanced" or else Text = "BALANCED" then
         return ABI.Balanced;
      elsif Text = "performance" or else Text = "Performance" or else Text = "PERFORMANCE" then
         return ABI.Performance;
      else
         return Default;
      end if;
   end Parse_Profile;

   function Parse_Boolean
     (Text : String; Default : Boolean := False) return Boolean
   is
   begin
      if Text = "true" or else Text = "True" or else Text = "TRUE"
        or else Text = "1" or else Text = "yes" or else Text = "on"
      then
         return True;
      elsif Text = "false" or else Text = "False" or else Text = "FALSE"
        or else Text = "0" or else Text = "no" or else Text = "off"
      then
         return False;
      else
         return Default;
      end if;
   end Parse_Boolean;

   function Parse_Threshold
     (Text : String; Default : Threshold_Percent := Default_Low_Percent) return Threshold_Percent
   is
      Acc : Natural := 0;
   begin
      if Text'Length = 0 or else Text'Length > 3 then
         return Default;
      end if;
      for C of Text loop
         if C not in '0' .. '9' or else Acc > Natural (Threshold_Percent'Last) then
            return Default;
         end if;
         Acc := Acc * 10 + (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      if Acc < Natural (Threshold_Percent'First) or else Acc > Natural (Threshold_Percent'Last) then
         return Default;
      end if;
      return Threshold_Percent (Acc);
   end Parse_Threshold;

   function Parse_Charge_Percent
     (Text : String; Default : Charge_Percent) return Charge_Percent
   is
      Acc : Natural := 0;
   begin
      if Text'Length = 0 or else Text'Length > 3 then
         return Default;
      end if;
      for C of Text loop
         if C not in '0' .. '9' or else Acc > Natural (Charge_Percent'Last) then
            return Default;
         end if;
         Acc := Acc * 10 + (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      if Acc > Natural (Charge_Percent'Last) then
         return Default;
      end if;
      return Charge_Percent (Acc);
   end Parse_Charge_Percent;

end Power_Protection_Policy;
