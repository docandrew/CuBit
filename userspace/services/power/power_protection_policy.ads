------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure, SPARK-proved low-battery / UPS protection policy, charge-threshold
--  CPU profile step-up ladder, and persisted settings parsing for power.svc
--  (PWR-002 / PWR-004).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Power_Sources;
with Platform_Power_ABI;

package Power_Protection_Policy with SPARK_Mode => On, Pure is
   package PS  renames CuBit.Power_Sources;
   package ABI renames Platform_Power_ABI;
   use type PS.Supply, PS.Source_State, PS.Flag, PS.Freshness, ABI.CPU_Profile;

   type Threshold_Percent is range 5 .. 50;
   Default_Low_Percent : constant Threshold_Percent := 10;

   type Charge_Percent is range 0 .. 100;
   Default_Balanced_Percent    : constant Charge_Percent := 25;
   Default_Performance_Percent : constant Charge_Percent := 80;

   type Protection_Policy is record
      Enabled                    : Boolean           := False;
      Low_Percent                : Threshold_Percent := Default_Low_Percent;
      Auto_Efficiency_On_Battery : Boolean           := True;
      Balanced_Percent           : Charge_Percent    := Default_Balanced_Percent;
      Performance_Percent        : Charge_Percent    := Default_Performance_Percent;
   end record;

   type Profile_Reason is
     (Preferred,
      On_Battery_Efficiency,
      Charging_Step_Up);

   type Policy_Verdict is record
      Desired_Profile  : ABI.CPU_Profile := ABI.Balanced;
      Profile_Override : Boolean         := False;
      Reason           : Profile_Reason  := Preferred;
      Trigger_Shutdown : Boolean         := False;
   end record;

   function Profile_Rank (P : ABI.CPU_Profile) return Natural is
     (case P is
        when ABI.Efficiency  => 0,
        when ABI.Balanced    => 1,
        when ABI.Performance => 2);

   --  Evaluate the active power summary against the user's preferred CPU
   --  profile, charge step-up thresholds, and low-power protection policy.
   --  Proved safety and profile invariants:
   --    * Never triggers shutdown while on mains, charging, or unknown state.
   --    * Never triggers shutdown when protection is disabled.
   --    * Never triggers shutdown on stale/unknown readings unless hardware
   --      explicitly asserts Conditions.Low = Set while discharging on battery.
   --    * Never selects a profile higher than Preferred_Profile.
   --    * Never overrides Preferred_Profile when Auto_Efficiency_On_Battery
   --      is disabled, or when on mains with a full battery.
   function Evaluate
     (Policy            : Protection_Policy;
      Preferred_Profile : ABI.CPU_Profile;
      Summary           : PS.Summary) return Policy_Verdict
   with Post =>
     (if not Policy.Enabled
        or else Summary.Runs_On /= PS.Battery
        or else Summary.State /= PS.Discharging
      then not Evaluate'Result.Trigger_Shutdown)
     and then
     (if Summary.Fresh /= PS.Fresh and then Summary.Low /= PS.Set
      then not Evaluate'Result.Trigger_Shutdown)
     and then
     Profile_Rank (Evaluate'Result.Desired_Profile) <= Profile_Rank (Preferred_Profile)
     and then
     (if not Policy.Auto_Efficiency_On_Battery
      then not Evaluate'Result.Profile_Override
        and then Evaluate'Result.Desired_Profile = Preferred_Profile)
     and then
     (if Summary.Runs_On = PS.Mains and then Summary.State = PS.Full
      then not Evaluate'Result.Profile_Override
        and then Evaluate'Result.Desired_Profile = Preferred_Profile)
     and then
     (if Policy.Auto_Efficiency_On_Battery and then Summary.Runs_On = PS.Battery
      then Evaluate'Result.Desired_Profile = ABI.Efficiency)
     and then
     (if not Evaluate'Result.Profile_Override
      then Evaluate'Result.Desired_Profile = Preferred_Profile);

   --  Pure, total config parsers (no exceptions, safe defaults).
   function Parse_Profile
     (Text : String; Default : ABI.CPU_Profile := ABI.Balanced) return ABI.CPU_Profile;

   function Profile_Config_Text (Profile : ABI.CPU_Profile) return String is
     (case Profile is
        when ABI.Efficiency  => "efficiency",
        when ABI.Balanced    => "balanced",
        when ABI.Performance => "performance");

   function Parse_Boolean
     (Text : String; Default : Boolean := False) return Boolean;

   function Parse_Threshold
     (Text : String; Default : Threshold_Percent := Default_Low_Percent) return Threshold_Percent;

   function Parse_Charge_Percent
     (Text : String; Default : Charge_Percent) return Charge_Percent;

end Power_Protection_Policy;
