------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Desktop client for CPU power profiles and live HWP/turbo telemetry over
--  power.svc (PWR-002, CuBit.CPU_Power).
------------------------------------------------------------------------------
pragma Ada_2022;
with Desktop_Settings;

package Desktop_CPU_Power is
   --  Query live CPU HWP/turbo/frequency telemetry from power.svc.
   --  Source_Summary is attached by Desktop from its Power_Sources snapshot.
   procedure Query
     (Source_Summary : String;
      Info           : out Desktop_Settings.Power_Info);

   --  Ask power.svc to apply a CPU performance profile across all CPUs.
   procedure Set_Profile
     (Profile : Desktop_Settings.Power_Profile;
      Status  : out Desktop_Settings.Power_Save_Status);

   function Profile_Label (Profile : Desktop_Settings.Power_Profile) return String is
     (case Profile is
        when Desktop_Settings.Efficiency  => "Efficiency",
        when Desktop_Settings.Balanced    => "Balanced",
        when Desktop_Settings.Performance => "Performance");
end Desktop_CPU_Power;
