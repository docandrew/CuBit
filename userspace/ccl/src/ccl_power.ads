with CCL.Interfaces.Power;
with CuBit.Failures;
with CuBit.Power_Sources;

--  power.svc's power sources and CPU HWP performance/profiles for power.*
--  (CCL.Interfaces.Power), one body per platform.
package CCL_Power is
   function Available return Boolean;
   procedure Read
     (Sources : out CuBit.Power_Sources.Source_Array; Count : out CuBit.Power_Sources.Source_Count;
      Success : out Boolean; Why : out CuBit.Failures.Failure);
   procedure Read_CPU
     (Info : out CCL.Interfaces.Power.CPU_Performance;
      Success : out Boolean; Why : out CuBit.Failures.Failure);
   procedure Set_CPU_Profile
     (Profile : CCL.Interfaces.Power.CPU_Profile;
      Status  : out CCL.Interfaces.Power.Profile_Status;
      Success : out Boolean; Why : out CuBit.Failures.Failure);
end CCL_Power;
