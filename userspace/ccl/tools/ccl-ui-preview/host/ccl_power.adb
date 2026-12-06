--  The Linux preview has no power.svc (a stand-in, not CuBit): power.* is
--  not published here.
package body CCL_Power is
   function Available return Boolean is (False);

   procedure Read
     (Sources : out CuBit.Power_Sources.Source_Array; Count : out CuBit.Power_Sources.Source_Count;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
   begin
      Sources := [others => (others => <>)];
      Count := 0;
      Success := False;
      Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: the Linux preview has no power.svc");
   end Read;

   procedure Read_CPU
     (Info : out CCL.Interfaces.Power.CPU_Performance;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
   begin
      Info := (others => <>);
      Success := False;
      Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: the Linux preview has no power.svc");
   end Read_CPU;

   procedure Set_CPU_Profile
     (Profile : CCL.Interfaces.Power.CPU_Profile;
      Status  : out CCL.Interfaces.Power.Profile_Status;
      Success : out Boolean; Why : out CuBit.Failures.Failure) is
      pragma Unreferenced (Profile);
   begin
      Status := CCL.Interfaces.Power.Unavailable;
      Success := False;
      Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "power: the Linux preview has no power.svc");
   end Set_CPU_Profile;
end CCL_Power;
