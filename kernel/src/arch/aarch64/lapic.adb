------------------------------------------------------------------------------
--  CuBitOS — AArch64 LAPIC Adapter (backed by GICv3 + ARM Virtual Timer)
------------------------------------------------------------------------------
pragma Ada_2022;
with Build;
with GICv3;
with PerCPUData;
with Scheduler_Timing;
with Timer;

package body Lapic with
   SPARK_Mode => Off
is
   pragma Unreferenced (baseAddr);

   timerInterval : Unsigned_32 := 0;

   procedure setupLAPIC_BSP is
      Freq : constant Unsigned_64 := Timer.Get_Frequency;
   begin
      if Freq / 1000 > Unsigned_64 (Unsigned_32'Last) then
         timerInterval := Unsigned_32'Last;
      elsif Freq / 1000 = 0 then
         timerInterval := 1;
      else
         timerInterval := Unsigned_32 (Freq / 1000);
      end if;

      GICv3.Initialize;
      setupLAPIC_AP;
   end setupLAPIC_BSP;

   procedure setupLAPIC_AP is
      CPU : constant Natural := PerCPUData.getCPUNumber;
   begin
      GICv3.Init_CPU (CPU);
      if Build.OneShot_Scheduling then
         Timer.Set_One_Shot (True);
         Timer.Arm_One_Shot_Us (Scheduler_Timing.Wakeup_Microseconds);
      else
         Timer.Set_One_Shot (False);
         Timer.Init_CPU
           (Ticks_Per_Sec => Scheduler_Timing.Ticks_Per_Millisecond * 1000);
      end if;
   end setupLAPIC_AP;

   procedure selectOneShotTimer is
   begin
      Timer.Set_One_Shot (True);
      Timer.Mask;
   end selectOneShotTimer;

   procedure armTimer (Count : Timer_Count) is
   begin
      Timer.Arm_Tval (Unsigned_64 (Count));
   end armTimer;

   procedure restorePeriodicTimer (Count : Timer_Count) is
   begin
      Timer.Set_Periodic_Tval (Unsigned_64 (Count));
   end restorePeriodicTimer;

   procedure finishIRQ is
   begin
      --  AArch64 EOI requires the acknowledged IntID (handled via GICv3.End_Of_Interrupt).
      null;
   end finishIRQ;

   procedure sendIPI (cpuNum : in Unsigned_8; intCommand : in Unsigned_32) is
      Vec : constant Unsigned_32 := intCommand and 16#FF#;
      SGI : constant Unsigned_32 :=
        (if Vec <= 15 then Vec else GICv3.SGI_Reschedule);
   begin
      GICv3.Send_SGI (Natural (cpuNum), SGI);
   end sendIPI;

   function getTimerInterval return Unsigned_32 is
   begin
      if timerInterval = 0 then
         declare
            Freq : constant Unsigned_64 := Timer.Get_Frequency;
         begin
            return Unsigned_32 (Unsigned_64'Max (1, Freq / 1000));
         end;
      end if;
      return timerInterval;
   end getTimerInterval;

   procedure setTimerInterval (interval : in Unsigned_32) is
   begin
      timerInterval := interval;
   end setTimerInterval;

   procedure bootAP (cpuNum : in Unsigned_8; startAddr : in Unsigned_16) is
      pragma Unreferenced (cpuNum, startAddr);
   begin
      --  AArch64 secondary CPUs are brought up via PSCI.CPU_On in kmain.
      null;
   end bootAP;

end Lapic;
