------------------------------------------------------------------------------
--  CuBitOS — AArch64 Timekeeping (ARM Generic Virtual Counter CNTVCT_EL0)
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with Config;
with CPU_Power;
with Kernel_Log;
with PerCPUData;
with Process;
with Process.Stuck_Calls;
with Process.Wait_Timers;
with VM_Objects;
with Scheduler_Timing;
with Scheduler_Alarm;
with Virtual_Deadlines;
with TextIO;
with Platform_Monotonic;
with Clock_Page;
with Clock_Publication;
with Spinlocks;
with Timekeeping_Turns;
with Timer;

package body Time with
   SPARK_Mode => On
is

   procedure Read_Monotonic
     (Microseconds : out Unsigned_64;
      Success      : out Boolean)
   with SPARK_Mode => Off
   is
      Time_Ns : Clock_Publication.Nanoseconds;
   begin
      if Clock_Page.Shared then
         Clock_Page.Read
           (Clock_Publication.Counter_Ticks (Timer.Read_Counter),
            Time_Ns, Success);
         Microseconds :=
           Unsigned_64 (Clock_Publication.To_Microseconds (Time_Ns));
      else
         Platform_Monotonic.Read (Microseconds, Success);
      end if;
   end Read_Monotonic;

   procedure Read_User_Monotonic
     (Microseconds : out Unsigned_64;
      Success      : out Boolean)
   with SPARK_Mode => Off
   is
      Ticks : constant Unsigned_64 := msTicks;
   begin
      if Clock_Page.Shared then
         Read_Monotonic (Microseconds, Success);
      elsif Ticks > Unsigned_64'Last / Milliseconds then
         Microseconds := 0;
         Success := False;
      else
         Microseconds := Ticks * Milliseconds;
         Success := True;
      end if;
   end Read_User_Monotonic;

   function Try_CPU_TSC return Boolean with SPARK_Mode => Off is
      Raw_Freq : constant Unsigned_64 := Timer.Get_Frequency;
      Freq     : Boot_Timer_Rates.Frequency;
   begin
      if Raw_Freq = 0 then
         return False;
      end if;
      Freq := Boot_Timer_Rates.Frequency'Max
        (Boot_Timer_Rates.Minimum_Hz,
         Boot_Timer_Rates.Frequency'Min (Boot_Timer_Rates.Maximum_Hz, Raw_Freq));
      tscFrequencyHz := Freq;
      tscPerDuration := TSCTicks (Unsigned_64'Max (1, Unsigned_64 (Freq) / 1_000_000));
      tscCalibrated  := True;
      return True;
   end Try_CPU_TSC;

   function Try_HPET_TSC return Boolean with SPARK_Mode => Off is
   begin
      return False;
   end Try_HPET_TSC;

   procedure bootCalibrationSleep (ms : in Unsigned_64)
     with SPARK_Mode => Off
   is
      Freq   : constant Unsigned_64 := Timer.Get_Frequency;
      Start  : constant Unsigned_64 := Timer.Read_Counter;
      Ticks  : Unsigned_64;
   begin
      if Freq = 0 or else ms = 0 then
         return;
      end if;
      Ticks := (ms / 1000) * Freq + ((ms mod 1000) * Freq) / 1000;
      while Timer.Read_Counter - Start < Ticks loop
         System.Machine_Code.Asm ("yield", Volatile => True);
      end loop;
   end bootCalibrationSleep;

   procedure calibrateTSC
     with SPARK_Mode => Off
   is
   begin
      if not Try_CPU_TSC then
         raise Program_Error with "ARM CNTFRQ_EL0 unavailable";
      end if;
   end calibrateTSC;

   procedure sleep (d : in Duration)
     with SPARK_Mode => Off
   is
      Freq  : constant Unsigned_64 := Timer.Get_Frequency;
      Start : constant Unsigned_64 := Timer.Read_Counter;
      Ticks : Unsigned_64;
   begin
      if d = 0 then
         return;
      end if;
      if Freq /= 0 then
         Ticks := (d / 1_000_000) * Freq + ((d mod 1_000_000) * Freq) / 1_000_000;
      else
         Ticks := Unsigned_64 (tscPerDuration) * d;
      end if;
      if Ticks = 0 then
         Ticks := 1;
      end if;
      while Timer.Read_Counter - Start < Ticks loop
         System.Machine_Code.Asm ("yield", Volatile => True);
      end loop;
   end sleep;

   schedulingClock           : Boolean := False;
   timekeeper                : Spinlocks.Spinlock;
   bootCPULastRun            : Unsigned_64 := 0 with Atomic;
   bootCPUSilenceReported    : Boolean := False with Atomic;
   watching                  : Boolean := False with Atomic;
   conversionRefusedReported : Boolean := False with Atomic;
   bootCPULastThread         : Process.ThreadID := Process.NO_THREAD with Atomic;
   bootCPULastInterrupts     : Unsigned_64 := 0 with Atomic;

   function threadText (T : Process.ThreadID) return String
     with SPARK_Mode => Off
   is
      Hex      : constant String := "0123456789ABCDEF";
      Digits16 : String (1 .. 16);
      RIP      : Unsigned_64;
      PID      : Process.ProcessID;
      Last     : Natural := 0;
      use type Process.ThreadID;
   begin
      if T = Process.NO_THREAD or else not Process.Thread_Table.Present (Natural (T)) then
         return "no thread";
      end if;
      PID := Process.threadtab (T).process;
      RIP := Process.threadtab (T).sampledRIP;
      for I in Digits16'Range loop
         Digits16 (I) := Hex (Natural (Shift_Right (RIP, (16 - I) * 4) and 16#F#) + 1);
      end loop;
      if PID = Process.NO_PROCESS then
         return "thread" & Process.ThreadID'Image (T) & " (pc " & Digits16 & ")";
      end if;
      declare
         Name : constant Process.ProcessName := Process.proctab (PID).name;
      begin
         for I in Name'Range loop
            exit when Name (I) = ASCII.NUL;
            if Name (I) /= ' ' then
               Last := I;
            end if;
         end loop;
         return "thread" & Process.ThreadID'Image (T) & " of " &
           Name (Name'First .. Last) & " (user pc " & Digits16 & ")";
      end;
   end threadText;

   function Boot_CPU_Silence_Ms return Unsigned_64 with SPARK_Mode => Off is
      Last : constant Unsigned_64 := bootCPULastRun;
      Now  : constant Unsigned_64 := msTicks;
   begin
      return (if Timekeeping_Turns.Silent (Last, Now)
              then Timekeeping_Turns.Silence (Last, Now) else 0);
   end Boot_CPU_Silence_Ms;

   procedure keepTime (CPU : Natural; Counter, Elapsed : Unsigned_64)
     with SPARK_Mode => Off
   is
      previousMs  : constant Unsigned_64 := Time.msTicks;
      publishedNs : Clock_Publication.Nanoseconds;
      valid       : Boolean;
      armed       : Boolean;
      alarmAt     : Unsigned_64;
   begin
      if schedulingClock and then Clock_Page.Converting then
         Clock_Page.Read
           (Clock_Publication.Counter_Ticks (Counter), publishedNs, valid);
         Time.msTicks := Timekeeping_Turns.Next
           (previousMs,
            (if valid then
               Unsigned_64 (Clock_Publication.To_Milliseconds (publishedNs))
             else 0),
            valid);
         if not valid and then not conversionRefusedReported then
            conversionRefusedReported := True;
            TextIO.println ("CLOCK: FAIL the clock page cannot convert CPU" &
              Natural'Image (CPU) & "'s counter" & Unsigned_64'Image (Counter) &
              "; msTicks holds at" & Unsigned_64'Image (previousMs));
            Process.Stuck_Calls.noteEvidence ("CLOCK C: the clock page refused CPU" &
              Natural'Image (CPU) & "'s counter; msTicks held at" &
              Unsigned_64'Image (previousMs));
         end if;
      elsif CPU = Timekeeping_Turns.Boot_CPU then
         Time.msTicks := Timekeeping_Turns.Advanced (previousMs, Elapsed);
      end if;

      if watching and then Timekeeping_Turns.Silent (previousMs, Time.msTicks) then
         TextIO.println ("CLOCK: the system's time jumped" &
           Unsigned_64'Image (Time.msTicks - previousMs) & " ms at one tick of CPU" &
           Natural'Image (CPU) & "; no CPU kept time from" & Unsigned_64'Image (previousMs) &
           " ms");
         Process.Stuck_Calls.noteEvidence ("CLOCK B: time jumped" &
           Unsigned_64'Image (Time.msTicks - previousMs) & " ms at" &
           Unsigned_64'Image (previousMs) & " ms, no CPU ran");
      end if;

      if Time.msTicks /= previousMs then
         if watching and then CPU /= Timekeeping_Turns.Boot_CPU
           and then not bootCPUSilenceReported
           and then Timekeeping_Turns.Silent (bootCPULastRun, Time.msTicks)
         then
            bootCPUSilenceReported := True;
            Scheduler_Alarm.Peek (Timekeeping_Turns.Boot_CPU, armed, alarmAt);
            TextIO.println ("CLOCK: CPU 0 ran no timer work for" &
              Unsigned_64'Image (Timekeeping_Turns.Silence (bootCPULastRun, Time.msTicks)) &
              " ms; CPU" & Natural'Image (CPU) & " keeps the system's time; CPU 0 " &
              (if Process.cpuRunningKey (Timekeeping_Turns.Boot_CPU) = Virtual_Deadlines.Idle_Key
               then "idle" else "running a thread") & ", last interrupted " &
              threadText (bootCPULastThread) & ";" &
              Unsigned_64'Image (Boot_CPU_Timer_Interrupts - bootCPULastInterrupts) &
              " timer interrupts since, its alarm " &
              (if not armed then "unarmed"
               elsif tscPerDuration = 0 then "armed"
               elsif alarmAt <= Counter then
                 "due" & Unsigned_64'Image ((Counter - alarmAt) / tscPerDuration / Milliseconds) & " ms ago"
               else
                 "due in" & Unsigned_64'Image ((alarmAt - Counter) / tscPerDuration / Milliseconds) & " ms"));
            Process.Stuck_Calls.noteEvidence ("CLOCK A: CPU 0 silent from" &
              Unsigned_64'Image (bootCPULastRun) & " ms, " &
              (if Process.cpuRunningKey (Timekeeping_Turns.Boot_CPU) = Virtual_Deadlines.Idle_Key
               then "idle" else "busy") & ", alarm " &
              (if not armed then "unarmed"
               elsif alarmAt <= Counter then "past due" else "ahead") & "," &
              Unsigned_64'Image (Boot_CPU_Timer_Interrupts - bootCPULastInterrupts) &
              " timer irqs, last " & threadText (bootCPULastThread));
         end if;

         Clock_Page.Note_Milliseconds (Time.msTicks);
         if Time.msTicks / Process.Stuck_Calls.Stuck_Report_Period_Ms /=
            previousMs / Process.Stuck_Calls.Stuck_Report_Period_Ms
         then
            Process.Stuck_Calls.reportStuckCalls (Time.msTicks);
         end if;
         VM_Objects.Expire_Halts (Time.msTicks);
      end if;
   end keepTime;

   cpuClock : array (0 .. Config.MAX_SMP_CPUS - 1) of Scheduler_Timing.Clock_State;
   referenceEpoch : Unsigned_64 := 0;

   procedure enableSchedulingClock with SPARK_Mode => Off is
      Stamp : Unsigned_64;
   begin
      if tscPerDuration = 0 then
         if not Try_CPU_TSC then
            raise Program_Error with "Missing ARM CNTFRQ_EL0 calibration";
         end if;
      end if;
      if tscPerDuration > Unsigned_64 (Scheduler_Timing.Tick_Count'Last) / 1000 then
         raise Program_Error with "Invalid ARM CNTFRQ_EL0 calibration";
      end if;

      Stamp := Timer.Read_Counter;
      referenceEpoch := Stamp;
      Clock_Page.Publish
        (Frequency         => tscFrequencyHz,
         Base_Ticks        => Stamp,
         Base_Milliseconds => msTicks,
         Invariant         => True);
      for CPU in cpuClock'Range loop
         cpuClock (CPU) := Scheduler_Timing.Start
           (0, Scheduler_Timing.Tick_Rate (Unsigned_64'Max (1, tscFrequencyHz / 1000)));
      end loop;
      schedulingClock := True;
   end enableSchedulingClock;

   procedure clockTick with SPARK_Mode => Off is
      cpuNum     : constant Natural := PerCPUData.getCPUNumber;
      currentPID : constant Process.ProcessID := PerCPUData.getCurrentPID;
      elapsed    : Unsigned_64 := 1;
      valid      : Boolean;
      clockDelta : Scheduler_Timing.Tick_Count;
      counter    : Unsigned_64 := 0;
      publishedNs : Clock_Publication.Nanoseconds;
      due, kept  : Boolean;
   begin
      counter := Timer.Read_Counter;
      if schedulingClock then
         declare
            stamp : constant Unsigned_64 := counter - referenceEpoch;
         begin
            elapsed := 0;
            valid := stamp <= Unsigned_64 (Scheduler_Timing.Tick_Count'Last);
            if valid then
               Scheduler_Timing.Advance
                 (cpuClock (cpuNum), Scheduler_Timing.Tick_Count (stamp), clockDelta, valid);
               elapsed := Unsigned_64 (clockDelta);
            end if;
            if not valid and then not clockFault then
               clockFault := True;
               TextIO.println ("CLOCK: FAIL reference counter outside monotonic epoch");
            end if;
         end;
      end if;

      Process.Wait_Timers.Expire (cpuNum, counter);

      if Timekeeping_Turns.May_Keep
           (cpuNum, schedulingClock and then Clock_Page.Shared)
      then
         due := cpuNum = Timekeeping_Turns.Boot_CPU;
         if not due then
            Clock_Page.Read
              (Clock_Publication.Counter_Ticks (counter), publishedNs, valid);
            due := valid and then
              Unsigned_64 (Clock_Publication.To_Milliseconds (publishedNs)) > Time.msTicks;
         end if;
         if due then
            Spinlocks.tryEnterCriticalSection (timekeeper, kept);
            if kept then
               keepTime (cpuNum, counter, elapsed);
               Spinlocks.exitCriticalSection (timekeeper);
            end if;
         end if;
      end if;

      if cpuNum = Timekeeping_Turns.Boot_CPU then
         if bootCPUSilenceReported then
            bootCPUSilenceReported := False;
            TextIO.println ("CLOCK: CPU 0 runs its timer work again after" &
              Unsigned_64'Image (Timekeeping_Turns.Silence (bootCPULastRun, Time.msTicks)) &
              " ms;" & Unsigned_64'Image (Boot_CPU_Timer_Interrupts - bootCPULastInterrupts) &
              " timer interrupts meanwhile, now in " & threadText (PerCPUData.getCurrentThread));
            Process.Stuck_Calls.noteEvidence ("CLOCK A: CPU 0 back after" &
              Unsigned_64'Image (Timekeeping_Turns.Silence (bootCPULastRun, Time.msTicks)) &
              " ms," & Unsigned_64'Image (Boot_CPU_Timer_Interrupts - bootCPULastInterrupts) &
              " timer irqs");
         end if;
         bootCPULastRun := Time.msTicks;
         bootCPULastThread := PerCPUData.getCurrentThread;
         if Process."/=" (bootCPULastThread, Process.NO_THREAD) then
            watching := True;
         end if;
         bootCPULastInterrupts := Boot_CPU_Timer_Interrupts;
      end if;

      if currentPID /= Process.NO_PROCESS and then elapsed > 0 then
         declare
            q : Process.ResourceQuota renames Process.proctab (currentPID).quota;
         begin
            if q.cpuQuotaUs > 0 then
               if q.cpuPeriodUs > 0 and then
                  (Time.msTicks - q.periodStartTick) >=
                  Unsigned_64 (q.cpuPeriodUs / 1000)
               then
                  q.cpuUsedTicks    := 0;
                  q.periodStartTick := Time.msTicks;
               end if;

               q.cpuUsedTicks := Natural (Unsigned_64'Min
                 (Unsigned_64 (Natural'Last), Process.Accounting.Saturating_Add
                    (Unsigned_64 (q.cpuUsedTicks), elapsed)));

               if q.cpuUsedTicks >= Natural (q.cpuQuotaUs / 1000) then
                  Process.yield;
                  return;
               end if;
            end if;
         end;
      end if;

      if schedulingClock then
         CPU_Power.Sample_Local (cpuNum, Time.msTicks);
         Process.serviceTimerPreemption;
      end if;
   end clockTick;

   procedure Export_Snapshot (Snap : out Hot_Swap_Snapshot)
     with SPARK_Mode => Off
   is
   begin
      Snap :=
        (Tsc_Per_Duration => Unsigned_64 (tscPerDuration),
         Tsc_Frequency_Hz => Unsigned_64 (tscFrequencyHz),
         Ms_Ticks         => msTicks,
         Reference_Epoch  => referenceEpoch,
         Tsc_Calibrated   => tscPerDuration /= 0,
         Scheduling_Clock => schedulingClock);
   end Export_Snapshot;

   procedure Adopt_Snapshot (Snap : Hot_Swap_Snapshot)
     with SPARK_Mode => Off
   is
      Stamp : constant Unsigned_64 := Timer.Read_Counter;
      Rel   : constant Unsigned_64 :=
        (if Stamp >= Snap.Reference_Epoch then Stamp - Snap.Reference_Epoch else 0);
   begin
      Spinlocks.Initialize (timekeeper);
      tscPerDuration  := TSCTicks (Snap.Tsc_Per_Duration);
      tscFrequencyHz  := Boot_Timer_Rates.Frequency (Snap.Tsc_Frequency_Hz);
      msTicks         := Snap.Ms_Ticks;
      referenceEpoch  := Snap.Reference_Epoch;
      tscCalibrated   := Snap.Tsc_Calibrated;
      schedulingClock := Snap.Scheduling_Clock;
      if Snap.Scheduling_Clock and then Snap.Tsc_Frequency_Hz >= 1000 then
         for CPU in cpuClock'Range loop
            cpuClock (CPU) := Scheduler_Timing.Start
              (Scheduler_Timing.Tick_Count
                 (Unsigned_64'Min (Rel, Unsigned_64 (Scheduler_Timing.Tick_Count'Last))),
               Scheduler_Timing.Tick_Rate (Snap.Tsc_Frequency_Hz / 1000));
         end loop;
      end if;
      bootCPULastRun := msTicks;
      Kernel_Log.Use_Clock (msTicks'Address);
   end Adopt_Snapshot;

end Time;
