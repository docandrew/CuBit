------------------------------------------------------------------------------
--  CuBitOS — AArch64 Scheduler Alarm (ARM Generic Virtual Timer)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Build;
with Config;
with Deadline_Ownership;
with PerCPUData;
with Scheduler_Timing;
with TextIO;
with Time;
with Timer;
with Trace;

package body Scheduler_Alarm is
   package Alarm is new Deadline_Ownership (Natural, Natural'Last);
   use type Alarm.Outcome;

   type CPU_State is record
      Slot     : Alarm.State;
      Started  : Boolean := False;
      Disabled : Boolean := False;
   end record with Alignment => 64;

   States : array (0 .. Config.MAX_SMP_CPUS - 1) of CPU_State;

   procedure Program (Delay_Us : Delay_Microseconds) is
   begin
      Timer.Arm_One_Shot_Us (Unsigned_64 (Delay_Us));
   end Program;

   procedure Request_Earlier (Delay_Us : Delay_Microseconds) is
      CPU      : constant Natural := PerCPUData.getCPUNumber;
      S        : CPU_State renames States (CPU);
      Rate     : Unsigned_64 := Unsigned_64 (Time.tscPerDuration);
      Now      : Unsigned_64;
      Step     : Unsigned_64;
      Target   : Unsigned_64;
      Ticket   : Alarm.Ticket;
      Accepted : Boolean;
   begin
      if not Build.OneShot_Scheduling or else S.Disabled then
         return;
      end if;
      if Rate = 0 then
         Rate := Timer.Get_Frequency / 1_000_000;
         if Rate = 0 then
            return;
         end if;
      end if;

      Now := Timer.Read_Counter;
      Step := Rate * Unsigned_64 (Delay_Us);
      Target := (if Step > Unsigned_64'Last - Now then Unsigned_64'Last else Now + Step);
      if not Alarm.View (S.Slot).Active or else Target < Alarm.View (S.Slot).Deadline then
         Alarm.Arm (S.Slot, CPU, Target, Ticket, Accepted);
         if Accepted then
            S.Started := True;
            Program (Delay_Us);
         else
            S.Disabled := True;
            Timer.Set_One_Shot (False);
            Timer.Init_CPU (Scheduler_Timing.Ticks_Per_Millisecond * 1000);
            TextIO.println ("SCHED-ALARM: fallback after ticket exhaustion");
         end if;
      end if;
   end Request_Earlier;

   function Interrupt_Due return Boolean is
      CPU      : constant Natural := PerCPUData.getCPUNumber;
      S        : CPU_State renames States (CPU);
      Rate     : Unsigned_64 := Unsigned_64 (Time.tscPerDuration);
      Now      : Unsigned_64;
      Late     : Unsigned_64;
      Remain   : Unsigned_64;
      Delay_Us : Unsigned_64;
      Result   : Alarm.Outcome;
   begin
      if not Build.OneShot_Scheduling or else S.Disabled then
         return True;
      end if;
      if not S.Started then
         return True;
      end if;
      if Rate = 0 then
         Rate := Timer.Get_Frequency / 1_000_000;
         if Rate = 0 then
            Rate := 1;
         end if;
      end if;

      Now := Timer.Read_Counter;
      Alarm.Poll (S.Slot, Now, CPU, Result, Late);
      if Result = Alarm.Expired then
         Trace.Emit (Trace.EVENT_TIMER_LATE, Late, 0);
         return True;
      end if;

      if Alarm.View (S.Slot).Active then
         Remain := Alarm.View (S.Slot).Deadline - Now;
         Delay_Us := Remain / Rate;
         if Remain mod Rate /= 0 then
            Delay_Us := Delay_Us + 1;
         end if;
         Program (Delay_Microseconds (Unsigned_64'Max (1, Unsigned_64'Min (1000, Delay_Us))));
      end if;
      return False;
   end Interrupt_Due;

   procedure Peek (CPU : Natural; Active : out Boolean; Deadline : out Unsigned_64) is
   begin
      if CPU not in States'Range then
         Active := False;
         Deadline := 0;
         return;
      end if;
      Active := Alarm.View (States (CPU).Slot).Active;
      Deadline := Alarm.View (States (CPU).Slot).Deadline;
   end Peek;

end Scheduler_Alarm;
