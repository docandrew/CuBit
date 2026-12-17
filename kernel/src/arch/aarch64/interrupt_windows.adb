------------------------------------------------------------------------------
--  CuBit OS — AArch64 Interrupt Windows
------------------------------------------------------------------------------
pragma Ada_2022;
with PerCPUData;
with Process;
with System.Machine_Code; use System.Machine_Code;
with Time;
with Timer;

package body Interrupt_Windows with SPARK_Mode => Off is

   function IRQs_Enabled return Boolean with Inline is
      DAIF : Unsigned_64;
   begin
      Asm ("mrs %0, daif",
           Outputs  => Unsigned_64'Asm_Output ("=r", DAIF),
           Volatile => True);
      return (DAIF and 16#80#) = 0;
   end IRQs_Enabled;

   function Ticks_For (Us : Natural) return Unsigned_64 is
      Rate : Unsigned_64 := Unsigned_64 (Time.tscPerDuration);
   begin
      if Rate = 0 then
         Rate := Timer.Get_Frequency / 1_000_000;
         if Rate = 0 then
            Rate := 1;
         end if;
      end if;
      return Unsigned_64 (Us) * Rate;
   end Ticks_For;

   procedure Open (Hold_Us : Natural := 0) is
      Until_Cnt : Unsigned_64;
   begin
      if PerCPUData.numCLI /= 0 or else IRQs_Enabled
        or else Process."=" (PerCPUData.getCurrentThread, Process.NO_THREAD)
      then
         return;
      end if;

      if Hold_Us = 0 then
         Asm ("msr daifclr, #2" & ASCII.LF & ASCII.HT &
              "isb"             & ASCII.LF & ASCII.HT &
              "nop"             & ASCII.LF & ASCII.HT &
              "msr daifset, #2" & ASCII.LF & ASCII.HT &
              "isb",
              Clobber  => "memory",
              Volatile => True);
      else
         Asm ("msr daifclr, #2" & ASCII.LF & ASCII.HT & "isb",
              Clobber  => "memory",
              Volatile => True);
         Until_Cnt := Timer.Read_Counter + Ticks_For (Hold_Us);
         while Timer.Read_Counter < Until_Cnt loop
            Asm ("yield", Volatile => True);
         end loop;
         Asm ("msr daifset, #2" & ASCII.LF & ASCII.HT & "isb",
              Clobber  => "memory",
              Volatile => True);
      end if;
   end Open;

   function Start return Pace is ((Last => Timer.Read_Counter));

   function Due (P : Pace) return Boolean is
     (Timer.Read_Counter - P.Last >= Ticks_For (Interval_Us));

   procedure Point (P : in out Pace) is
   begin
      if Due (P) then
         Open;
         P.Last := Timer.Read_Counter;
      end if;
   end Point;

end Interrupt_Windows;
