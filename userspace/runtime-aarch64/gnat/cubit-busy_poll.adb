with System.Machine_Code; use System.Machine_Code;
with CuBit.Barriers;
with CuBit.Published_Clock;

package body CuBit.Busy_Poll is

   Ticks_Per_Microsecond   : Unsigned_64 := 1;
   Calibrated              : Boolean := False;
   Calibration_Ms          : constant := 10;
   Microseconds_Per_Ms     : constant := 1_000;
   Microseconds_Per_Second : constant := 1_000_000;

   function Now return Unsigned_64 is
      Count : Unsigned_64;
   begin
      Asm ("mrs %0, cntvct_el0",
           Outputs  => Unsigned_64'Asm_Output ("=r", Count),
           Volatile => True);
      return Count;
   end Now;

   procedure Calibrate is
      Published_Hz : constant Unsigned_64 := CuBit.Published_Clock.Counter_Frequency;
      Start_Ms, Current : Unsigned_64;
      Start_Ticks : Unsigned_64;
   begin
      if Calibrated then
         return;
      end if;
      if Published_Hz /= 0 then
         Ticks_Per_Microsecond := Unsigned_64'Max (1, Published_Hz / Microseconds_Per_Second);
         Calibrated := True;
         return;
      end if;
      Start_Ms := CuBit.Published_Clock.Milliseconds;
      loop
         Current := CuBit.Published_Clock.Milliseconds;
         exit when Current /= Start_Ms;
      end loop;
      Start_Ms := Current;
      Start_Ticks := Now;
      loop
         Current := CuBit.Published_Clock.Milliseconds;
         exit when Current >= Start_Ms + Calibration_Ms;
      end loop;
      Ticks_Per_Microsecond := Unsigned_64'Max
        (1, (Now - Start_Ticks) /
            ((Current - Start_Ms) * Microseconds_Per_Ms));
      Calibrated := True;
   end Calibrate;

   function Within (Since, Micros : Unsigned_64) return Boolean is
     (Now - Since < Micros * Ticks_Per_Microsecond);

   procedure Relax is
   begin
      CuBit.Barriers.Pause;
   end Relax;

end CuBit.Busy_Poll;
