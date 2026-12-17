-------------------------------------------------------------------------------
-- CuBitOS — AArch64 Boot Timer Diagnostics (boot_timer_diagnostics.ads)
-------------------------------------------------------------------------------
with System.Machine_Code;
with Interfaces; use Interfaces;
with Boot_Diagnostics;
with Boot_Panel;
with TextIO;
with Time;
with x86;

package body Boot_Timer_Diagnostics with SPARK_Mode => Off is
   function Hex (Value : Unsigned_64; Width : Positive := 8) return String is
      Alphabet : constant String := "0123456789ABCDEF";
      Result   : String (1 .. Width);
      Rest     : Unsigned_64 := Value;
   begin
      for I in reverse Result'Range loop
         Result (I) := Alphabet (Natural (Rest and 15) + 1);
         Rest := Shift_Right (Rest, 4);
      end loop;
      return Result;
   end Hex;

   procedure Wait_For_Ticks (Count : Unsigned_64) is
      Poll_Budget             : constant := 100_000_000;
      Cycle_Budget            : constant Unsigned_64 := 20_000_000_000;
      Sample_Interval         : constant := 65_536;
      Start_Ticks             : constant Unsigned_64 := Time.msTicks;
      Start_TSC               : constant Unsigned_64 := x86.rdtsc;
      Previous_Ticks          : Unsigned_64 := Start_Ticks;
      Observed_Ticks          : Unsigned_64;
      First_Tick, Last_Tick   : Unsigned_64 := 0;
      Span                    : Unsigned_64;
      Cycle_Limited           : Boolean := False;
      Enabled                 : Boolean;
      Delivered               : Unsigned_64;
   begin
      for Poll in 1 .. Poll_Budget loop
         Observed_Ticks := Time.msTicks;
         if Observed_Ticks - Start_Ticks >= Count then
            return;
         end if;
         if Observed_Ticks /= Previous_Ticks then
            Last_Tick := x86.rdtsc - Start_TSC;
            if Previous_Ticks = Start_Ticks then
               First_Tick := Last_Tick;
            end if;
            Previous_Ticks := Observed_Ticks;
         end if;
         if Poll mod Sample_Interval = 0 then
            Cycle_Limited := x86.rdtsc - Start_TSC >= Cycle_Budget;
            exit when Cycle_Limited;
         end if;
         System.Machine_Code.Asm ("yield", Volatile => True);
      end loop;

      Enabled   := x86.getFlags.interrupt;
      Span      := x86.rdtsc - Start_TSC;
      Delivered := Time.msTicks - Start_Ticks;

      Boot_Diagnostics.Set_Evidence (Boot_Panel.Timing_Evidence,
        "span=" & Hex (Span, 16) & " first=" & Hex (First_Tick, 16) &
        " last=" & Hex (Last_Tick, 16) &
        (if Cycle_Limited then " budget=cycles" else " budget=polls"));

      TextIO.print ("AArch64 virtual timer ticks=");
      TextIO.print (Delivered);
      TextIO.print (" IRQ_en=");
      TextIO.println ((if Enabled then "1" else "0"));

      if not Enabled then
         raise Program_Error with "Virtual timer calibration stalled: CPU IRQs disabled";
      elsif Delivered /= 0 then
         raise Program_Error with "Virtual timer calibration stalled: incomplete tick delivery";
      else
         raise Program_Error with "Virtual timer calibration stalled: no PPI 27 tick delivery";
      end if;
   end Wait_For_Ticks;
end Boot_Timer_Diagnostics;
