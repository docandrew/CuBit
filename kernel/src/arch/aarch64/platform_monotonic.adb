------------------------------------------------------------------------------
--  CuBitOS — AArch64 Monotonic Counter (ARM Generic Virtual Counter CNTVCT_EL0)
------------------------------------------------------------------------------
pragma Ada_2022;
with Timer;

package body Platform_Monotonic is
   use Interfaces;

   Freq_Hz : Unsigned_64 := 0;

   procedure Initialize_HPET (Base : System.Address; Success : out Boolean) is
      pragma Unreferenced (Base);
   begin
      Freq_Hz := Timer.Get_Frequency;
      Success := Freq_Hz /= 0;
   end Initialize_HPET;

   procedure Read (Microseconds : out Unsigned_64; Success : out Boolean) is
      Freq       : Unsigned_64 := Freq_Hz;
      Counter    : Unsigned_64;
      Whole_Secs : Unsigned_64;
      Rem_Ticks  : Unsigned_64;
   begin
      if Freq = 0 then
         Freq := Timer.Get_Frequency;
         Freq_Hz := Freq;
      end if;

      if Freq = 0 then
         Microseconds := 0;
         Success := False;
         return;
      end if;

      Counter := Timer.Read_Counter;
      Whole_Secs := Counter / Freq;
      Rem_Ticks  := Counter mod Freq;
      Microseconds := Whole_Secs * 1_000_000 + (Rem_Ticks * 1_000_000) / Freq;
      Success := True;
   end Read;

   function Startup_Diagnostic return String is
   begin
      if Freq_Hz = 0 then
         Freq_Hz := Timer.Get_Frequency;
      end if;
      return (if Freq_Hz /= 0 then "arm-cntvct" else "cntfrq-zero");
   end Startup_Diagnostic;

   function Diagnostic (Detail : Unsigned_64) return Unsigned_64 is
   begin
      if Freq_Hz = 0 then
         Freq_Hz := Timer.Get_Frequency;
      end if;
      case Detail is
         when 0      => return (if Freq_Hz /= 0 then 2 else 0);
         when 1      => return Freq_Hz;
         when others => return Unsigned_64'Last;
      end case;
   end Diagnostic;

end Platform_Monotonic;
