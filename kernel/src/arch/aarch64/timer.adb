------------------------------------------------------------------------------
--  CuBitOS — ARM Generic Virtual Timer Driver (CNTV_*, PPI 27)
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;

package body Timer with SPARK_Mode => Off is

   Max_Slots : constant := 128;

   Tick_Count   : Unsigned_64 := 0 with Atomic;
   Freq_Hz      : Unsigned_64 := 0 with Atomic;
   BSP_Aff      : Unsigned_64 := 0 with Atomic;
   BSP_Recorded : Boolean     := False with Atomic;

   type Bool_Array is array (0 .. Max_Slots - 1) of Boolean with Atomic_Components;
   type U64_Array is array (0 .. Max_Slots - 1) of Unsigned_64 with Atomic_Components;

   One_Shot_Mode   : Bool_Array := [others => False];
   Per_CPU_Reload  : U64_Array  := [others => 0];

   function Read_CNTFRQ_EL0 return Unsigned_64 with Inline is
      Val : Unsigned_64;
   begin
      Asm ("mrs %0, cntfrq_el0",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Volatile => True);
      return Val;
   end Read_CNTFRQ_EL0;

   function Read_MPIDR_Aff return Unsigned_64 with Inline is
      Raw : Unsigned_64;
   begin
      Asm ("mrs %0, mpidr_el1",
           Outputs  => Unsigned_64'Asm_Output ("=r", Raw),
           Volatile => True);
      return Raw and 16#FF_00FF_FFFF#;
   end Read_MPIDR_Aff;

   function CPU_Slot return Natural with Inline is
      Aff : constant Unsigned_64 := Read_MPIDR_Aff;
   begin
      return Natural (((Aff and 16#FF#) xor Shift_Right (Aff and 16#FF00#, 5))
                      and Unsigned_64 (Max_Slots - 1));
   end CPU_Slot;

   function Read_Counter return Unsigned_64 is
      Val : Unsigned_64;
   begin
      Asm ("isb" & ASCII.LF & ASCII.HT & "mrs %0, cntvct_el0",
           Outputs  => Unsigned_64'Asm_Output ("=r", Val),
           Volatile => True);
      return Val;
   end Read_Counter;

   procedure Write_CNTV_TVAL_EL0 (Val : Unsigned_64) with Inline is
   begin
      Asm ("msr cntv_tval_el0, %0" & ASCII.LF & ASCII.HT & "isb",
           Inputs   => Unsigned_64'Asm_Input ("r", Val),
           Clobber  => "memory",
           Volatile => True);
   end Write_CNTV_TVAL_EL0;

   procedure Write_CNTV_CTL_EL0 (Val : Unsigned_64) with Inline is
   begin
      Asm ("msr cntv_ctl_el0, %0" & ASCII.LF & ASCII.HT & "isb",
           Inputs   => Unsigned_64'Asm_Input ("r", Val),
           Clobber  => "memory",
           Volatile => True);
   end Write_CNTV_CTL_EL0;

   function Ensure_Freq return Unsigned_64 is
      F : Unsigned_64 := Freq_Hz;
   begin
      if F = 0 then
         F := Read_CNTFRQ_EL0;
         if F = 0 then
            F := 24_000_000;
         end if;
         Freq_Hz := F;
      end if;
      return F;
   end Ensure_Freq;

   procedure Initialize is
   begin
      BSP_Aff := Read_MPIDR_Aff;
      BSP_Recorded := True;
      Tick_Count := 0;
      Init_CPU (Ticks_Per_Sec => 1000);
   end Initialize;

   procedure Init_CPU (Ticks_Per_Sec : Unsigned_64 := 1000) is
      F      : constant Unsigned_64 := Ensure_Freq;
      Rate   : constant Unsigned_64 := (if Ticks_Per_Sec = 0 then 1000 else Ticks_Per_Sec);
      Reload : Unsigned_64 := F / Rate;
      Slot   : constant Natural := CPU_Slot;
   begin
      if Reload = 0 then
         Reload := 1;
      end if;
      Per_CPU_Reload (Slot) := Reload;
      One_Shot_Mode (Slot) := False;
      Write_CNTV_TVAL_EL0 (Reload);
      Write_CNTV_CTL_EL0 (1); -- ENABLE=1, IMASK=0
   end Init_CPU;

   procedure Set_One_Shot (Enabled : Boolean) is
      Slot : constant Natural := CPU_Slot;
   begin
      One_Shot_Mode (Slot) := Enabled;
   end Set_One_Shot;

   procedure Arm_Tval (Ticks : Unsigned_64) is
      --  CNTV_TVAL_EL0 is a signed 32-bit down-counter; values > 0x7FFF_FFFF
      --  are interpreted as negative and fire immediately.
      Max_Tval : constant Unsigned_64 := 16#7FFF_FFFF#;
      Tval : constant Unsigned_64 :=
        (if Ticks = 0 then 1
         elsif Ticks > Max_Tval then Max_Tval
         else Ticks);
   begin
      Write_CNTV_TVAL_EL0 (Tval);
      Write_CNTV_CTL_EL0 (1); -- ENABLE=1, IMASK=0
   end Arm_Tval;

   procedure Arm_One_Shot_Us (Us : Unsigned_64) is
      F     : constant Unsigned_64 := Ensure_Freq;
      Ticks : Unsigned_64;
   begin
      Ticks := (Us / 1_000_000) * F + ((Us mod 1_000_000) * F) / 1_000_000;
      if Ticks = 0 then
         Ticks := 1;
      end if;
      Arm_Tval (Ticks);
   end Arm_One_Shot_Us;

   procedure Set_Periodic_Tval (Ticks : Unsigned_64) is
      Slot : constant Natural := CPU_Slot;
      Tval : constant Unsigned_64 := (if Ticks = 0 then 1 else Ticks);
   begin
      One_Shot_Mode (Slot) := False;
      Per_CPU_Reload (Slot) := Tval;
      Arm_Tval (Tval);
   end Set_Periodic_Tval;

   procedure Mask is
   begin
      Write_CNTV_CTL_EL0 (3); -- ENABLE=1, IMASK=1
   end Mask;

   procedure Unmask is
   begin
      Write_CNTV_CTL_EL0 (1); -- ENABLE=1, IMASK=0
   end Unmask;

   procedure Handle_IRQ is
      Slot : constant Natural := CPU_Slot;
      Aff  : constant Unsigned_64 := Read_MPIDR_Aff;
   begin
      if not BSP_Recorded or else Aff = BSP_Aff then
         Tick_Count := Tick_Count + 1;
      end if;

      if One_Shot_Mode (Slot) then
         --  PPI 27 is level-triggered: mask while disarmed so it stops asserting
         --  until Arm_Tval / Arm_One_Shot_Us updates CNTV_TVAL_EL0.
         Write_CNTV_CTL_EL0 (3);
      else
         declare
            Reload : Unsigned_64 := Per_CPU_Reload (Slot);
         begin
            if Reload = 0 then
               Reload := Ensure_Freq / 1000;
               if Reload = 0 then
                  Reload := 1;
               end if;
               Per_CPU_Reload (Slot) := Reload;
            end if;
            Write_CNTV_TVAL_EL0 (Reload);
         end;
      end if;
   end Handle_IRQ;

   function Get_Ticks return Unsigned_64 is
   begin
      return Tick_Count;
   end Get_Ticks;

   function Get_Frequency return Unsigned_64 is
   begin
      return Ensure_Freq;
   end Get_Frequency;

end Timer;
