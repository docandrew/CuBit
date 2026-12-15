------------------------------------------------------------------------------
--  CuBitOS — ARM PSCI (Power State Coordination Interface)
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;

package body PSCI with SPARK_Mode => Off is

   function CPU_On
     (Target_MPIDR : Unsigned_64;
      Entry_Phys   : Unsigned_64;
      Context_ID   : Unsigned_64) return Integer_64
   is
      Func_ID : constant Unsigned_64 := 16#C400_0003#; -- PSCI_CPU_ON_64
      Ret     : Integer_64;
   begin
      Asm ("mov x0, %1" & ASCII.LF & ASCII.HT &
           "mov x1, %2" & ASCII.LF & ASCII.HT &
           "mov x2, %3" & ASCII.LF & ASCII.HT &
           "mov x3, %4" & ASCII.LF & ASCII.HT &
           "hvc #0"     & ASCII.LF & ASCII.HT &
           "mov %0, x0",
           Outputs  => Integer_64'Asm_Output ("=&r", Ret),
           Inputs   => [Unsigned_64'Asm_Input ("r", Func_ID),
                        Unsigned_64'Asm_Input ("r", Target_MPIDR),
                        Unsigned_64'Asm_Input ("r", Entry_Phys),
                        Unsigned_64'Asm_Input ("r", Context_ID)],
           Clobber  => "x0, x1, x2, x3, memory",
           Volatile => True);
      return Ret;
   end CPU_On;

   procedure System_Off is
   begin
      --  PSCI_SYSTEM_OFF = 0x8400_0008 via HVC #0
      Asm ("movz x0, #0x0008" & ASCII.LF & ASCII.HT &
           "movk x0, #0x8400, lsl #16" & ASCII.LF & ASCII.HT &
           "mov  x1, xzr" & ASCII.LF & ASCII.HT &
           "mov  x2, xzr" & ASCII.LF & ASCII.HT &
           "mov  x3, xzr" & ASCII.LF & ASCII.HT &
           "hvc  #0",
           Clobber  => "x0, x1, x2, x3, memory",
           Volatile => True);

      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end System_Off;

   procedure System_Reset is
   begin
      --  PSCI_SYSTEM_RESET = 0x8400_0009 via HVC #0
      Asm ("movz x0, #0x0009" & ASCII.LF & ASCII.HT &
           "movk x0, #0x8400, lsl #16" & ASCII.LF & ASCII.HT &
           "mov  x1, xzr" & ASCII.LF & ASCII.HT &
           "mov  x2, xzr" & ASCII.LF & ASCII.HT &
           "mov  x3, xzr" & ASCII.LF & ASCII.HT &
           "hvc  #0",
           Clobber  => "x0, x1, x2, x3, memory",
           Volatile => True);

      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end System_Reset;

end PSCI;
