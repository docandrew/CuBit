------------------------------------------------------------------------------
--  CuBitOS — ARM PSCI (Power State Coordination Interface)
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;

package body PSCI with SPARK_Mode => Off is

   Current_Conduit : Conduit_Kind := Conduit_HVC with Atomic;

   procedure Configure (Conduit : Conduit_Kind) is
   begin
      Current_Conduit := Conduit;
   end Configure;

   function Active_Conduit return Conduit_Kind is (Current_Conduit);

   function Call_PSCI
     (Func_ID : Unsigned_64;
      Arg1    : Unsigned_64;
      Arg2    : Unsigned_64;
      Arg3    : Unsigned_64) return Integer_64
   is
      Ret : Integer_64;
   begin
      if Current_Conduit = Conduit_SMC then
         Asm ("mov x0, %1" & ASCII.LF & ASCII.HT &
              "mov x1, %2" & ASCII.LF & ASCII.HT &
              "mov x2, %3" & ASCII.LF & ASCII.HT &
              "mov x3, %4" & ASCII.LF & ASCII.HT &
              "smc #0"     & ASCII.LF & ASCII.HT &
              "mov %0, x0",
              Outputs  => Integer_64'Asm_Output ("=&r", Ret),
              Inputs   => [Unsigned_64'Asm_Input ("r", Func_ID),
                           Unsigned_64'Asm_Input ("r", Arg1),
                           Unsigned_64'Asm_Input ("r", Arg2),
                           Unsigned_64'Asm_Input ("r", Arg3)],
              Clobber  => "x0, x1, x2, x3, memory",
              Volatile => True);
      else
         Asm ("mov x0, %1" & ASCII.LF & ASCII.HT &
              "mov x1, %2" & ASCII.LF & ASCII.HT &
              "mov x2, %3" & ASCII.LF & ASCII.HT &
              "mov x3, %4" & ASCII.LF & ASCII.HT &
              "hvc #0"     & ASCII.LF & ASCII.HT &
              "mov %0, x0",
              Outputs  => Integer_64'Asm_Output ("=&r", Ret),
              Inputs   => [Unsigned_64'Asm_Input ("r", Func_ID),
                           Unsigned_64'Asm_Input ("r", Arg1),
                           Unsigned_64'Asm_Input ("r", Arg2),
                           Unsigned_64'Asm_Input ("r", Arg3)],
              Clobber  => "x0, x1, x2, x3, memory",
              Volatile => True);
      end if;
      return Ret;
   end Call_PSCI;

   function CPU_On
     (Target_MPIDR : Unsigned_64;
      Entry_Phys   : Unsigned_64;
      Context_ID   : Unsigned_64) return Integer_64
   is
      Func_ID : constant Unsigned_64 := 16#C400_0003#; -- PSCI_CPU_ON_64
   begin
      return Call_PSCI (Func_ID, Target_MPIDR, Entry_Phys, Context_ID);
   end CPU_On;

   procedure System_Off is
      Ign : Integer_64;
      pragma Unreferenced (Ign);
   begin
      --  PSCI_SYSTEM_OFF = 0x8400_0008
      Ign := Call_PSCI (16#8400_0008#, 0, 0, 0);

      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end System_Off;

   procedure System_Reset is
      Ign : Integer_64;
      pragma Unreferenced (Ign);
   begin
      --  PSCI_SYSTEM_RESET = 0x8400_0009
      Ign := Call_PSCI (16#8400_0009#, 0, 0, 0);

      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end System_Reset;

end PSCI;
