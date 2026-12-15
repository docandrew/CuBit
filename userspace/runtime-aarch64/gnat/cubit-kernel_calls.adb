------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with CuBit.Call_Census;

package body CuBit.Kernel_Calls is

   function Call
     (Number : CuBit.Kernel_ABI.System_Call;
      A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0) return Unsigned_64
   is
      LF     : constant Character := ASCII.LF;
      Result : Unsigned_64;
   begin
      CuBit.Call_Census.Note (Number);
      Asm ("mov x8, %1" & LF &
           "mov x0, %2" & LF &
           "mov x1, %3" & LF &
           "mov x2, %4" & LF &
           "mov x3, %5" & LF &
           "mov x4, %6" & LF &
           "mov x5, %7" & LF &
           "mov x6, %8" & LF &
           "svc #0"     & LF &
           "mov %0, x0",
           Outputs  => Unsigned_64'Asm_Output ("=&r", Result),
           Inputs   => [Unsigned_64'Asm_Input ("r", Number),
                        Unsigned_64'Asm_Input ("r", A0),
                        Unsigned_64'Asm_Input ("r", A1),
                        Unsigned_64'Asm_Input ("r", A2),
                        Unsigned_64'Asm_Input ("r", A3),
                        Unsigned_64'Asm_Input ("r", A4),
                        Unsigned_64'Asm_Input ("r", A5),
                        Unsigned_64'Asm_Input ("r", A6)],
           Clobber  => "x0, x1, x2, x3, x4, x5, x6, x7, x8, memory",
           Volatile => True);
      return Result;
   end Call;

end CuBit.Kernel_Calls;
