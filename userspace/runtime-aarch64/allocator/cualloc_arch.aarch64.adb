------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body CuAlloc_Arch with SPARK_Mode => Off is

   procedure Pause is
   begin
      System.Machine_Code.Asm ("yield", Volatile => True);
   end Pause;

   procedure Get_Token (Me : out Unsigned_64) is
   begin
      System.Machine_Code.Asm
        ("mrs %0, tpidr_el0", Outputs => Unsigned_64'Asm_Output ("=r", Me), Volatile => True);
   end Get_Token;

end CuAlloc_Arch;
