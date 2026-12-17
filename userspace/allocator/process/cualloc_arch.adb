------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body CuAlloc_Arch with SPARK_Mode => Off is

   procedure Pause_Intrinsic with
     Import, Convention => Intrinsic, External_Name => "__builtin_ia32_pause";

   procedure Pause is
   begin
      Pause_Intrinsic;
   end Pause;

   procedure Get_Token (Me : out Unsigned_64) is
   begin
      System.Machine_Code.Asm
        ("rdfsbase %0", Outputs => Unsigned_64'Asm_Output ("=r", Me), Volatile => True);
   end Get_Token;

end CuAlloc_Arch;
