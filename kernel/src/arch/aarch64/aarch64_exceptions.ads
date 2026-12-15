------------------------------------------------------------------------------
--  CuBitOS — AArch64 Exception and IRQ Dispatch
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package AArch64_Exceptions with SPARK_Mode => Off is

   procedure Handle_Exception
     (Vector_Kind : Unsigned_64;
      Frame_Addr  : System.Address)
   with
      Export        => True,
      Convention    => C,
      External_Name => "aarch64_handle_exception";

end AArch64_Exceptions;
