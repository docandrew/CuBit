------------------------------------------------------------------------------
--  CuBitOS — AArch64 Ada Last Chance Exception Handler
------------------------------------------------------------------------------
pragma Ada_2022;
with System;

package Last_Chance_Handler with SPARK_Mode => Off is

   procedure Last_Chance_Handler (Msg : System.Address; Line : Integer)
   with
      Export        => True,
      Convention    => C,
      No_Return     => True,
      External_Name => "__gnat_last_chance_handler";

end Last_Chance_Handler;
