------------------------------------------------------------------------------
--  CuBitOS — AArch64 PIT Stub (no 8253/8254 PIT on ARM64; ARM Timer used)
------------------------------------------------------------------------------
pragma Ada_2022;

package body timer_pit with
   SPARK_Mode => On
is

   procedure setupPIT is
   begin
      null;
   end setupPIT;

   procedure enable is
   begin
      null;
   end enable;

   procedure disable is
   begin
      null;
   end disable;

end timer_pit;
