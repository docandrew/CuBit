-------------------------------------------------------------------------------
-- CuBitOS — AArch64 Hotswap Watchdog Stub (hotswap_watchdog.ads)
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Hotswap_Watchdog with SPARK_Mode => Off is

   function Arm (Timeout_Ms : Unsigned_64 := 30_000) return Boolean is
      pragma Unreferenced (Timeout_Ms);
   begin
      return False;
   end Arm;

   function Disarm return Boolean is
   begin
      return False;
   end Disarm;

end Hotswap_Watchdog;
