-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Layer-3 Hot-Swap Hardware Watchdog (Intel 6300ESB PCI WDT, 8086:25AB).
--
-- @description
-- Arms a hardware watchdog right before live kernel cutover and disarms it on
-- Confirm_Healthy (or Layer-1 abort-back). If the new kernel hangs or crashes
-- before Confirm_Healthy, the hardware watchdog resets the machine so
-- cubit-boot's SPARK-proved STATE.CCL falls back to the previous generation.
-- Safe no-op on systems without an Intel 6300ESB watchdog device.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Hotswap_Watchdog with SPARK_Mode => Off is

   --  Arm the Intel 6300ESB watchdog for Timeout_Ms milliseconds (clamped to
   --  [1_000, 600_000] ms). Returns True if a 6300ESB device was found & armed.
   function Arm (Timeout_Ms : Unsigned_64 := 30_000) return Boolean;

   --  Disarm the Intel 6300ESB watchdog (called on Confirm_Healthy or Layer-1
   --  abort-back). Returns True if a 6300ESB device was found & disarmed.
   function Disarm return Boolean;

end Hotswap_Watchdog;
