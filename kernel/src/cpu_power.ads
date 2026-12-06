-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Kernel Intel HWP / turbo / APERF-MPERF controller (PWR-002).
--
-- @description
-- Thin hardware adapter around the SPARK-proved CPU_Power_Policy. All MSR
-- accesses go through Msr_Safe so CPUs without HWP or APERF/MPERF (such as
-- QEMU) degrade cleanly without #GP panics.
--
-- Profile changes propagate to every online CPU lock-free via an atomic
-- target profile + monotonic generation counter and a reschedule IPI.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Platform_Power_ABI;

package CPU_Power with SPARK_Mode => Off is
   package ABI renames Platform_Power_ABI;

   --  Called once on CPU 0 after TSC calibration and IDT installation.
   procedure Init_BSP (TSC_Frequency_Hz : Unsigned_64);

   --  Called once on each AP during apEnter after IDT setup.
   procedure Init_AP (CPU : Natural);

   --  Apply the latest target profile on this CPU if its generation is behind.
   --  Safe to call from interrupt context (reschedule IPI or timer tick).
   procedure Sync_Local (CPU : Natural);

   --  Periodic per-CPU hook from Time.clockTick: ensures profile sync and
   --  samples IA32_APERF / IA32_MPERF at a bounded cadence.
   procedure Sample_Local (CPU : Natural; Now_Ms : Unsigned_64);

   --  Set the system CPU performance profile across all online CPUs.
   function Set_Profile (Profile : ABI.CPU_Profile) return ABI.CPU_Power_Status;

   --  Snapshot current HWP capabilities, active profile, and live effective MHz.
   function Query_Performance return ABI.CPU_Performance_Info;

end CPU_Power;
