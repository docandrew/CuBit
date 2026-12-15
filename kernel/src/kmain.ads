-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2019 Jon Andrew
--
-- CuBitOS Entry Point / Main routine
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;

package kmain is

    ---------------------------------------------------------------------------
    -- Our kernel's Ada entry point. Jumped to from boot.asm (64-bit long mode)
    ---------------------------------------------------------------------------
    procedure kmain(magic : Unsigned_64; bootInfoPhysical : Unsigned_64)
        with Export => True, Convention => C, External_Name => "kmain";

    ---------------------------------------------------------------------------
    -- Application Processor (AP) entry point, aka SMP entry point
    ---------------------------------------------------------------------------
    procedure apEnter(cpuNum : in Unsigned_32)
        with Export => True, Convention => C, External_Name => "apEnter";
    Pragma No_Return (apEnter);

    -- 64-bit long-mode AP resume entry point for live kernel hot-swap (Slice 4)
    procedure apHotSwapResume
      (cpuNum        : in Unsigned_32;
       trampDataVirt : in System.Address)
        with Export => True, Convention => C, External_Name => "apHotSwapResume";
    pragma No_Return (apHotSwapResume);

    ---------------------------------------------------------------------------
    -- When we boot the other cores, we set this value so the CPU knows what
    -- CPU number they are
    ---------------------------------------------------------------------------
    startingCPU : Unsigned_32 := 0
        with Atomic, Export => True, External_Name => "startingCPU";
    -- One AP starts at a time; written by trampoline/AP, read by BSP.
    AP_Startup_Stage : Unsigned_32 := 0
        with Atomic, Export => True, External_Name => "ap_startup_stage";

end kmain;
