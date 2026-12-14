-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Hot-swappable kernel upgrade coordinator (CAP_KERNEL_UPGRADE,
-- docs/hot-swap-kernel.md).
--
-- @description
-- Owns the SPARK-proved Kernel_Upgrade_State lifecycle machine, ELF64 staging
-- into paging-decoupled buddy frames via shared SPARK ELF_Loader, transition
-- PML4 construction, W^X P4[508] trampoline cutover, Phase-A capsule admission
-- with Layer-1 pre-resume abort-back, and boot-module self-test probe.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Kernel_Upgrade_ABI;
with Process;
with Virtmem;

package Kernel_Upgrade with SPARK_Mode => Off is

    -- Kernel_Object_Calls dispatch on a CAP_KERNEL_UPGRADE handle.
    procedure Call
      (Caller   : Process.ProcessID;
       Readable : Boolean;
       Writable : Boolean;
       Request  : Process.Message;
       Reply    : out Process.Message);

    -- Stage an in-memory kernel ELF64 image into a fresh contiguous buddy
    -- block above 16 MiB (paging-decoupled physical base).
    procedure Stage_Raw_ELF
      (ELF_Virt  : System.Address;
       ELF_Bytes : Unsigned_64;
       Result    : out Kernel_Upgrade_ABI.Outcome);

    -- Abort a staged candidate image and free its buddy block.
    procedure Abort_Staged (Result : out Kernel_Upgrade_ABI.Outcome);

    -- Commit the staged candidate image: serialize capsule, build transition
    -- PML4, map W^X trampoline at P4[508], and jump to the new kernel.
    -- When Dry_Run_Abort is True, sets Header_Flags := 1 so the new kernel
    -- executes full Phase-A admission & relocation self-checks and triggers
    -- Layer-1 abort-back cleanly into this caller.
    procedure Commit_Staged
      (Dry_Run_Abort : Boolean;
       Result        : out Kernel_Upgrade_ABI.Outcome);

    -- Entry point called from kmain when boot.asm receives CUBITH01.
    -- Runs Phase-A pure validation (no secondary stack, no shared-state
    -- mutation); on failure or Dry_Run_Abort jumps straight back into the
    -- intact old kernel via Layer-1 abort-back.
    procedure Resume_From_Capsule (Capsule_Phys : Virtmem.PhysAddress);

    -- Optional Slice-2A boot probe: if cubit-boot supplied an extra boot
    -- module named "hotswap-next-kernel", stage it, execute live cutover
    -- through the W^X trampoline into the relocated new kernel, verify
    -- CUBITH01 + Kernel_Phys_Delta + Phase-A capsule admission, and return
    -- cleanly via Layer-1 abort-back so normal boot continues uninterrupted.
    procedure Run_Boot_Probe_If_Present;

end Kernel_Upgrade;
