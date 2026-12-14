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
with MemoryAreas;
with Process;
with Virtmem;

package Kernel_Upgrade with SPARK_Mode => Off is

    type Resume_Mode is (Resume_None, Resume_Early_Boot, Resume_Live_System);

    -- Kernel_Object_Calls dispatch on a CAP_KERNEL_UPGRADE handle.
    procedure Call
      (Caller   : Process.ProcessID;
       Readable : Boolean;
       Writable : Boolean;
       Request  : Process.Message;
       Reply    : out Process.Message);

    -- Stage an in-memory kernel ELF64 image into a fresh contiguous buddy
    -- block above 16 MiB (paging-decoupled physical base). When a trust anchor
    -- is enrolled (Kernel_Crypto.Has_Trust_Anchor) or Sig_Bytes > 0, enforces
    -- fail-closed FIPS 140-3 signature verification (Ed25519 / ECDSA P-384).
    procedure Stage_Raw_ELF
      (ELF_Virt  : System.Address;
       ELF_Bytes : Unsigned_64;
       Result    : out Kernel_Upgrade_ABI.Outcome;
       Sig_Virt  : System.Address := System.Null_Address;
       Sig_Bytes : Unsigned_64    := 0);

    -- Abort a staged candidate image and free its buddy block.
    procedure Abort_Staged (Result : out Kernel_Upgrade_ABI.Outcome);

    -- Commit the staged candidate image for early-boot probes (Dry_Run_Abort
    -- or Early_Boot_Takeover).
    procedure Commit_Staged
      (Dry_Run_Abort       : Boolean;
       Early_Boot_Takeover : Boolean := False;
       Result              : out Kernel_Upgrade_ABI.Outcome);

    -- Live userspace-preserving hot-swap cutover: raises syscall-entry barrier,
    -- drains active syscalls/Interrupt_Windows/Reaper, snapshots all 22 live
    -- kernel subsystems into a dynamic buddy capsule, switches through the W^X
    -- P4[508] trampoline into relocated Kernel B, and resumes live userspace.
    -- Returns only on pre-resume error or Layer-1 abort-back.
    procedure Commit_Live_Staged
      (Commit_Caller : Process.ThreadID;
       Result        : out Kernel_Upgrade_ABI.Outcome;
       Watchdog_Ms   : Unsigned_32 := 15_000);

    -- Entry point called from kmain when boot.asm receives CUBITH01.
    -- Runs Phase-A pure validation (no secondary stack, no shared-state
    -- mutation); on failure or Dry_Run_Abort jumps straight back into the
    -- intact old kernel via Layer-1 abort-back.
    procedure Resume_From_Capsule
      (Capsule_Phys : Virtmem.PhysAddress;
       Mode         : out Resume_Mode);

    -- Phase-B live system rehydration (called by kmain after CPUID, SMEP/SMAP,
    -- PerCPUData.setup, SS_Init, Interrupts.setup, User_Wait, and
    -- Boot_Info.getMemoryAreas when Resume_From_Capsule returned
    -- Resume_Live_System). Adopts all 22 subsystems, builds Kernel B's strict
    -- W^X kernelP4 via adopted BuddyAllocator, refreshes user P4s/guard pages/
    -- continuations, and frees cutover scratch resources.
    procedure Complete_Live_Takeover
      (Areas      : in MemoryAreas.MemoryAreaArray;
       Idle_Entry : System.Address);

    -- SMP AP scheduler release barrier in Kernel B (Slice 4): APs wait after
    -- leaving the trampoline until CPU 0 finishes unmapping P4[508] and freeing
    -- cutover scratch frames, then all CPUs enter Scheduler.schedule together.
    procedure Release_AP_Schedulers;
    procedure Wait_For_AP_Scheduler_Gate;

    -- Returns True after Resume_From_Capsule adopted Kernel A's persistent
    -- Kernel_Log ring frames; kmain calls Adopt_Kernel_Log after
    -- BuddyAllocator.setup instead of allocating a fresh ring.
    function Has_Adopted_Log return Boolean;
    procedure Adopt_Kernel_Log;

    -- Optional Slice-2A/2B-1 early-boot probes:
    --   "hotswap-next-kernel"     -> Dry-run cutover + Layer-1 abort-back
    --   "hotswap-takeover-kernel" -> Forward Phase-B early-boot takeover
    procedure Run_Boot_Probe_If_Present;

    -- Optional Slice-2B-2 live userspace-preserving hot-swap probe:
    --   "hotswap-live-kernel"     -> Spawns a kernel worker that waits for
    --                                userspace services to come up, then runs
    --                                Commit_Live_Staged into relocated Kernel B.
    procedure Start_Live_Swap_Probe_If_Present;

end Kernel_Upgrade;
