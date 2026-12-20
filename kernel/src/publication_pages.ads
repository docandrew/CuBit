-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The kernel's side of the system publications (KERN-002,
-- shared/publications/system_publications.ads, docs/syscall-retirement.md):
-- system facts, the service registry and the wall clock.
--
-- @description
-- Three frames, written only here, mapped read-only and non-executable into
-- every process beside the clock page. Like the clock page, the frames are
-- the kernel's: not tracked, charged or freed with any process, and a grant
-- of them fails. Every value is one aligned word written with one store.
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System_Publications;
with Virtmem;

package Publication_Pages with
    SPARK_Mode => Off -- boot frame allocation and the kernel's page writes
is
    ---------------------------------------------------------------------------
    -- Publish_Facts
    -- BSP boot only, before the first process: allocates the pages and
    -- writes the system facts (CPU count, memory, boot framebuffer, clock
    -- diagnostic). The registry and wall clock start empty.
    ---------------------------------------------------------------------------
    procedure Publish_Facts;

    -- Map the pages into a new address space (fails before Publish_Facts).
    procedure Map (Root : in out Virtmem.P4; Success : out Boolean);

    -- The registry entry for Role: a process identity word, or
    -- System_Publications.No_Identity.
    procedure Set_Registered (Role     : System_Publications.Service_Role;
                              Identity : Unsigned_64);

    -- Clear every registry entry naming Identity (process teardown).
    procedure Clear_Identity (Identity : Unsigned_64);

    -- UTC milliseconds at monotonic zero, or 0 for unknown.
    procedure Set_Wall_Clock (Offset_Ms : Unsigned_64);

    -- Device-memory requests refused so far (Device_Memory_Diagnostics).
    procedure Set_Device_Memory_Denials (Count : Unsigned_64);

    -- User processes killed for a fault so far (Device_Memory_Diagnostics).
    procedure Set_Process_Kills (Count : Unsigned_64);

    -- RAM the buddy allocator manages grew (boot memory came back after its
    -- last reader, Modules / Boot_Reclaim): publish the new total.
    procedure Set_Memory_Bytes (Bytes : Unsigned_64);

    -- The kernel's screen diagnostics erased part of the handed-over boot
    -- framebuffer (Count times so far). One store; safe in interrupts.
    procedure Set_Scanout_Overwrites (Count : Unsigned_64);

    -- The boot display adapter is driven natively (1) or not (0).
    procedure Set_Boot_Display_Native (Native : Boolean);

    -- The futex pause's limit (User_Wait), 0 for none.
    procedure Set_User_Wait_Cycles (Cycles : Unsigned_64);

    -- Free physical memory, in bytes (a snapshot; Process refreshes it with
    -- the CPU-times page's copy).
    procedure Set_Free_Memory (Bytes : Unsigned_64);

    -- Publish live running com.cubit-os.kernel version, ABI, swap generation,
    -- physical load base, commit, and source hash into Facts_Page (called at
    -- cold boot and again in place on every live hot-swap takeover).
    procedure Publish_Kernel_Identity
      (Swap_Generation : Unsigned_64;
       Phys_Base       : Unsigned_64);
    procedure Refresh_Boot_Security_Flags;

    -- Hot-swap state snapshot (SEC_PUBLICATIONS).
    type Hot_Swap_Snapshot is record
        Facts_Phys      : Unsigned_64 := 0;
        Registry_Phys   : Unsigned_64 := 0;
        Wall_Clock_Phys : Unsigned_64 := 0;
    end record;

    procedure Export_Snapshot (Snap : out Hot_Swap_Snapshot);
    procedure Adopt_Snapshot (Snap : Hot_Swap_Snapshot);
end Publication_Pages;
