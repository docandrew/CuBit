-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The kernel log ring (Kernel_Log) mapped into its one reader.
--
-- @description
-- The log service reads the ring (Map_Logstore_Label Call with the logstore
-- notification capability): every page of it read-only and non-executable at
-- Kernel_Log_Publication.Page_Address. No other process ever has it: the
-- ring holds every process's crash output and the kernel's diagnostics.
-- The frames are persistent buddy-allocated kernel pages (not kernel .bss):
-- never charged to, tracked with or freed with the reader (its teardown
-- frees page tables, not leaves), and safe to adopt unchanged across a
-- kernel hot-swap.
-------------------------------------------------------------------------------
with Process;
with Virtmem;

package Kernel_Log_Mapping with
    SPARK_Mode => Off -- page-table writes
is
    -- Allocate persistent buddy frames for the kernel log header (1 frame)
    -- and record table (Record_Pages contiguous frames), zero them, and
    -- promote Kernel_Log off its reclaimable early-boot .bss ring.
    -- Called once during BSP boot after BuddyAllocator.setup and before
    -- Boot_Reclaim.Retire_Boot_Allocator.
    procedure Setup;

    -- Hot-swap resume: adopt existing buddy frames without re-allocating or
    -- copying early-boot records.
    procedure Adopt (Header_Phys, Records_Phys : Virtmem.PhysAddress);

    function Header_Physical return Virtmem.PhysAddress;
    function Records_Physical return Virtmem.PhysAddress;

    -- Mapped is False only if a page could not be mapped; the registration
    -- is then refused, so a registered log service can always read it.
    procedure Map_Into (Reader : Process.ProcessID; Mapped : out Boolean);
end Kernel_Log_Mapping;
