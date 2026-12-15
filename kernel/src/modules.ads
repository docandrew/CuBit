-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2021 Jon Andrew
--
-- Multiboot Module Loading. CuBit kernel modules are ELF binaries loaded by
-- GRUB and available here for our use. We use these to bootstrap required
-- user-mode OS features before the filesystem is available.
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with Process;


-- Physical memory, page tables and locks: kernel glue around the proved
-- Boot_Module_Lifetime.
package Modules with
    SPARK_Mode => Off
is
    ModuleException : exception;

    ---------------------------------------------------------------------------
    -- Boot module lifetime (Boot_Module_Lifetime). Every loader module is
    -- reserved exactly from boot. At setup the kernel releases each module
    -- nobody consumes; the boot image (init.img) is Shared: the device
    -- manager gets the root mapping of every page, MAP_INTO hands further
    -- read-only mappings out by offset, and each page goes back to the buddy
    -- allocator when its last mapping is released (Release_View) or its
    -- holder exits (Forget_Process). A released page is never mapped again.
    ---------------------------------------------------------------------------

    -- The physical pages of the boot image from byte Offset for Bytes, for
    -- MAP_INTO's boot-image kind: callers name an offset into the image,
    -- never a physical address. Valid only for a page-aligned Offset and a
    -- nonzero Bytes inside the image's pages. A check only: mapping them
    -- takes Acquire_Initrd_Pages, which also refuses released pages.
    procedure Initrd_Pages (Offset, Bytes : Unsigned_64;
                            Physical      : out Unsigned_64;
                            Valid         : out Boolean);

    -- MAP_INTO's boot-image kind: one more mapping of each page from byte
    -- Offset for Bytes (a page-aligned offset and a nonzero span inside the
    -- image's pages, none released). Physical is the first page. All or
    -- nothing; the caller installs the mappings, then reports them with
    -- Note_Mapped, or gives back those it did not install.
    procedure Acquire_Initrd_Pages (Offset, Bytes : Unsigned_64;
                                    Physical      : out Unsigned_64;
                                    Granted       : out Boolean);
    procedure Return_Initrd_Pages (Physical, Bytes : Unsigned_64);
    procedure Note_Mapped (Holder : Process.ProcessID; Pages : Unsigned_64);

    -- The holder's own boot-image mappings at Virtual, Bytes long (whole
    -- pages, at most Maximum_Release_Pages): removed, and every page whose
    -- last mapping that was goes to the buddy allocator. All or nothing:
    -- each page must be a present, read-only boot-image mapping.
    Maximum_Release_Pages : constant := 1024;
    procedure Release_View (Holder   : Process.ProcessID;
                            Virtual  : Unsigned_64;
                            Bytes    : Unsigned_64;
                            Released : out Boolean);

    -- The holder is gone (no CPU runs it; its page tables are about to be
    -- deleted): its boot-image mappings no longer count.
    procedure Forget_Process (Holder : Process.ProcessID);

    -- Diagnostics and tests: boot-module bytes returned so far.
    function Released_Bytes return Unsigned_64;

    ---------------------------------------------------------------------------
    -- setup
    -- See if GRUB has loaded any modules, and if so, print any information
    -- about them.
    ---------------------------------------------------------------------------
    procedure setup;

    -- Hot-swap state snapshot (SEC_BOOT_MODULES): preserves initrd physical
    -- span, Boot_Module_Lifetime refcount table, and per-process held counts.
    function Hot_Swap_State_Bytes return Unsigned_64;
    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64);
    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean);

end Modules;
