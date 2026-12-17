-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2019 Jon Andrew
-- Copyright (C) 2026 Jon Andrew
--
-- Virtual Memory / Paging Routines (AArch64 VMSAv8-64 4 KiB granule)
--
-- 4-level translation (L0=P4, L1=P3, L2=P2, L3=P1):
--   - TTBR0_EL1: user lower half (0x0000_0000_0000_0000 .. 0x0000_FFFF_FFFF_FFFF)
--   - TTBR1_EL1: kernel higher half (LINEAR_BASE + KERNEL_BASE + Kernel_Window)
-------------------------------------------------------------------------------
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;
with Interfaces; use Interfaces;

with Util; use Util;

package Virtmem
    with SPARK_Mode => On
is
    -- 4K page translations
    FRAME_SHIFT      : constant := 12;
    PAGE_SHIFT       : constant := FRAME_SHIFT;
    FRAME_SIZE       : constant := 2**FRAME_SHIFT;
    PAGE_SIZE        : constant := FRAME_SIZE;

    -- For rounding an address down to nearest page (for mapping page faults)
    PAGE_MASK        : constant := 16#FFFF_FFFF_FFFF_F000#;

    -- 2-MByte page translations (L2 block)
    BIG_FRAME_SHIFT  : constant := 21;
    BIG_FRAME_SIZE   : constant := 2**BIG_FRAME_SHIFT;
    BIG_PAGE_SIZE    : constant := BIG_FRAME_SIZE;

    -- 1-GByte page translations (L1 block)
    HUGE_FRAME_SHIFT : constant := 30;
    HUGE_FRAME_SIZE  : constant := 2**HUGE_FRAME_SHIFT;
    HUGE_PAGE_SIZE   : constant := HUGE_FRAME_SIZE;

    -- Number of entries in a page table. 512 * 64bits/entry = 4096
    NUM_PAGE_TABLE_ENTRIES : constant := 512;

    -- Index into a page table
    type PageTableIndex is new Integer range 0 .. NUM_PAGE_TABLE_ENTRIES - 1;

    -- Offset into a page
    type PageOffset     is new Integer range 0 .. PAGE_SIZE - 1;
    type BigPageOffset  is new Integer range 0 .. BIG_PAGE_SIZE - 1;
    type HugePageOffset is new Integer range 0 .. HUGE_PAGE_SIZE - 1;

    -- Abstract portable page flags translated to AArch64 VMSAv8-64 attributes
    -- by makePTE / makeBigPTE.
    PG_EMPTY            : constant := 0;
    PG_UNUSED           : constant := 0;
    PG_PRESENT          : constant := 2**0;
    PG_WRITABLE         : constant := 2**1;
    PG_USER             : constant := 2**2;
    PG_WRITETHROUGH     : constant := 2**3;
    PG_CACHEDISABLED    : constant := 2**4;
    PG_ACCESSED         : constant := 2**5;
    PG_DIRTY            : constant := 2**6;
    PG_SIZE             : constant := 2**7;
    PG_GLOBAL           : constant := 2**8;
    PG_NXE              : constant := 2**63;

    PG_PAT              : constant := 2**12;

    -- Predefined flags
    PG_KERNELCODE       : constant := PG_PRESENT + PG_GLOBAL;
    PG_KERNELDATA       : constant := PG_PRESENT + PG_GLOBAL + PG_WRITABLE + PG_NXE;
    PG_KERNELDATARO     : constant := PG_PRESENT + PG_GLOBAL + PG_NXE;
    PG_USERCODE         : constant := PG_PRESENT + PG_USER;
    PG_USERDATA         : constant := PG_PRESENT + PG_WRITABLE + PG_USER + PG_NXE;
    PG_USERDATARO       : constant := PG_PRESENT + PG_USER + PG_NXE;

    -- Device-nGnRnE (MAIR Attr0 = 0x00)
    PG_IO               : constant := PG_PRESENT + PG_GLOBAL + PG_WRITABLE + PG_NXE +
                                        PG_WRITETHROUGH + PG_CACHEDISABLED;

    PG_USERIO           : constant := PG_PRESENT + PG_USER + PG_WRITABLE + PG_NXE +
                                        PG_WRITETHROUGH + PG_CACHEDISABLED;

    -- Normal NC / WC (MAIR Attr2 = 0x44)
    PG_IO_WC            : constant := PG_PRESENT + PG_GLOBAL + PG_WRITABLE + PG_NXE +
                                        PG_WRITETHROUGH + PG_CACHEDISABLED + PG_PAT;

    PG_USERIO_WC        : constant := PG_PRESENT + PG_USER + PG_WRITABLE + PG_NXE +
                                        PG_WRITETHROUGH + PG_CACHEDISABLED + PG_PAT;

    -- 47-bit physical limit so LINEAR_BASE + PhysAddress fits in 48-bit TTBR1 VA.
    MAX_PHYS_ADDRESS : constant := 2**47 - 1;

    subtype PhysAddress is Integer_Address range 0 .. MAX_PHYS_ADDRESS;

    MAX_PHYS_ADDRESSABLE : PhysAddress := 0;
    MAX_PHYS_USABLE      : PhysAddress := 0;

    subtype VirtAddress is Integer_Address;

    type PFN is new Unsigned_64
        range 0 .. Unsigned_64(PhysAddress'Last) / PAGE_SIZE;

    type BigPFN is new PFN
        range 0 .. PFN(PhysAddress'Last / BIG_PAGE_SIZE) with Size => 64;

    type HugePFN is new PFN
        range 0 .. PFN(PhysAddress'Last / HUGE_PAGE_SIZE) with Size => 64;

    -- AArch64 VMSAv8-64 4 KiB granule descriptor fields:
    --   MAIR_EL1: Attr0 = 0x00 (Device-nGnRnE), Attr1 = 0xFF (Normal WB-WA),
    --             Attr2 = 0x44 (Normal NC/WC).
    type AttrIndexType is new Unsigned_8 range 0 .. 7;
    type ShareabilityType is new Unsigned_8 range 0 .. 3;
    type Res0HiType is new Unsigned_8 range 0 .. 31;
    type UpperAttrsType is new Unsigned_16 range 0 .. 511;

    ATTR_DEVICE_nGnRnE : constant AttrIndexType := 0;
    ATTR_NORMAL_WB     : constant AttrIndexType := 1;
    ATTR_NORMAL_NC     : constant AttrIndexType := 2;

    SH_NON_SHAREABLE   : constant ShareabilityType := 0;
    SH_OUTER_SHAREABLE : constant ShareabilityType := 2;
    SH_INNER_SHAREABLE : constant ShareabilityType := 3;

    type PageTableEntry is
    record
        valid       : Boolean          := False;
        tableOrPage : Boolean          := False;
        attrIndx    : AttrIndexType    := 0;
        ns          : Boolean          := False;
        apUser      : Boolean          := False;
        apReadOnly  : Boolean          := False;
        sh          : ShareabilityType := 0;
        af          : Boolean          := False;
        nG          : Boolean          := False;
        pgNum       : PFN              := 0;
        res0        : Res0HiType       := 0;
        contiguous  : Boolean          := False;
        pxn         : Boolean          := False;
        uxn         : Boolean          := False;
        upperAttrs  : UpperAttrsType   := 0;
    end record with Size => 64, Convention => C;

    for PageTableEntry use
    record
        valid       at 0 range 0  .. 0;
        tableOrPage at 0 range 1  .. 1;
        attrIndx    at 0 range 2  .. 4;
        ns          at 0 range 5  .. 5;
        apUser      at 0 range 6  .. 6;
        apReadOnly  at 0 range 7  .. 7;
        sh          at 0 range 8  .. 9;
        af          at 0 range 10 .. 10;
        nG          at 0 range 11 .. 11;
        pgNum       at 0 range 12 .. 46;
        res0        at 0 range 47 .. 51;
        contiguous  at 0 range 52 .. 52;
        pxn         at 0 range 53 .. 53;
        uxn         at 0 range 54 .. 54;
        upperAttrs  at 0 range 55 .. 63;
    end record;

    EMPTY_PTE : constant PageTableEntry := (others => <>);

    -- Descriptor query helpers for AArch64 VMSAv8-64 entries
    function isPresent (E : PageTableEntry) return Boolean is (E.valid) with Inline;
    function isTable (E : PageTableEntry) return Boolean is
        (E.valid and then E.tableOrPage) with Inline;
    function isBlock (E : PageTableEntry) return Boolean is
        (E.valid and then not E.tableOrPage) with Inline;
    function isPage (E : PageTableEntry) return Boolean is
        (E.valid and then E.tableOrPage) with Inline;
    function isWritable (E : PageTableEntry) return Boolean is
        (E.valid and then not E.apReadOnly) with Inline;
    function isUser (E : PageTableEntry) return Boolean is
        (E.valid and then E.apUser) with Inline;
    function isUserExec (E : PageTableEntry) return Boolean is
        (E.valid and then E.apUser and then not E.uxn) with Inline;
    procedure clearPresent (E : in out PageTableEntry) with Inline;

    type P4 is array (PageTableIndex) of PageTableEntry
        with Alignment => PAGE_SIZE, Size => 512*64, Convention => C;

    type P3 is array (PageTableIndex) of PageTableEntry
        with Alignment => PAGE_SIZE, Size => 512*64, Convention => C;

    type P2 is array (PageTableIndex) of PageTableEntry
        with Alignment => PAGE_SIZE, Size => 512*64, Convention => C;

    type P1 is array (PageTableIndex) of PageTableEntry
        with Alignment => PAGE_SIZE, Size => 512*64, Convention => C;

    PageTableLevelException : exception;

    function getP4Index (virtAddr : in VirtAddress) return PageTableIndex;
    function getP3Index (virtAddr : in VirtAddress) return PageTableIndex;
    function getP2Index (virtAddr : in VirtAddress) return PageTableIndex;
    function getP1Index (virtAddr : in VirtAddress) return PageTableIndex;

    function getOffset (virtAddr : in VirtAddress) return PageOffset;

    function isCanonical (virtAddr : in VirtAddress) return Boolean;

    -- Read active TTBR0_EL1 user root (physical 4 KiB-aligned base)
    function getActiveP4 return PhysAddress;

    -- Write active TTBR0_EL1 (leaving TTBR1_EL1 intact)
    procedure setActiveP4 (p4Phys : in PhysAddress);

    function PFNToAddr (page : in PFN) return PhysAddress with
        Post => PFNToAddr'Result = PhysAddress (page) * FRAME_SIZE;

    function BigPFNToAddr (page : in BigPFN) return PhysAddress;

    function addrToPFN (addr : in PhysAddress) return PFN;

    function vaddrToPFN (addr : in System.Address) return PFN with
        Pre => To_Integer (addr) >= LINEAR_BASE;
    function vaddrToPFN (addr : in VirtAddress) return PFN with
        Pre => addr >= LINEAR_BASE;

    function addrToBigPFN (addr : in PhysAddress) return BigPFN;

    function bigPFNToPFN (bigPage : in BigPFN) return PFN with
        Post => bigPFNToPFN'Result = PFN (bigPage) * 2 ** (BIG_FRAME_SHIFT - FRAME_SHIFT);

    function PFNToBigPFN (page : in PFN) return BigPFN;

    generic
        type PN is array (PageTableIndex) of PageTableEntry;
    procedure zeroize (table : in out PN);

    generic
        type PN is array (PageTableIndex) of PageTableEntry;
    function getNextTable (table : in PN; index : PageTableIndex)
        return PhysAddress with
        Post => getNextTable'Result mod FRAME_SIZE = 0;

    generic
        type PN is array (PageTableIndex) of PageTableEntry;
        with procedure allocate (newframe : out PhysAddress);
        flags : Unsigned_64;
        pragma Unreferenced (flags);
    procedure createNextTable (table     : in out PN;
                               index     : in PageTableIndex;
                               tableAddr : out PhysAddress);

    generic
        with procedure allocate (newframe : out PhysAddress);
    procedure mapPage (phys    : in PhysAddress;
                       virt    : in VirtAddress;
                       flags   : in Unsigned_64;
                       myP4    : in out P4;
                       success : out Boolean);

    generic
        with procedure allocate (newframe : out PhysAddress);
    procedure mapBigPage (phys    : in PhysAddress;
                          virt    : in VirtAddress;
                          flags   : in Unsigned_64;
                          myP4    : in out P4;
                          success : out Boolean);

    procedure unmapPage (virt    : in VirtAddress;
                         myP4    : in P4;
                         success : out Boolean);

    function tableWalk (virt : in VirtAddress; myP4 : in P4;
                        Allow_Big : Boolean := False)
        return PhysAddress;

    generic
        with procedure free (frame : in PhysAddress);
    procedure deleteP4 (myP4 : in out P4);

    generic
        with procedure free (frame : in PhysAddress);
    procedure deleteP3 (myP3 : in out P3);

    generic
        with procedure free (frame : in PhysAddress);
    procedure deleteP2 (myP2 : in out P2);

    function makeTablePTE (tableFrame : in PFN) return PageTableEntry;

    function makePTE (frame : in PFN;
                      flags : in Unsigned_64) return PageTableEntry;

    function makeBigPTE (bigFrame : in BigPFN;
                         flags    : in Unsigned_64) return PageTableEntry;

    VirtualMemoryException : exception;

    function V2P (virtAddr : in VirtAddress) return PhysAddress with
        Inline,
        Pre => virtAddr >= LINEAR_BASE;

    function V2P (virtAddr : in System.Address) return PhysAddress with
        Inline,
        Pre => To_Integer(virtAddr) >= LINEAR_BASE;

    function P2V (physAddr : in PhysAddress) return VirtAddress with
        Inline,
        Post => P2V'Result >= LINEAR_BASE and then
                P2V'Result = physAddr + LINEAR_BASE;

    function P2Va (physAddr : in PhysAddress) return System.Address with
        Inline,
        Post => To_Integer(P2Va'Result) >= LINEAR_BASE;

    Kernel_Phys_Delta : PhysAddress
        with Import, Convention => C, External_Name => "cubit_kernel_phys_delta";

    -- AArch64 physical layout constants (matching boot_arch.adb & linker_aarch64.ld)
    RAM_BASE            : constant Integer_Address := 16#4000_0000#;
    KERNEL_PHYS         : constant Integer_Address := 16#4020_0000#;

    function K2P (kernAddr : in VirtAddress) return PhysAddress with
        Inline,
        Pre => kernAddr >= KERNEL_BASE;

    function K2P (kernAddr : in System.Address) return PhysAddress with
        Inline,
        Pre => To_Integer(kernAddr) >= KERNEL_BASE;

    function P2K (physAddr : in PhysAddress) return VirtAddress with
        Inline,
        Pre => physAddr >= RAM_BASE + Kernel_Phys_Delta;

    -- Bootstrap window mapped by cubit-boot (0 .. 5 GiB, covering QEMU virt RAM)
    BOOTSTRAP_PHYSICAL_LIMIT : constant Integer_Address := 16#1_4000_0000#;

    -- Legacy x86-style stack constants kept below RAM_BASE so BootAllocator
    -- does not skip usable RAM above 0x4000_0000; kernel image/boot_stack are
    -- reserved explicitly via KERNEL_START_VIRT .. KERNEL_END_VIRT.
    STACK_TOP           : constant Integer_Address := 16#FFFF_8000_0100_0000#;
    STACK_BOTTOM        : constant Integer_Address := 16#FFFF_8000_0080_0000#;

    -- Higher-half linear-mapped base address (TTBR1_EL1 L0[256])
    LINEAR_BASE         : constant Integer_Address := 16#FFFF_8000_0000_0000#;

    -- Kernel text/data higher-half base (TTBR1_EL1 L0[511]->L1[510])
    KERNEL_BASE         : constant Integer_Address := 16#FFFF_FFFF_8000_0000#;

    DMA_REGION_START    : constant Integer_Address := 16#FFFF_8000_0100_0000#;
    DMA_REGION_END      : constant Integer_Address := 16#FFFF_8000_0400_0000#;

    LINEAR_PHYSICAL_LIMIT : constant := 2 ** 44;
    LINEAR_REGION_PHYS : Integer_Address range 0 .. LINEAR_PHYSICAL_LIMIT - 1;
    LINEAR_REGION_VIRT : Integer_Address range LINEAR_BASE .. (LINEAR_BASE + LINEAR_PHYSICAL_LIMIT - 1);

    stextAP : Symbol
        with Import => True, Convention => C, External_Name => "stext_ap";

    etextAP : Symbol
        with Import => True, Convention => C, External_Name => "etext_ap";

    stext : Symbol
        with Import => True, Convention => C, External_Name => "stext";

    etext : Symbol
        with Import => True, Convention => C, External_Name => "etext";

    srodata : Symbol
        with Import => True, Convention => C, External_Name => "srodata";

    erodata : Symbol
        with Import => True, Convention => C, External_Name => "erodata";

    sdata : Symbol
        with Import => True, Convention => C, External_Name => "sdata";

    edata : Symbol
        with Import => True, Convention => C, External_Name => "edata";

    sbss : Symbol
        with Import => True, Convention => C, External_Name => "sbss";

    ebss : Symbol
        with Import => True, Convention => C, External_Name => "ebss";

    KERNEL_START_VIRT : Symbol
        with Import => True, Convention => C, External_Name => "KERNEL_START_VIRT";

    KERNEL_END_VIRT : Symbol
        with Import => True, Convention => C, External_Name => "KERNEL_END_VIRT";

end Virtmem;
