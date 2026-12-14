-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Native 64-bit UEFI boot information adapter (backed by CuBit_Boot_Info).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

with MemoryAreas;
with Config;
with CuBit_Boot_Info;
with Boot_Modules;
with Boot_Framebuffer;
with Firmware_Tables;
with Physical_Ranges;

package Boot_Info with
    SPARK_Mode => On
is

    --  Scalar entry arguments (64-bit magic and physical pointer from
    --  cubit-boot) are validated before constructing a raw overlay.
    --  Snapshots all boot metadata into kernel-owned static storage.
    procedure Read_Information (Magic, Physical : Unsigned_64);

    --  Copy the retained validated CuBit_Boot_Info.Raw_Block for hot-swap
    --  serialization (SEC_PLATFORM_BOOT) after the loader metadata pages have
    --  been reclaimed.
    procedure Copy_Raw_Block
      (Dest  : out CuBit_Boot_Info.Raw_Block;
       Ready : out Boolean);

    --  Hot-swap resume: validate and adopt a CuBit_Boot_Info.Raw_Block from
    --  SEC_PLATFORM_BOOT without referencing the reclaimed loader pages.
    procedure Adopt_Raw_Block
      (Raw : CuBit_Boot_Info.Raw_Block;
       OK  : out Boolean);

    --  Hot-swap resume: reserve an extra page-aligned physical span [First, Limit)
    --  as BOOT_RESERVED so BootAllocator and BuddyAllocator never allocate over
    --  a relocated kernel image or adopted persistent publication frames.
    Max_Extra_Reservations : constant := 8;
    procedure Reserve_Hot_Swap_Range (First, Limit : Unsigned_64);

    --  Published only after complete module/map admission. Never returns
    --  loader pointers; payload physical pages stay reserved.
    function Boot_Module_Count return Boot_Modules.Module_Count;
    function Boot_Module (Index : Positive) return Boot_Modules.Image;

    --  Frozen framebuffer geometry (False on headless UEFI systems with no GOP).
    function Has_Graphics return Boolean;
    function Framebuffer return Boot_Framebuffer.Description;

    --  Validated ACPI root pointer (XSDT/RSDT) handed off from UEFI ConfigTable.
    function Firmware_Root return Firmware_Tables.Root_Result;

    --  Only retained firmware regions, never ordinary allocatable RAM.
    function Firmware_Readable (Base, Length : Unsigned_64) return Boolean;

    --  Entire aligned range is unambiguously ACPI-reclaim RAM in the boot map.
    function Firmware_Reclaim_Pages (Base, Length : Unsigned_64) return Boolean;

    --  Adds the UEFI loader's descriptions to the physical classification
    --  (CAP-001): every memory-map entry by kind, every boot module, and the
    --  GOP framebuffer (if present).
    procedure Describe_Physical_Ranges (M : in out Physical_Ranges.Map)
      with Pre  => not M.Sealed and then Physical_Ranges.Well_Formed (M),
           Post => not M.Sealed and then Physical_Ranges.Well_Formed (M);

    --  Loader metadata span (the single CuBit_Boot_Info block, rounded to whole
    --  pages), released back to the buddy allocator by Boot_Reclaim once
    --  getMemoryAreas has completed its snapshot.
    Maximum_Metadata_Spans : constant := 1;
    subtype Metadata_Count is Natural range 0 .. Maximum_Metadata_Spans;

    type Page_Span is record
        First, Limit : Boot_Modules.Address := 0;
    end record;

    function Loader_Metadata_Count return Metadata_Count;
    function Loader_Metadata (Index : Positive) return Page_Span;

    function Boot_Generation return Unsigned_32;
    function Min_Security_Version return Unsigned_32;
    function Secure_Boot_Enabled return Boolean;
    function Has_Trust_Anchor return Boolean;
    function Trust_Anchor_Embedded return Boolean;
    function Boot_Manifest_Signed return Boolean;
    function PreBoot_DMA_Protected return Boolean;
    function Boot_Trust_Anchor return CuBit_Boot_Info.Trust_Anchor_Record;
    function Has_Next_Trust_Anchor return Boolean;
    function Next_Trust_Anchor return CuBit_Boot_Info.Trust_Anchor_Record;

    Boot_Records : constant := 2;
    subtype Boot_Memory_Map is MemoryAreas.MemoryAreaArray
      (1 .. Config.MAX_BOOT_MEMORY_REGIONS + Boot_Records +
            Boot_Modules.Maximum_Modules + Maximum_Metadata_Spans +
            Max_Extra_Reservations);

    procedure getMemoryAreas
      (Areas                : out Boot_Memory_Map;
       Last                 : out Natural;
       Preserve_Live_Memory : Boolean := False);

end Boot_Info;
