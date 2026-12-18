-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2019 Jon Andrew
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Virtual Memory Manager (AArch64 VMSAv8-64 TTBR1_EL1 / TTBR0_EL1)
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;

with BootAllocator;
with BuddyAllocator;
with PL011;
with TLB_Context;
with TLB_Shootdown;

package body Mem_mgr is
    RemapException : exception;

    -- Primary kernel higher-half page table root (loaded into TTBR1_EL1).
    kernelP4 : aliased Virtmem.P4 with Alignment => Virtmem.PAGE_SIZE;

    -- MAIR_EL1:
    --   Attr0 = 0x00 (Device-nGnRnE)
    --   Attr1 = 0xFF (Normal WB-WA)
    --   Attr2 = 0x44 (Normal NC/WC)
    MAIR_AARCH64 : constant Unsigned_64 := 16#0000_0000_0044_FF00#;

    procedure Ensure_MAIR is
    begin
        Asm ("msr mair_el1, %0" & ASCII.LF & ASCII.HT & "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", MAIR_AARCH64),
             Volatile => True,
             Clobber  => "memory");
    end Ensure_MAIR;

    procedure Data_Sync_Barrier is
    begin
        Asm ("dsb ishst" & ASCII.LF & ASCII.HT & "isb",
             Volatile => True,
             Clobber  => "memory");
    end Data_Sync_Barrier;

    procedure determineFlagsAndMapFrame (frame : in Virtmem.PFN) is
        procedure mapPage is new Virtmem.mapPage (allocate);

        ok           : Boolean;
        fromPhys     : constant Virtmem.PhysAddress := Virtmem.PFNToAddr (frame);
        toVirtLinear : constant Virtmem.VirtAddress := Virtmem.P2V (fromPhys);
    begin
        if frame in kernelTextPages then
            mapPage (fromPhys,
                     toVirtLinear,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);
            if not ok then
                raise RemapException with "Unable to map text page to linear region";
            end if;

            mapPage (fromPhys,
                     Virtmem.P2K (fromPhys),
                     Virtmem.PG_KERNELCODE,
                     kernelP4,
                     ok);

        elsif frame in kernelROPages then
            mapPage (fromPhys,
                     toVirtLinear,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);
            if not ok then
                raise RemapException with "Unable to map R/O page to linear region";
            end if;

            mapPage (fromPhys,
                     Virtmem.P2K (fromPhys),
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);

        elsif frame in kernelRWPages then
            mapPage (fromPhys,
                     toVirtLinear,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);
            if not ok then
                raise RemapException with "Unable to map R/W page to linear region";
            end if;

            mapPage (fromPhys,
                     Virtmem.P2K (fromPhys),
                     Virtmem.PG_KERNELDATA,
                     kernelP4,
                     ok);

        else
            mapPage (fromPhys,
                     toVirtLinear,
                     Virtmem.PG_KERNELDATA,
                     kernelP4,
                     ok);
        end if;

        if not ok then
            raise RemapException with "Unable to map page to linear or kernel region";
        end if;
    end determineFlagsAndMapFrame;

    procedure mapBigFrameAsSmallFrames (bigFrame : in Virtmem.BigPFN) is
        procedure determineFlagsAndMapFrame is new
            Mem_mgr.determineFlagsAndMapFrame (allocate);
        use type Virtmem.PFN;

        startFrame : constant Virtmem.PFN := Virtmem.bigPFNToPFN (bigFrame);
        endFrame   : constant Virtmem.PFN := startFrame + 511;
    begin
        for frame in startFrame .. endFrame loop
            determineFlagsAndMapFrame (frame);
        end loop;
    end mapBigFrameAsSmallFrames;
    pragma Unreferenced (mapBigFrameAsSmallFrames);

    procedure mapBigFrame (bigFrame : in Virtmem.BigPFN;
                           flags    : in Unsigned_64 := Virtmem.PG_KERNELDATA) is
        fromPhys     : constant Virtmem.PhysAddress := Virtmem.BigPFNToAddr (bigFrame);
        toVirtLinear : constant Virtmem.VirtAddress := Virtmem.P2V (fromPhys);
        ok           : Boolean;

        procedure mapBigPage is new Virtmem.mapBigPage (allocate);
    begin
        mapBigPage (fromPhys,
                    toVirtLinear,
                    flags,
                    kernelP4,
                    ok);

        if not ok then
            raise RemapException with "Unable to map big page to linear region";
        end if;
    end mapBigFrame;

    function isBigFrameAligned (addr : in Virtmem.PhysAddress)
        return Boolean with SPARK_Mode => On
    is
    begin
        return Unsigned_64 (addr) mod Unsigned_64 (Virtmem.BIG_FRAME_SIZE) = 0;
    end isBigFrameAligned;

    procedure mapArea (area : in MemoryAreas.MemoryArea) is
        use type Virtmem.PFN;

        procedure mapBigFrame is new Mem_mgr.mapBigFrame (allocate);
        procedure determineFlagsAndMapFrame is new
            Mem_mgr.determineFlagsAndMapFrame (allocate);

        curFrame        : Virtmem.PFN;
        curAddr         : Virtmem.PhysAddress;
        kernelStartPhys : constant Virtmem.PhysAddress :=
            Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address));
        kernelEndPhys   : constant Virtmem.PhysAddress :=
            Virtmem.K2P (To_Integer (Virtmem.KERNEL_END_VIRT'Address));
        coldStartPhys   : constant Virtmem.PhysAddress := Virtmem.KERNEL_PHYS;
        coldEndPhys     : constant Virtmem.PhysAddress :=
            coldStartPhys + (kernelEndPhys - kernelStartPhys);
    begin
        curFrame := Virtmem.addrToPFN (area.startAddr);

        mapFramesInArea : loop
            curAddr := Virtmem.PFNToAddr (curFrame);

            if isBigFrameAligned (curAddr) and then
               area.endAddr - curAddr >= (Virtmem.BIG_FRAME_SIZE - 1) and then
               curAddr >= Virtmem.V2P (Virtmem.STACK_TOP) and then
               (curAddr + Virtmem.BIG_FRAME_SIZE - 1 < kernelStartPhys or else
                curAddr >= kernelEndPhys) and then
               (curAddr + Virtmem.BIG_FRAME_SIZE - 1 < coldStartPhys or else
                curAddr >= coldEndPhys)
            then
                mapBigFrame (Virtmem.addrToBigPFN (curAddr));
                curFrame := curFrame + 512;
            else
                determineFlagsAndMapFrame (curFrame);
                curFrame := curFrame + 1;
            end if;

            exit mapFramesInArea when
                curFrame > Virtmem.addrToPFN (area.endAddr);
        end loop mapFramesInArea;
    end mapArea;

    -- Split a 2 MiB L2 block in kernelP4 containing physAddr into 512 4 KiB
    -- L3 pages if needed before updating a single 4 KiB slot (e.g. mapIOFrame).
    generic
        with procedure allocate (newFrame : out Virtmem.PhysAddress);
    procedure splitBlockForFrame (physAddr : in Virtmem.PhysAddress;
                                    ok       : out Boolean);

    procedure splitBlockForFrame (physAddr : in Virtmem.PhysAddress;
                                    ok       : out Boolean)
    is
        use Virtmem;
        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);

        virt    : constant VirtAddress := P2V (physAddr);
        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;
        p1Phys : PhysAddress;
    begin
        ok := True;
        p3Addr := getP3 (kernelP4, p4Index);
        if p3Addr = 0 then
            return;
        end if;

        declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, p3Index);
        end;
        if p2Addr = 0 then
            return;
        end if;

        declare
            myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
        begin
            if not isBlock (myP2 (p2Index)) then
                return;
            end if;

            allocate (p1Phys);
            if p1Phys = 0 then
                ok := False;
                return;
            end if;

            declare
                oldBlock  : constant PageTableEntry := myP2 (p2Index);
                bigBase   : constant PhysAddress :=
                    PFNToAddr (oldBlock.pgNum and not PFN'(511));
                newP1     : P1 with Import, Address => To_Address (P2V (p1Phys));
                subEntry  : PageTableEntry := oldBlock;
            begin
                subEntry.tableOrPage := True;
                for i in PageTableIndex loop
                    subEntry.pgNum := addrToPFN (bigBase) + PFN (i);
                    newP1 (i) := subEntry;
                end loop;
            end;

            Data_Sync_Barrier;
            myP2 (p2Index) := makeTablePTE (addrToPFN (p1Phys));
            Data_Sync_Barrier;
        end;
    end splitBlockForFrame;

    procedure mapIOArea (area  : in MemoryAreas.MemoryArea;
                         flags : in Unsigned_64 := Virtmem.PG_IO) is
        ok       : Boolean;
        startPFN : constant Virtmem.PFN := Virtmem.addrToPFN (area.startAddr);
        endPFN   : constant Virtmem.PFN := Virtmem.addrToPFN (area.endAddr);

        function mapIOFrame is new Mem_mgr.mapIOFrame (allocate);
    begin
        for frame in startPFN .. endPFN loop
            ok := mapIOFrame (Virtmem.PFNToAddr (frame), flags);
            if not ok then
                raise RemapException with "mapIOArea: Unable to map IO area";
            end if;
        end loop;
    end mapIOArea;

    generic
        with procedure allocate (newFrame : out Virtmem.PhysAddress);
    procedure setupKernelP4 (areas : in MemoryAreas.MemoryAreaArray);

    procedure setupKernelP4 (areas : in MemoryAreas.MemoryAreaArray)
    is
        procedure mapIOArea is new Mem_mgr.mapIOArea (allocate);
        procedure mapArea is new Mem_mgr.mapArea (allocate);
        procedure mapBigFrame is new Mem_mgr.mapBigFrame (allocate);
        procedure mapPage is new Virtmem.mapPage (allocate);

        videoArea   : MemoryAreas.MemoryArea := MemoryAreas.Empty_Area;
        hasLowRAM   : Boolean := False;

        procedure mapDeviceLowGiB is
            bfStart, bfEnd : Virtmem.PhysAddress;
            ok             : Boolean;
        begin
            -- Map 0x0000_0000 .. 0x3FFF_FFFF as Device-nGnRnE (GICv3, PL011,
            -- virtio-mmio, PCIe), leaving any overlapping VIDEO framebuffer
            -- frames unmapped until mapIOArea maps them as PG_IO_WC.
            for bf in Virtmem.BigPFN range 0 .. 511 loop
                bfStart := Virtmem.BigPFNToAddr (bf);
                bfEnd   := bfStart + Virtmem.BIG_FRAME_SIZE - 1;
                if videoArea.kind /= MemoryAreas.VIDEO or else
                   bfEnd < videoArea.startAddr or else
                   bfStart > videoArea.endAddr
                then
                    mapBigFrame (bf, Virtmem.PG_IO);
                else
                    for p in 0 .. 511 loop
                        declare
                            phys : constant Virtmem.PhysAddress :=
                                bfStart + Virtmem.PhysAddress (p) * Virtmem.FRAME_SIZE;
                        begin
                            if phys + Virtmem.FRAME_SIZE - 1 < videoArea.startAddr or else
                               phys > videoArea.endAddr
                            then
                                mapPage (phys, Virtmem.P2V (phys), Virtmem.PG_IO, kernelP4, ok);
                                if not ok then
                                    raise RemapException with "Unable to map low device page";
                                end if;
                            end if;
                        end;
                    end loop;
                end if;
            end loop;
        end mapDeviceLowGiB;

        procedure mapOutsideVideo (area : MemoryAreas.MemoryArea) is
        begin
            if videoArea.kind /= MemoryAreas.VIDEO or else
               area.endAddr < videoArea.startAddr or else
               area.startAddr > videoArea.endAddr
            then
                mapArea (area);
            else
                if area.startAddr < videoArea.startAddr then
                    mapArea ((kind => area.kind, startAddr => area.startAddr,
                              endAddr => videoArea.startAddr - 1));
                end if;
                if area.endAddr > videoArea.endAddr then
                    mapArea ((kind => area.kind, startAddr => videoArea.endAddr + 1,
                              endAddr => area.endAddr));
                end if;
            end if;
        end mapOutsideVideo;
    begin
        for area of areas loop
            if area.kind = MemoryAreas.VIDEO then
                if videoArea.kind = MemoryAreas.VIDEO then
                    raise RemapException with "Multiple boot framebuffer regions";
                end if;
                videoArea := area;
            elsif area.kind in MemoryAreas.USABLE | MemoryAreas.ACPI | MemoryAreas.HIBERNATE
              and then area.startAddr < Virtmem.RAM_BASE
            then
                hasLowRAM := True;
            end if;
        end loop;

        for i in kernelP4'Range loop
            kernelP4 (i) := Virtmem.EMPTY_PTE;
        end loop;

        if not hasLowRAM then
            -- Lower 1 GiB physical space is device MMIO on platforms whose DRAM
            -- starts at 0x4000_0000 (e.g. QEMU virt).
            mapDeviceLowGiB;
        end if;

        -- Map RAM, firmware, and video regions. Platforms with DRAM at 0x0
        -- (e.g. Raspberry Pi 5) map all low RAM normally instead of clamping
        -- to RAM_BASE; SoC MMIO is mapped on demand via mapIOFrame.
        for area of areas loop
            if area.kind in MemoryAreas.BAD | MemoryAreas.BOOT_RESERVED then
                null;
            elsif area.kind = MemoryAreas.VIDEO then
                mapIOArea (area, Virtmem.PG_IO_WC);
            elsif hasLowRAM then
                mapOutsideVideo (area);
            elsif area.endAddr >= Virtmem.RAM_BASE then
                declare
                    clamped : MemoryAreas.MemoryArea := area;
                begin
                    if clamped.startAddr < Virtmem.RAM_BASE then
                        clamped.startAddr := Virtmem.RAM_BASE;
                    end if;
                    mapOutsideVideo (clamped);
                end;
            end if;
        end loop;

        -- Preserve runtime-configured early PL011/SBSA UART across page-table switch
        -- (required when UART lives in high MMIO, e.g. Raspberry Pi 5 0x10_7D00_1000).
        if PL011.Phys_Base /= 0 then
            declare
                procedure splitBlock is new splitBlockForFrame (allocate);
                UART_Page : constant Virtmem.PhysAddress :=
                    Virtmem.PhysAddress (PL011.Phys_Base and not Unsigned_64'(16#FFF#));
                splitOK, ok : Boolean;
            begin
                splitBlock (UART_Page, splitOK);
                if not splitOK then
                    raise RemapException with "Unable to split block for PL011 UART page";
                end if;
                mapPage (UART_Page, Virtmem.P2V (UART_Page), Virtmem.PG_IO, kernelP4, ok);
                if not ok then
                    raise RemapException with "Unable to map PL011 UART page";
                end if;
            end;
        end if;
    end setupKernelP4;

    procedure setup (areas : in MemoryAreas.MemoryAreaArray)
    is
        procedure build is new setupKernelP4 (BootAllocator.allocFrame);
    begin
        Ensure_MAIR;
        build (areas);
        switchAddressSpace;
    end setup;

    procedure setupWithBuddy (areas : in MemoryAreas.MemoryAreaArray)
    is
        procedure build is new setupKernelP4 (BuddyAllocator.allocFrame);
        procedure replayDetaches is new BuddyAllocator.Replay_Pool_Detaches
            (Detach => detachLinearRegion);
    begin
        Ensure_MAIR;
        Virtmem.MAX_PHYS_ADDRESSABLE := 0;
        Virtmem.MAX_PHYS_USABLE := 0;
        for area of areas loop
            if area.endAddr > Virtmem.MAX_PHYS_ADDRESSABLE then
                Virtmem.MAX_PHYS_ADDRESSABLE := area.endAddr;
            end if;
            if area.kind = MemoryAreas.USABLE and then
               area.endAddr > Virtmem.MAX_PHYS_USABLE
            then
                Virtmem.MAX_PHYS_USABLE := area.endAddr;
            end if;
        end loop;

        build (areas);
        replayDetaches;
        switchAddressSpace;
    end setupWithBuddy;

    procedure forgetKernelTranslations is
    begin
        if TLB_Shootdown.This_CPU_Online then
            TLB_Shootdown.Invalidate_All;
        else
            TLB_Context.Flush_All;
        end if;
    end forgetKernelTranslations;

    procedure tryCreateGuardPage
      (physAddr : Virtmem.PhysAddress; success : out Boolean)
    is
        use Virtmem;

        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);

        virt    : constant VirtAddress := P2V (physAddr);
        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);
        p1Index : constant PageTableIndex := getP1Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;
    begin
        success := False;
        p3Addr := getP3 (kernelP4, p4Index);
        if p3Addr = 0 then
            raise RemapException with "createGuardPage: P3 not present";
        end if;

        walkP3 : declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, p3Index);
            if p2Addr = 0 then
                raise RemapException with "createGuardPage: P2 not present";
            end if;

            walkP2 : declare
                myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
            begin
                if isBlock (myP2 (p2Index)) then
                    splitBigPage : declare
                        oldBlock : constant PageTableEntry := myP2 (p2Index);
                        bigBase  : constant PhysAddress :=
                            PFNToAddr (oldBlock.pgNum and not PFN'(511));
                        p1Phys   : PhysAddress;
                    begin
                        BuddyAllocator.allocFrame (p1Phys);
                        if p1Phys = 0 then
                            return;
                        end if;

                        fillP1 : declare
                            newP1    : P1 with Import,
                                Address => To_Address (P2V (p1Phys));
                            subEntry : PageTableEntry := oldBlock;
                        begin
                            subEntry.tableOrPage := True;
                            for i in PageTableIndex loop
                                subEntry.pgNum := addrToPFN (bigBase) + PFN (i);
                                newP1 (i) := subEntry;
                            end loop;

                            newP1 (p1Index) := EMPTY_PTE;
                        end fillP1;

                        Data_Sync_Barrier;
                        myP2 (p2Index) := makeTablePTE (addrToPFN (p1Phys));
                        Data_Sync_Barrier;
                    end splitBigPage;
                else
                    clearEntry : declare
                        function getP1 is new getNextTable (P2);
                        p1Addr : constant PhysAddress := getP1 (myP2, p2Index);
                    begin
                        if p1Addr = 0 then
                            raise RemapException with "createGuardPage: P1 not present";
                        end if;

                        doUnmap : declare
                            myP1 : P1 with Import,
                                Address => To_Address (P2V (p1Addr));
                        begin
                            myP1 (p1Index).valid := False;
                            Data_Sync_Barrier;
                        end doUnmap;
                    end clearEntry;
                end if;
            end walkP2;
        end walkP3;

        forgetKernelTranslations;
        success := True;
    end tryCreateGuardPage;

    procedure createGuardPage (physAddr : in Virtmem.PhysAddress) is
        success : Boolean;
    begin
        tryCreateGuardPage (physAddr, success);
        if not success then
            raise RemapException with "createGuardPage: cannot allocate P1 frame";
        end if;
    end createGuardPage;

    procedure removeGuardPage (physAddr : in Virtmem.PhysAddress)
    is
        use Virtmem;

        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);
        function getP1 is new getNextTable (P2);

        virt    : constant VirtAddress := P2V (physAddr);
        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);
        p1Index : constant PageTableIndex := getP1Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;
        p1Addr : PhysAddress;
    begin
        p3Addr := getP3 (kernelP4, p4Index);
        if p3Addr = 0 then
            raise RemapException with "removeGuardPage: P3 not present";
        end if;

        walkP3 : declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, p3Index);
            if p2Addr = 0 then
                raise RemapException with "removeGuardPage: P2 not present";
            end if;

            walkP2 : declare
                myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
            begin
                p1Addr := getP1 (myP2, p2Index);
                if p1Addr = 0 then
                    raise RemapException with "removeGuardPage: P1 not present";
                end if;

                restoreEntry : declare
                    myP1 : P1 with Import,
                        Address => To_Address (P2V (p1Addr));
                begin
                    myP1 (p1Index) := makePTE (addrToPFN (physAddr), PG_KERNELDATA);
                    Data_Sync_Barrier;
                end restoreEntry;
            end walkP2;
        end walkP3;
    end removeGuardPage;

    procedure retireKernelImagePage (physAddr : in Virtmem.PhysAddress)
    is
        use Virtmem;
        kernelStartPhys : constant PhysAddress :=
            K2P (To_Integer (KERNEL_START_VIRT'Address));
        kernelEndPhys   : constant PhysAddress :=
            K2P (To_Integer (KERNEL_END_VIRT'Address));
        aliasMapped : Boolean;
    begin
        if physAddr mod FRAME_SIZE /= 0 or else
           physAddr < kernelStartPhys or else
           physAddr >= kernelEndPhys
        then
            raise RemapException with "retireKernelImagePage: not a kernel image page";
        end if;
        removeGuardPage (physAddr);
        unmapPage (P2K (physAddr), kernelP4, aliasMapped);
        if not aliasMapped then
            raise RemapException with "retireKernelImagePage: no kernel-image alias";
        end if;
        forgetKernelTranslations;
    end retireKernelImagePage;

    function linearRegionEntry (Base : Virtmem.PhysAddress) return System.Address
    is
        use Virtmem;
        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);
        virt           : constant VirtAddress := P2V (Base);
        p3Addr, p2Addr : PhysAddress;
    begin
        if Base mod BIG_FRAME_SIZE /= 0 then
            raise RemapException with "linear region: not 2 MiB aligned";
        end if;
        p3Addr := getP3 (kernelP4, getP4Index (virt));
        if p3Addr = 0 then
            raise RemapException with "linear region: P3 not present";
        end if;
        declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, getP3Index (virt));
        end;
        if p2Addr = 0 then
            raise RemapException with "linear region: P2 not present";
        end if;
        return To_Address (P2V (p2Addr) + Integer_Address (getP2Index (virt)) * 8);
    end linearRegionEntry;

    procedure detachLinearRegion
      (Base : Virtmem.PhysAddress; Saved : out Virtmem.PageTableEntry)
    is
        item : Virtmem.PageTableEntry
            with Import, Volatile, Address => linearRegionEntry (Base);
    begin
        Saved := item;
        if not Virtmem.isPresent (Saved) then
            raise RemapException with "detachLinearRegion: region not mapped";
        end if;
        item := Virtmem.EMPTY_PTE;
        Data_Sync_Barrier;
    end detachLinearRegion;

    procedure attachLinearRegion
      (Base : Virtmem.PhysAddress; Saved : Virtmem.PageTableEntry)
    is
        item : Virtmem.PageTableEntry
            with Import, Volatile, Address => linearRegionEntry (Base);
    begin
        if item.valid then
            raise RemapException with "attachLinearRegion: region already mapped";
        end if;
        item := Saved;
        Data_Sync_Barrier;
    end attachLinearRegion;

    procedure installKernelTable
      (Index : Virtmem.PageTableIndex; Table : Virtmem.PhysAddress)
    is
    begin
        if Virtmem.isPresent (kernelP4 (Index)) then
            raise RemapException with "installKernelTable: P4 entry in use";
        end if;
        kernelP4 (Index) := Virtmem.makeTablePTE (Virtmem.addrToPFN (Table));
        Data_Sync_Barrier;
    end installKernelTable;

    function kernelRoot return Virtmem.PhysAddress is
        (Virtmem.K2P (kernelP4'Address));

    procedure switchAddressSpace is
    begin
        TLB_Context.Load_Kernel (Unsigned_64 (kernelRoot));
    end switchAddressSpace;

    procedure mapKernelMemIntoProcess (procP4 : in out Virtmem.P4)
    is
        use Virtmem;
    begin
        -- On AArch64, TTBR1_EL1 permanently maps the kernel upper half;
        -- TTBR0_EL1 maps only user lower-half entries (0..255).
        for i in PageTableIndex (256) .. PageTableIndex (511) loop
            procP4 (i) := EMPTY_PTE;
        end loop;
    end mapKernelMemIntoProcess;

    procedure unmapKernelMemFromProcess (procP4 : in out Virtmem.P4)
    is
        use Virtmem;
    begin
        for i in PageTableIndex (256) .. PageTableIndex (511) loop
            procP4 (i) := EMPTY_PTE;
        end loop;
    end unmapKernelMemFromProcess;

    function mapIOFrame (addr  : in Virtmem.PhysAddress;
                         flags : in Unsigned_64 := Virtmem.PG_IO) return Boolean
    is
        procedure splitBlock is new splitBlockForFrame (allocate);
        procedure mapPage is new Virtmem.mapPage (allocate);
        splitOK, ok : Boolean;
    begin
        splitBlock (addr, splitOK);
        if not splitOK then
            return False;
        end if;

        mapPage (addr, Virtmem.P2V (addr), flags, kernelP4, ok);
        if ok then
            forgetKernelTranslations;
            return True;
        else
            return False;
        end if;
    end mapIOFrame;

    procedure copyLinearEntriesInto (targetP4 : in out Virtmem.P4) is
    begin
        for I in Virtmem.PageTableIndex range 256 .. 507 loop
            targetP4 (I) := kernelP4 (I);
        end loop;
    end copyLinearEntriesInto;

    procedure mapHotswapTrampoline
      (Code_Phys : Virtmem.PhysAddress;
       Data_Phys : Virtmem.PhysAddress;
       Success   : out Boolean)
    is
        procedure mapPage is new Virtmem.mapPage (BuddyAllocator.allocFrame);
        OK_Code, OK_Data : Boolean := False;
    begin
        Success := False;
        mapPage (Code_Phys, HOTSWAP_TRAMP_CODE_VIRT, Virtmem.PG_KERNELCODE,
                 kernelP4, OK_Code);
        if not OK_Code then
            return;
        end if;
        mapPage (Data_Phys, HOTSWAP_TRAMP_DATA_VIRT, Virtmem.PG_KERNELDATA,
                 kernelP4, OK_Data);
        if not OK_Data then
            unmapHotswapTrampoline;
            return;
        end if;
        forgetKernelTranslations;
        Success := True;
    end mapHotswapTrampoline;

    procedure unmapHotswapTrampoline is
        use Virtmem;
        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);
        function getP1 is new getNextTable (P2);
        P3_Phys, P2_Phys, P1_Phys : PhysAddress := 0;
    begin
        if not isPresent (kernelP4 (HOTSWAP_TRAMP_P4_INDEX)) then
            return;
        end if;
        P3_Phys := getP3 (kernelP4, HOTSWAP_TRAMP_P4_INDEX);
        kernelP4 (HOTSWAP_TRAMP_P4_INDEX) := EMPTY_PTE;
        Data_Sync_Barrier;
        forgetKernelTranslations;
        if P3_Phys /= 0 then
            declare
                T3 : P3 with Import, Address => P2Va (P3_Phys);
            begin
                P2_Phys := getP2 (T3, getP3Index (HOTSWAP_TRAMP_CODE_VIRT));
            end;
            if P2_Phys /= 0 then
                declare
                    T2 : P2 with Import, Address => P2Va (P2_Phys);
                begin
                    P1_Phys := getP1 (T2, getP2Index (HOTSWAP_TRAMP_CODE_VIRT));
                end;
                if P1_Phys /= 0 then
                    BuddyAllocator.freeFrame (P1_Phys);
                end if;
                BuddyAllocator.freeFrame (P2_Phys);
            end if;
            BuddyAllocator.freeFrame (P3_Phys);
        end if;
    end unmapHotswapTrampoline;

end Mem_mgr;
