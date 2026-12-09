-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2019 Jon Andrew
--
-- @summary Virtual Memory Manager
-------------------------------------------------------------------------------

with BootAllocator;
with Config;
with BuddyAllocator;
with TLB_Context;
with TLB_Shootdown;

-- Only explicitly annotated pure helpers are SPARK; mappings use overlays.
package body Mem_mgr is
    -- raise if we fail to re-map any pages
    RemapException : exception;

    -- Switch from bootstrap page table to the primary kernel page table.
    kernelP4 : aliased Virtmem.P4 with alignment => Virtmem.PAGE_SIZE;

    -- Split an existing 2 MiB big-page leaf covering Virt in kernelP4 into
    -- 512 4 KiB entries so a subsequent 4 KiB mapping (e.g. HPET/IOAPIC/LAPIC
    -- mapIOFrame or overlapping UEFI/E820 region inside a RESERVED 2 MiB block)
    -- never faults in Virtmem.createNextTable.
    generic
        with procedure allocate (frame : out Virtmem.PhysAddress);
    procedure splitLinearBigPageIfNeeded
      (virt    : in Virtmem.VirtAddress;
       success : out Boolean);

    procedure splitLinearBigPageIfNeeded
      (virt    : in Virtmem.VirtAddress;
       success : out Boolean)
    is
        use Virtmem;

        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);

        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);
        p3Addr  : PhysAddress;
        p2Addr  : PhysAddress;
    begin
        success := True;
        p3Addr := getP3 (kernelP4, p4Index);
        if p3Addr = 0 then
            return;
        end if;

        walkP3 : declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, p3Index);
            if p2Addr = 0 then
                return;
            end if;

            walkP2 : declare
                myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
            begin
                if not myP2 (p2Index).present or else not myP2 (p2Index).size then
                    return;
                end if;

                splitBig : declare
                    -- Bit 0 of pgNum in a 2 MiB PDE is bit 12 (PAT); clear it
                    -- to recover the 2 MiB-aligned physical base, and propagate
                    -- it to bit 7 (size/PAT) of each 4 KiB PTE.
                    wasPAT           : constant Boolean :=
                        (Unsigned_64 (myP2 (p2Index).pgNum) and 1) /= 0;
                    bigBase          : constant PhysAddress :=
                        PFNToAddr (PFN (Unsigned_64 (myP2 (p2Index).pgNum)
                                        and not Unsigned_64'(1)));
                    wasWritable      : constant Boolean := myP2 (p2Index).writable;
                    wasGlobal        : constant Boolean := myP2 (p2Index).global;
                    wasNX            : constant Boolean := myP2 (p2Index).NX;
                    wasUser          : constant Boolean := myP2 (p2Index).user;
                    wasWriteThrough  : constant Boolean := myP2 (p2Index).writeThrough;
                    wasCacheDisabled : constant Boolean := myP2 (p2Index).cacheDisabled;
                    p1Phys           : PhysAddress;
                begin
                    allocate (p1Phys);
                    if p1Phys = 0 then
                        success := False;
                        return;
                    end if;

                    fillP1 : declare
                        newP1 : P1 with Import, Address => To_Address (P2V (p1Phys));
                    begin
                        for i in PageTableIndex loop
                            newP1 (i)               := EMPTY_PTE;
                            newP1 (i).pgNum         := addrToPFN (bigBase) + PFN (i);
                            newP1 (i).present       := True;
                            newP1 (i).writable      := wasWritable;
                            newP1 (i).global        := wasGlobal;
                            newP1 (i).NX            := wasNX;
                            newP1 (i).user          := wasUser;
                            newP1 (i).writeThrough  := wasWriteThrough;
                            newP1 (i).cacheDisabled := wasCacheDisabled;
                            newP1 (i).size          := wasPAT;
                        end loop;
                    end fillP1;

                    myP2 (p2Index) := makePTE (addrToPFN (p1Phys),
                                               PG_PRESENT + PG_WRITABLE);
                end splitBig;
            end walkP2;
        end walkP3;
    end splitLinearBigPageIfNeeded;

    function hasSmallPageTable (virt : Virtmem.VirtAddress) return Boolean is
        use Virtmem;

        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);

        p3Addr : constant PhysAddress := getP3 (kernelP4, getP4Index (virt));
        p2Addr : PhysAddress;
    begin
        if p3Addr = 0 then
            return False;
        end if;
        declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, getP3Index (virt));
        end;
        if p2Addr = 0 then
            return False;
        end if;
        declare
            myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
            ent  : constant PageTableEntry := myP2 (getP2Index (virt));
        begin
            return ent.present and then not ent.size;
        end;
    end hasSmallPageTable;

    ---------------------------------------------------------------------------
    -- determineFlagsAndMapPage - given a frame number, map it with the 
    -- appropriate page flags, depending on if it is part of the kernel,
    -- etc.
    ---------------------------------------------------------------------------
    procedure determineFlagsAndMapFrame (frame : in Virtmem.PFN) is

        procedure mapPage is new Virtmem.mapPage(allocate);
        procedure splitBig is new splitLinearBigPageIfNeeded (allocate);
        
        ok              : Boolean;

        fromPhys        : constant Virtmem.PhysAddress :=
            Virtmem.PFNToAddr(frame);

        toVirtLinear    : constant Virtmem.VirtAddress :=
            Virtmem.P2V(fromPhys);

        toVirtKernel    : constant Virtmem.VirtAddress :=
            Virtmem.P2K (fromPhys);

    begin
        splitBig (toVirtLinear, ok);
        if not ok then
            raise RemapException with "Unable to split big page for linear mapping";
        end if;

        -- We'll map the kernel sections twice - once to the linear-mapped
        -- region (read-only), and again to the kernel-mapped region
        -- (as code or r/w data).

        if frame in kernelTextPages then
            mapPage (fromPhys, 
                     toVirtLinear,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);

            if not ok then raise RemapException with "Unable to map text page to linear or kernel region"; end if;

            mapPage (fromPhys,
                     toVirtKernel,
                     Virtmem.PG_KERNELCODE,
                     kernelP4,
                     ok);

        elsif frame in kernelROPages then

            mapPage (fromPhys,
                     toVirtLinear,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);

            if not ok then raise RemapException with "Unable to map R/O page to linear or kernel region"; end if;

            mapPage (fromPhys,
                     toVirtKernel,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);

        elsif frame in kernelRWPages then

            mapPage (fromPhys,
                     toVirtLinear,
                     Virtmem.PG_KERNELDATARO,
                     kernelP4,
                     ok);

            if not ok then raise RemapException with "Unable to map R/W page to linear or kernel region"; end if;
            
            mapPage (fromPhys,
                     toVirtKernel,
                     Virtmem.PG_KERNELDATA,
                     kernelP4,
                     ok);

        else
            -- everything else gets mapped to the linear area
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


    ---------------------------------------------------------------------------
    -- mapBigFrameAsSmallFrames
    ---------------------------------------------------------------------------
    procedure mapBigFrameAsSmallFrames (bigFrame : in Virtmem.BigPFN) is

        procedure determineFlagsAndMapFrame is new
            Mem_mgr.determineFlagsAndMapFrame (allocate);
    
        use type Virtmem.PFN;

        -- each big PFN contains 512 small frames
        startFrame : constant Virtmem.PFN := Virtmem.bigPFNToPFN (bigFrame);
        endFrame   : constant Virtmem.PFN := startFrame + 511;       
    begin
    
        for frame in startFrame..endFrame loop
            determineFlagsAndMapFrame(frame);
        end loop;
    end mapBigFrameAsSmallFrames;


    ---------------------------------------------------------------------------
    -- mapBigFrame 
    ---------------------------------------------------------------------------
    procedure mapBigFrame (bigFrame : in Virtmem.BigPFN;
                           flags    : in Unsigned_64 := Virtmem.PG_KERNELDATA) is

        fromPhys     : constant Virtmem.PhysAddress := Virtmem.BigPFNToAddr (bigFrame);
        toVirtLinear : constant Virtmem.VirtAddress := Virtmem.P2V (fromPhys);
        ok : Boolean;

        procedure mapBigPage is new Virtmem.mapBigPage (allocate);
    begin
        mapBigPage (fromPhys,
                    toVirtLinear,
                    flags,
                    kernelP4,
                    ok);

        if not ok then
            raise RemapException with "Unable to map big page to linear region.";
        end if;
    end mapBigFrame;

    ---------------------------------------------------------------------------
    -- isBigFrameAligned
    ---------------------------------------------------------------------------
    function isBigFrameAligned (addr : in Virtmem.PhysAddress)
        return Boolean with SPARK_Mode => On
    is
    begin
        return Unsigned_64(addr) mod Unsigned_64(Virtmem.BIG_FRAME_SIZE) = 0;
    end isBigFrameAligned;


    ---------------------------------------------------------------------------
    -- mapArea - map a memory area
    -- We assume that memory areas from Multiboot do not overlap.
    ---------------------------------------------------------------------------
    procedure mapArea (area : in MemoryAreas.MemoryArea) is

        use type Virtmem.PFN;

        procedure mapBigFrame is new 
            Mem_mgr.mapBigFrame(allocate);

        procedure determineFlagsAndMapFrame is new 
            Mem_mgr.determineFlagsAndMapFrame(allocate);

        -- frame we are considering mapping
        curFrame        : Virtmem.PFN;

        -- address we are considering mapping
        curAddr         : Virtmem.PhysAddress;

        kernelStartPhys : constant Virtmem.PhysAddress :=
            Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address));
        kernelEndPhys   : constant Virtmem.PhysAddress :=
            Virtmem.K2P (To_Integer (Virtmem.KERNEL_END_VIRT'Address));

        smallPagesMapped : Natural := 0;
        bigPagesMapped : Natural := 0;
    begin
        -- iterate by small frames, trying to map big pages if we can.
        curFrame := Virtmem.addrToPFN (area.startAddr);

        mapFramesInArea: loop

            curAddr := Virtmem.pfnToAddr (curFrame);

            -- If this frame is big-frame aligned, past the bootstrap stack
            -- reservation, does not overlap the kernel image (even when
            -- physically relocated via Kernel_Phys_Delta), has no pre-existing
            -- 4 KiB page table in this 2 MiB window, and there's enough room
            -- left in the area to map it as a big page, do so.
            if isBigFrameAligned (curAddr) and
               area.endAddr - curAddr >= (Virtmem.BIG_FRAME_SIZE - 1) and
               curAddr >= Virtmem.V2P (Virtmem.STACK_TOP) and
               (curAddr + Virtmem.BIG_FRAME_SIZE - 1 < kernelStartPhys or else
                curAddr >= kernelEndPhys) and
               not hasSmallPageTable (Virtmem.P2V (curAddr))
            then
                mapBigFrame (Virtmem.pfnToBigPFN (curFrame));
                curFrame := curFrame + 512;
                bigPagesMapped := bigPagesMapped + 1;
            else
                determineFlagsAndMapFrame (curFrame);
                curFrame := curFrame + 1;
                smallPagesMapped := smallPagesMapped + 1;
            end if;

            exit mapFramesInArea when
                curFrame > Virtmem.addrToPFN (area.endAddr);

        end loop mapFramesInArea;

    end mapArea;


    ---------------------------------------------------------------------------
    -- mapIOArea - map a memory area with PG_IO flags
    ---------------------------------------------------------------------------
    procedure mapIOArea (area  : in MemoryAreas.MemoryArea;
                         flags : in Unsigned_64 := Virtmem.PG_IO) is
        ok : Boolean;
        startPFN : constant Virtmem.PFN := Virtmem.addrToPFN (area.startAddr);
        endPFN   : constant Virtmem.PFN := Virtmem.addrToPFN (area.endAddr);
        
        function mapIOFrame is new Mem_mgr.mapIOFrame(allocate);
    begin

        for frame in startPFN..endPFN loop

            ok := mapIOFrame (Virtmem.PFNToAddr(frame), flags);

            if not ok then
                raise RemapException with "mapIOArea: Unable to map IO area";
            end if;

        end loop;
    end mapIOArea;

    ---------------------------------------------------------------------------
    -- setupKernelP4 - map all physical memory into kernelP4 using the supplied
    -- frame allocator (BootAllocator on cold boot, BuddyAllocator on hot-swap).
    ---------------------------------------------------------------------------
    generic
        with procedure allocate (newFrame : out Virtmem.PhysAddress);
    procedure setupKernelP4 (areas : in MemoryAreas.MemoryAreaArray);

    procedure setupKernelP4 (areas : in MemoryAreas.MemoryAreaArray)
    is
        procedure mapIOArea is new Mem_mgr.mapIOArea (allocate);
        procedure mapArea is new Mem_mgr.mapArea (allocate);
        videoArea : MemoryAreas.MemoryArea := MemoryAreas.Empty_Area;

        procedure mapOutsideVideo (area : MemoryAreas.MemoryArea) is
        begin
            if videoArea.kind /= MemoryAreas.VIDEO or else
              area.endAddr < videoArea.startAddr or else
              area.startAddr > videoArea.endAddr
            then
                mapArea (area);
            else
                -- Never install a huge RAM mapping over the scanout pages,
                -- nor give one physical page conflicting cache attributes.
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
        -- Current boot publication has exactly zero or one firmware output.
        for area of areas loop
            if area.kind = MemoryAreas.VIDEO then
                if videoArea.kind = MemoryAreas.VIDEO then
                    raise RemapException with "Multiple boot framebuffer regions";
                end if;
                videoArea := area;
            end if;
        end loop;

        -- Zeroize the top-level page table
        for i in kernelP4'Range loop
            kernelP4(i) := Virtmem.EMPTY_PTE;
        end loop;

        -- Map everything R/W below 0x100000 (except null page) to start.
        mapArea (MemoryArea'(kind        => MemoryAreas.USABLE,
                             startAddr   => 1,
                             endAddr     => 16#FFFFF#));

        -- Map the rest of our memory areas.
        for area of areas loop
            -- Boot data lies inside a usable area, mapped with it.
            if area.kind in MemoryAreas.BAD | MemoryAreas.BOOT_RESERVED then
                null;
            elsif area.kind = MemoryAreas.VIDEO then
                mapIOArea (area, Virtmem.PG_IO_WC);
            else
                mapOutsideVideo (area);
            end if;
        end loop;
    end setupKernelP4;

    ---------------------------------------------------------------------------
    -- setup
    -- map all physical memory into our p4 table (cold boot: BootAllocator).
    ---------------------------------------------------------------------------
    procedure setup (areas : in MemoryAreas.MemoryAreaArray)
    is
        procedure build is new setupKernelP4 (BootAllocator.allocFrame);
    begin
        build (areas);
        -- Make these new page tables the active ones.
        switchAddressSpace;
    end setup;

    ---------------------------------------------------------------------------
    -- setupWithBuddy
    -- Live hot-swap resume: build strict W^X kernelP4 via adopted
    -- BuddyAllocator, replay Process_Pool linear detaches before switching CR3,
    -- then switch CR3 onto kernelP4.
    ---------------------------------------------------------------------------
    procedure setupWithBuddy (areas : in MemoryAreas.MemoryAreaArray)
    is
        procedure build is new setupKernelP4 (BuddyAllocator.allocFrame);
        procedure replayDetaches is new BuddyAllocator.Replay_Pool_Detaches
          (Detach => detachLinearRegion);
    begin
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
        -- Detach joined Process_Pool 2 MiB regions BEFORE loading kernelP4
        -- into CR3 so process frames are never exposed in Kernel B's linear map.
        replayDetaches;
        switchAddressSpace;
    end setupWithBuddy;


    ---------------------------------------------------------------------------
    -- forgetKernelTranslations
    -- A kernel mapping was removed or split. Every process's page tables share
    -- the kernel half, so any CPU may hold the old translation under any
    -- address-space tag, and a tagged load keeps it: drop every tag's on every
    -- online CPU. A CPU not yet online (boot, or an AP creating its own pinned
    -- idle thread) drops its own; no other CPU runs that code's threads yet.
    ---------------------------------------------------------------------------
    procedure forgetKernelTranslations is
    begin
        if TLB_Shootdown.This_CPU_Online then
            TLB_Shootdown.Invalidate_All;
        else
            TLB_Context.Flush_All;
        end if;
    end forgetKernelTranslations;

    ---------------------------------------------------------------------------
    -- createGuardPage
    -- Unmap a single 4KB page from the kernel linear map. If the page is
    -- part of a 2MB big page, split the big page into 512 small pages first,
    -- then clear the target P1 entry. Used for kernel stack guard pages.
    ---------------------------------------------------------------------------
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
            raise RemapException with
                "createGuardPage: P3 not present";
        end if;

        walkP3 : declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, p3Index);
            if p2Addr = 0 then
                raise RemapException with
                    "createGuardPage: P2 not present";
            end if;

            walkP2 : declare
                myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
            begin
                -- If this is a big page, split it into 512 small pages
                if myP2(p2Index).size then
                    splitBigPage : declare
                        -- Physical base of the 2MB region
                        bigBase  : constant PhysAddress :=
                            PFNToAddr (myP2(p2Index).pgNum);

                        -- Preserve flags from big page entry
                        wasWritable      : constant Boolean := myP2(p2Index).writable;
                        wasGlobal        : constant Boolean := myP2(p2Index).global;
                        wasNX            : constant Boolean := myP2(p2Index).NX;
                        wasUser          : constant Boolean := myP2(p2Index).user;
                        wasWriteThrough  : constant Boolean := myP2(p2Index).writeThrough;
                        wasCacheDisabled : constant Boolean := myP2(p2Index).cacheDisabled;

                        -- Allocate a frame for the new P1 table
                        p1Phys : PhysAddress;
                    begin
                        BuddyAllocator.allocFrame (p1Phys);
                        if p1Phys = 0 then
                            return;
                        end if;

                        fillP1 : declare
                            newP1 : P1 with Import,
                                Address => To_Address (P2V (p1Phys));
                        begin
                            -- Fill 512 P1 entries to map each 4KB sub-page
                            for i in PageTableIndex loop
                                newP1(i).pgNum        := addrToPFN (bigBase) +
                                                          PFN (i);
                                newP1(i).present       := True;
                                newP1(i).writable      := wasWritable;
                                newP1(i).global        := wasGlobal;
                                newP1(i).NX            := wasNX;
                                newP1(i).user          := wasUser;
                                newP1(i).writeThrough  := wasWriteThrough;
                                newP1(i).cacheDisabled := wasCacheDisabled;
                                newP1(i).size          := False;
                            end loop;

                            -- Now clear the guard page entry
                            newP1(p1Index).present := False;
                        end fillP1;

                        -- Update P2 to point to new P1 table instead of big page
                        myP2(p2Index).pgNum   := addrToPFN (p1Phys);
                        myP2(p2Index).size    := False;
                        -- P2 entry pointing to P1 needs USER+WRITABLE+PRESENT
                        -- to be permissive (actual permissions in P1 entries)
                        myP2(p2Index).present  := True;
                        myP2(p2Index).writable := True;
                        myP2(p2Index).user     := False;
                        myP2(p2Index).global   := False;
                        myP2(p2Index).NX       := False;
                    end splitBigPage;
                else
                    -- Already using small pages, just walk to P1
                    clearEntry : declare
                        function getP1 is new getNextTable (P2);
                        p1Addr : constant PhysAddress :=
                            getP1 (myP2, p2Index);
                    begin
                        if p1Addr = 0 then
                            raise RemapException with
                                "createGuardPage: P1 not present";
                        end if;

                        doUnmap : declare
                            myP1 : P1 with Import,
                                Address => To_Address (P2V (p1Addr));
                        begin
                            myP1(p1Index).present := False;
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

    ---------------------------------------------------------------------------
    -- removeGuardPage
    -- Restore a previously unmapped kernel linear page so the buddy
    -- allocator can reuse the frame. Assumes big page was already split.
    ---------------------------------------------------------------------------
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
            raise RemapException with
                "removeGuardPage: P3 not present";
        end if;

        walkP3 : declare
            myP3 : P3 with Import, Address => To_Address (P2V (p3Addr));
        begin
            p2Addr := getP2 (myP3, p3Index);
            if p2Addr = 0 then
                raise RemapException with
                    "removeGuardPage: P2 not present";
            end if;

            walkP2 : declare
                myP2 : P2 with Import, Address => To_Address (P2V (p2Addr));
            begin
                p1Addr := getP1 (myP2, p2Index);
                if p1Addr = 0 then
                    raise RemapException with
                        "removeGuardPage: P1 not present";
                end if;

                restoreEntry : declare
                    myP1 : P1 with Import,
                        Address => To_Address (P2V (p1Addr));
                begin
                    myP1(p1Index) := makePTE (addrToPFN (physAddr),
                                              PG_KERNELDATA);
                end restoreEntry;
            end walkP2;
        end walkP3;
        -- No flush: the TLB caches no translation of a not-present entry
        -- (Intel SDM Vol. 3A, 4.10.2.3), so none of the guard is stale.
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
        -- The linear entry exists (setup maps the image with small pages)
        -- and becomes ordinary writable, non-executable data.
        removeGuardPage (physAddr);
        unmapPage (P2K (physAddr), kernelP4, aliasMapped);
        if not aliasMapped then
            raise RemapException with "retireKernelImagePage: no kernel-image alias";
        end if;
        forgetKernelTranslations;
    end retireKernelImagePage;

    -- The kernel P2 entry mapping the linear-map address of Base.
    function linearRegionEntry (Base : Virtmem.PhysAddress) return System.Address
    is
        use Virtmem;
        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);
        virt : constant VirtAddress := P2V (Base);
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
        item : Virtmem.PageTableEntry with Import, Volatile, Address => linearRegionEntry (Base);
    begin
        Saved := item;
        if not Saved.present then
            raise RemapException with "detachLinearRegion: region not mapped";
        end if;
        item := Virtmem.EMPTY_PTE;
    end detachLinearRegion;

    procedure attachLinearRegion
      (Base : Virtmem.PhysAddress; Saved : Virtmem.PageTableEntry)
    is
        item : Virtmem.PageTableEntry with Import, Volatile, Address => linearRegionEntry (Base);
    begin
        if item.present then
            raise RemapException with "attachLinearRegion: region already mapped";
        end if;
        item := Saved;
    end attachLinearRegion;

    procedure installKernelTable
      (Index : Virtmem.PageTableIndex; Table : Virtmem.PhysAddress)
    is
    begin
        if kernelP4 (Index).present then
            raise RemapException with "installKernelTable: P4 entry in use";
        end if;
        kernelP4 (Index) := Virtmem.makePTE
          (Virtmem.addrToPFN (Table), Virtmem.PG_PRESENT + Virtmem.PG_WRITABLE);
    end installKernelTable;

    ---------------------------------------------------------------------------
    -- switchAddressSpace - make the kernel's page table the active one.
    ---------------------------------------------------------------------------
    function kernelRoot return Virtmem.PhysAddress is
        (Virtmem.K2P (kernelP4'Address));

    procedure switchAddressSpace
    is
    begin
        TLB_Context.Load_Kernel (Unsigned_64 (kernelRoot));
    end switchAddressSpace;

    ---------------------------------------------------------------------------
    -- mapKernelMemIntoProcess
    ---------------------------------------------------------------------------
    procedure mapKernelMemIntoProcess (procP4 : in out Virtmem.P4)
    is
        use Virtmem; -- for PageTableIndex
    begin
        -- Just copy the upper 256 page entries into the process' space.
        for i in PageTableIndex(256) .. PageTableIndex(511) loop
            procP4(i) := kernelP4(i);
        end loop;
        -- No flush: no CPU has loaded these new tables, and the slot's
        -- address-space tag begins a new life (TLB_Context.Begin_Life).
    end mapKernelMemIntoProcess;

    ---------------------------------------------------------------------------
    -- unmapKernelMemFromProcess
    ---------------------------------------------------------------------------
    procedure unmapKernelMemFromProcess (procP4 : in out Virtmem.P4)
    is
        use Virtmem; -- for PageTableIndex
    begin
        for i in PageTableIndex(256) .. PageTableIndex(511) loop
            procP4(i) := EMPTY_PTE;
        end loop;
        -- No flush: no CPU has these tables loaded any more (the process's
        -- contexts have stopped), and translations cached under its tag are
        -- dropped before the tag's next life loads (TLB_Context.Load_Process).
    end unmapKernelMemFromProcess;

    ---------------------------------------------------------------------------
    -- Map a single frame of memory-mapped IO region into the higher-half
    -- w/ generic procedure "allocate"
    ---------------------------------------------------------------------------
    function mapIOFrame (addr  : in Virtmem.PhysAddress;
                         flags : in Unsigned_64 := Virtmem.PG_IO) return Boolean
    is
        procedure mapPage  is new Virtmem.mapPage (allocate);
        procedure splitBig is new splitLinearBigPageIfNeeded (allocate);
        ok : Boolean;

    begin
        splitBig (virtmem.P2V (addr), ok);
        if not ok then
            return False;
        end if;
        mapPage (addr, virtmem.P2V (addr), flags, kernelP4, ok);
        
        if ok then
            -- The entry may replace an earlier kernel mapping of the frame.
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
        if not kernelP4 (HOTSWAP_TRAMP_P4_INDEX).present then
            return;
        end if;
        P3_Phys := getP3 (kernelP4, HOTSWAP_TRAMP_P4_INDEX);
        kernelP4 (HOTSWAP_TRAMP_P4_INDEX) := EMPTY_PTE;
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

-- textmode.print(" Mapping ");
-- textmode.println(" pages");
-- textmode.print("srodata: "); textmode.println(srodataPhys);
-- textmode.print("erodata: "); textmode.println(erodataPhys);
-- textmode.print("sdata: "); textmode.println(sdataPhys);
-- textmode.print("edata: "); textmode.println(edataPhys);
-- textmode.print("sbss: "); textmode.println(sbssPhys);
-- textmode.print("ebss: "); textmode.println(ebssPhys);
-- textmode.print("stext: "); textmode.println(stextPhys);
-- textmode.print("etext: "); textmode.println(etextPhys);
-- textmode.print("stack bottom: "); textmode.println(stackBottomPhys);
-- textmode.print("stack top: "); textmode.println(stackTopPhys);
