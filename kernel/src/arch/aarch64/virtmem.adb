-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2019 Jon Andrew
-- Copyright (C) 2026 Jon Andrew
--
-- Virtual Memory / Paging Routines (AArch64 VMSAv8-64 4 KiB granule)
-------------------------------------------------------------------------------
with System.Machine_Code; use System.Machine_Code;

package body Virtmem
    with SPARK_Mode => On
is

    procedure Publish_Barrier with Inline, SPARK_Mode => Off is
    begin
        Asm ("dsb ishst", Volatile => True, Clobber => "memory");
    end Publish_Barrier;

    function getP4Index (virtAddr : in VirtAddress) return PageTableIndex with
        SPARK_Mode => On is
    begin
        return PageTableIndex(Shift_Right (Unsigned_64(virtAddr), 39) and 16#1FF#);
    end getP4Index;

    function getP3Index (virtAddr : in VirtAddress) return PageTableIndex with
        SPARK_Mode => On is
    begin
        return PageTableIndex(Shift_Right (Unsigned_64(virtAddr), 30) and 16#1FF#);
    end getP3Index;

    function getP2Index (virtAddr : in VirtAddress) return PageTableIndex with
        SPARK_Mode => On is
    begin
        return PageTableIndex(Shift_Right (Unsigned_64(virtAddr), 21) and 16#1FF#);
    end getP2Index;

    function getP1Index (virtAddr : in VirtAddress) return PageTableIndex with
        SPARK_Mode => On is
    begin
        return PageTableIndex(Shift_Right (Unsigned_64(virtAddr), FRAME_SHIFT) and 16#1FF#);
    end getP1Index;

    function getOffset (virtAddr : in VirtAddress) return PageOffset with
        SPARK_Mode => On is
    begin
        return PageOffset(virtAddr and 16#FFF#);
    end getOffset;

    function isCanonical (virtAddr : in VirtAddress) return Boolean with
        SPARK_Mode => On is
    begin
        return (virtAddr < 16#0001_0000_0000_0000#) or
               (virtAddr >= 16#FFFF_0000_0000_0000#);
    end isCanonical;

    function getActiveP4 return PhysAddress with
        SPARK_Mode => Off
    is
        raw : Unsigned_64 := 0;
    begin
        Asm ("mrs %0, ttbr0_el1",
             Outputs  => Unsigned_64'Asm_Output ("=r", raw),
             Volatile => True);
        return PhysAddress (raw and 16#0000_FFFF_FFFF_F000#);
    end getActiveP4;

    procedure setActiveP4 (p4Phys : in PhysAddress) with
        SPARK_Mode => Off
    is
        val : constant Unsigned_64 :=
            Unsigned_64 (p4Phys) and 16#0000_FFFF_FFFF_F000#;
    begin
        Asm ("msr ttbr0_el1, %0" & ASCII.LF & ASCII.HT & "isb",
             Inputs   => Unsigned_64'Asm_Input ("r", val),
             Volatile => True,
             Clobber  => "memory");
    end setActiveP4;

    function PFNToAddr (page : PFN) return PhysAddress with
        SPARK_Mode => On
    is
    begin
        return PhysAddress(Shift_Left (page, FRAME_SHIFT));
    end PFNToAddr;

    function bigPFNToAddr (page : BigPFN) return PhysAddress with
        SPARK_Mode => On
    is
    begin
        return PhysAddress(Shift_Left (page, BIG_FRAME_SHIFT));
    end bigPFNToAddr;

    function addrToPFN (addr : PhysAddress) return PFN with
        SPARK_Mode => On
    is
    begin
        return PFN(Shift_Right (Unsigned_64(addr), FRAME_SHIFT));
    end addrToPFN;

    function vaddrToPFN (addr : System.Address) return PFN with
        SPARK_Mode => On
    is
    begin
        return addrToPFN (V2P(addr));
    end vaddrToPFN;

    function vaddrToPFN (addr : VirtAddress) return PFN with
        SPARK_Mode => On
    is
    begin
        return addrToPFN (V2P(addr));
    end vaddrToPFN;

    function addrToBigPFN(addr : PhysAddress) return BigPFN with
        SPARK_Mode => On
    is
    begin
        return BigPFN(Shift_Right (Unsigned_64(addr), BIG_FRAME_SHIFT));
    end addrToBigPFN;

    function bigPFNToPFN (bigPage : in BigPFN) return PFN with
        SPARK_Mode => On
    is
        shiftDiff : constant Natural := BIG_FRAME_SHIFT - FRAME_SHIFT;
    begin
        return PFN(Shift_Left (Unsigned_64(bigPage), shiftDiff));
    end bigPFNToPFN;

    function PFNToBigPFN (page : in PFN) return BigPFN with
        SPARK_Mode => On
    is
        shiftDiff : constant Natural := BIG_FRAME_SHIFT - FRAME_SHIFT;
    begin
        return BigPFN(Shift_Right (Unsigned_64(page), shiftDiff));
    end PFNToBigPFN;

    procedure zeroize (table : in out PN) with
        SPARK_Mode => On
    is
    begin
        for i in table'Range loop
            table(i) := EMPTY_PTE;
        end loop;
    end zeroize;

    function getNextTable (table : in PN; index : PageTableIndex)
        return PhysAddress
        with SPARK_Mode => On
    is
    begin
        if isBlock (table (index)) then
            raise PageTableLevelException with
                "Attempted page table access where parent table maps block pages";
            pragma Annotate (GNATprove, Intentional, "unexpected exception might be raised",
                             "a walk through a block leaf: kernel panic, halts this CPU");
        end if;

        if isTable (table (index)) then
            return PFNToAddr (table(index).pgNum);
        end if;

        return 0;
    end getNextTable;

    procedure createNextTable (table     : in out PN;
                               index     : in PageTableIndex;
                               tableAddr : out PhysAddress)
        with SPARK_Mode => Off
    is
        function getPM is new getNextTable (PN);

        addrNext : PhysAddress;
    begin
        if isBlock (table (index)) then
            raise PageTableLevelException with
                "Attempted page table access where parent maps block pages";
        end if;

        addrNext := getPM (table, index);

        if addrNext /= 0 then
            tableAddr := addrNext;
        else
            allocate (addrNext);
            if addrNext = 0 then
                tableAddr := 0;
                return;
            end if;

            declare
                ignore : System.Address;
            begin
                ignore := Util.memset (To_Address(P2V (addrNext)), 0, PN'Size / 8);
            end;

            -- Ensure child zeroing reaches PoC/walkers before publishing parent descriptor
            Publish_Barrier;
            table (index) := makeTablePTE (addrToPFN (addrNext));
            Publish_Barrier;
            tableAddr := addrNext;
        end if;
    end createNextTable;

    procedure mapPage (phys    : in PhysAddress;
                       virt    : in VirtAddress;
                       flags   : in Unsigned_64;
                       myP4    : in out P4;
                       success : out Boolean)
        with SPARK_Mode => Off
    is
        procedure createP3 is new createNextTable (P4, allocate, PG_USERCODE + PG_WRITABLE);
        procedure createP2 is new createNextTable (P3, allocate, PG_USERCODE + PG_WRITABLE);
        procedure createP1 is new createNextTable (P2, allocate, PG_USERCODE + PG_WRITABLE);

        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);
        p1Index : constant PageTableIndex := getP1Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;
        p1Addr : PhysAddress;

        physPFN : constant PFN := addrToPFN(phys);
    begin
        success := False;
        if phys mod PAGE_SIZE /= 0 or else virt mod PAGE_SIZE /= 0 then
            return;
        end if;

        createP3 (myP4, p4Index, p3Addr);

        if p3Addr /= 0 then
            doP3 : declare
                myP3 : P3 with
                    Import, Address => To_Address(P2V (p3Addr));
            begin
                createP2 (myP3, p3Index, p2Addr);

                if p2Addr /= 0 then
                    doP2 : declare
                        myP2 : P2 with
                            Import, Address => To_Address(P2V (p2Addr));
                    begin
                        if (flags and PG_USER) /= 0 and then
                          (myP2(p2Index).valid and then not myP2(p2Index).tableOrPage)
                        then
                            return;
                        end if;

                        createP1 (myP2, p2Index, p1Addr);

                        if p1Addr /= 0 then
                            addNewEntry : declare
                                myP1 : P1 with
                                    Import, Address => To_Address(P2V (p1Addr));
                            begin
                                myP1(p1Index) := makePTE (physPFN, flags);
                                Publish_Barrier;
                                success := True;
                                return;
                            end addNewEntry;
                        end if;
                    end doP2;
                end if;
            end doP3;
        end if;
    end mapPage;

    procedure mapBigPage (phys    : in PhysAddress;
                          virt    : in VirtAddress;
                          flags   : in Unsigned_64;
                          myP4    : in out P4;
                          success : out Boolean)
        with SPARK_Mode => Off
    is
        procedure createP3 is new createNextTable (P4, allocate, PG_USERCODE + PG_WRITABLE);
        procedure createP2 is new createNextTable (P3, allocate, PG_USERCODE + PG_WRITABLE);

        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;

        physPFN : constant BigPFN := addrToBigPFN (phys);
    begin
        success := False;
        if phys mod BIG_FRAME_SIZE /= 0 or else virt mod BIG_PAGE_SIZE /= 0 then
            return;
        end if;

        createP3 (myP4, p4Index, p3Addr);

        if p3Addr /= 0 then
            doP3 : declare
                myP3 : P3 with
                    Import, Address => To_Address(P2V (p3Addr));
            begin
                createP2 (myP3, p3Index, p2Addr);

                if p2Addr /= 0 then
                    doP2 : declare
                        myP2 : P2 with
                            Import, Address => To_Address(P2V (p2Addr));
                    begin
                        if (flags and PG_USER) /= 0 and then
                          (myP2(p2Index).valid or else myP2(p2Index).pgNum /= 0)
                        then
                            return;
                        end if;
                        myP2(p2Index) := makeBigPTE (physPFN, flags);
                        Publish_Barrier;
                        success := True;
                        return;
                    end doP2;
                end if;
            end doP3;
        end if;
    end mapBigPage;

    procedure unmapPage (virt    : in VirtAddress;
                         myP4    : in P4;
                         success : out Boolean)
        with SPARK_Mode => Off
    is
        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);
        function getP1 is new getNextTable (P2);

        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);
        p1Index : constant PageTableIndex := getP1Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;
        p1Addr : PhysAddress;
    begin
        p3Addr := getP3 (myP4, p4Index);

        if p3Addr /= 0 then
            doP3 : declare
                myP3 : aliased P3 with Import,
                            Address => To_Address(P2V (p3Addr));
            begin
                p2Addr := getP2(myP3, p3Index);

                if p2Addr /= 0 then
                    doP2 : declare
                        myP2 : aliased P2 with Import,
                                    Address => To_Address(P2V (p2Addr));
                    begin
                        if isBlock (myP2 (p2Index)) then
                            myP2(p2Index).valid := False;
                            Publish_Barrier;
                            success := True;
                            return;
                        end if;

                        p1Addr := getP1(myP2, p2Index);

                        if p1Addr /= 0 then
                            addNewEntry : declare
                                myP1 : aliased P1 with Import,
                                            Address => To_Address(P2V (p1Addr));
                            begin
                                myP1(p1Index).valid := False;
                                Publish_Barrier;
                                success := True;
                                return;
                            end addNewEntry;
                        end if;
                    end doP2;
                end if;
            end doP3;
        end if;

        success := False;
    end unmapPage;

    function tableWalk (virt : in VirtAddress; myP4 : in P4;
                        Allow_Big : Boolean := False)
        return PhysAddress
        with SPARK_Mode => On
    is
        function getP3 is new getNextTable (P4);
        function getP2 is new getNextTable (P3);
        function getP1 is new getNextTable (P2);

        p4Index : constant PageTableIndex := getP4Index (virt);
        p3Index : constant PageTableIndex := getP3Index (virt);
        p2Index : constant PageTableIndex := getP2Index (virt);
        p1Index : constant PageTableIndex := getP1Index (virt);

        p3Addr : PhysAddress;
        p2Addr : PhysAddress;
        p1Addr : PhysAddress;
    begin
        p3Addr := getP3 (myP4, p4Index);

        if p3Addr /= 0 then
            doP3 : declare
                myP3 : P3 with
                    Import, Address => To_Address(P2V (p3Addr));
            begin
                if isBlock (myP3 (p3Index)) then
                    return 0;
                end if;
                p2Addr := getP2 (myP3, p3Index);

                if p2Addr /= 0 then
                    doP2 : declare
                        myP2 : P2 with
                            Import, Address => To_Address(P2V (p2Addr));
                    begin
                        if isBlock (myP2 (p2Index)) then
                            if not Allow_Big then
                                return 0;
                            end if;
                            return PFNToAddr (myP2(p2Index).pgNum and not PFN'(511)) +
                              (virt mod BIG_PAGE_SIZE / PAGE_SIZE) * PAGE_SIZE;
                        end if;

                        p1Addr := getP1 (myP2, p2Index);

                        if p1Addr /= 0 then
                            addNewEntry : declare
                                myP1 : P1 with
                                    Import, Address => To_Address(P2V (p1Addr));
                            begin
                                return (if isPage (myP1 (p1Index)) then
                                          PFNToAddr (myP1 (p1Index).pgNum)
                                        else 0);
                            end addNewEntry;
                        end if;
                    end doP2;
                end if;
            end doP3;
        end if;

        return PhysAddress(0);
    end tableWalk;

    procedure deleteP2 (myP2 : in out P2) with
        SPARK_Mode => On
    is
        function getP1    is new getNextTable (P2);
        procedure zeroize is new Virtmem.zeroize (P1);

        p1Addr : PhysAddress;
    begin
        for p2Index in PageTableIndex'Range loop
            if isTable (myP2 (p2Index)) then
                p1Addr := getP1 (myP2, p2Index);

                if p1Addr /= 0 then
                    doP1 : declare
                        myP1 : P1 with
                            Import, Address => To_Address(P2V (p1Addr));
                    begin
                        zeroize (myP1);
                        free (p1Addr);
                    end doP1;
                end if;
            end if;
        end loop;
    end deleteP2;

    procedure deleteP3 (myP3 : in out P3) with
        SPARK_Mode => On
    is
        function getP2     is new getNextTable (P3);
        procedure deleteP2 is new Virtmem.deleteP2 (free);
        procedure zeroize  is new Virtmem.zeroize (P2);

        p2Addr : PhysAddress;
    begin
        for p3Index in PageTableIndex'Range loop
            if isTable (myP3 (p3Index)) then
                p2Addr := getP2 (myP3, p3Index);

                if p2Addr /= 0 then
                    doP2 : declare
                        myP2 : P2 with
                            Import, Address => To_Address(P2V (p2Addr));
                    begin
                        deleteP2 (myP2);
                        zeroize (myP2);
                        free (p2Addr);
                    end doP2;
                end if;
            end if;
        end loop;
    end deleteP3;

    procedure deleteP4 (myP4 : in out P4) with
        SPARK_Mode => On
    is
        function getP3     is new getNextTable (P4);
        procedure deleteP3 is new Virtmem.deleteP3 (free);
        procedure zeroize  is new Virtmem.zeroize (P3);

        p3Addr : PhysAddress;
    begin
        for p4Index in PageTableIndex'Range loop
            if isTable (myP4 (p4Index)) then
                p3Addr := getP3(myP4, p4Index);

                if p3Addr /= 0 then
                    doP3 : declare
                        myP3 : P3 with
                            Import, Address => To_Address(P2V (p3Addr));
                    begin
                        deleteP3 (myP3);
                        zeroize (myP3);
                        free (p3Addr);
                    end doP3;
                end if;
            end if;
        end loop;
    end deleteP4;

    procedure clearPresent (E : in out PageTableEntry)
        with SPARK_Mode => On
    is
    begin
        E.valid := False;
    end clearPresent;

    function makeTablePTE (tableFrame : in PFN) return PageTableEntry
        with SPARK_Mode => On
    is
        newPTE : PageTableEntry;
    begin
        newPTE.valid       := True;
        newPTE.tableOrPage := True;
        newPTE.pgNum       := tableFrame;
        return newPTE;
    end makeTablePTE;

    function buildLeafPTE
      (frame       : in PFN;
       flags       : in Unsigned_64;
       tableOrPage : in Boolean) return PageTableEntry
       with SPARK_Mode => On
    is
        newPTE     : PageTableEntry;
        isWritable : constant Boolean := (flags and PG_WRITABLE) /= 0;
        isUser     : constant Boolean := (flags and PG_USER) /= 0;
        isNX       : constant Boolean := (flags and PG_NXE) /= 0;
        isGlobal   : constant Boolean := (flags and PG_GLOBAL) /= 0;
        isDevice   : constant Boolean :=
            (flags and PG_CACHEDISABLED) /= 0 and then (flags and PG_PAT) = 0;
        isWC       : constant Boolean :=
            (flags and PG_CACHEDISABLED) /= 0 and then (flags and PG_PAT) /= 0;
    begin
        if (flags and PG_PRESENT) = 0 then
            return EMPTY_PTE;
        end if;

        newPTE.valid       := True;
        newPTE.tableOrPage := tableOrPage;
        newPTE.pgNum       := frame;

        if isDevice then
            newPTE.attrIndx := ATTR_DEVICE_nGnRnE;
            newPTE.sh       := SH_OUTER_SHAREABLE;
        elsif isWC then
            newPTE.attrIndx := ATTR_NORMAL_NC;
            newPTE.sh       := SH_INNER_SHAREABLE;
        else
            newPTE.attrIndx := ATTR_NORMAL_WB;
            newPTE.sh       := SH_INNER_SHAREABLE;
        end if;

        newPTE.apUser     := isUser;
        newPTE.apReadOnly := not isWritable;
        newPTE.af         := True;
        newPTE.nG         := isUser or else not isGlobal;
        -- W^X + SMEP equivalent: EL1 never executes user or writable pages;
        -- EL0 never executes kernel or writable pages.
        newPTE.pxn        := isUser or else isNX or else isWritable;
        newPTE.uxn        := (not isUser) or else isNX or else isWritable;

        return newPTE;
    end buildLeafPTE;

    function makePTE (frame : in PFN; flags : in Unsigned_64)
        return PageTableEntry
        with SPARK_Mode => On
    is
    begin
        return buildLeafPTE (frame, flags, tableOrPage => True);
    end makePTE;

    function makeBigPTE (bigFrame : in BigPFN; flags : in Unsigned_64)
        return PageTableEntry
        with SPARK_Mode => On
    is
    begin
        return buildLeafPTE (bigPFNToPFN (bigFrame), flags, tableOrPage => False);
    end makeBigPTE;

    function V2P (virtAddr : in VirtAddress) return PhysAddress
        with SPARK_Mode => On is
    begin
        if virtAddr < LINEAR_BASE then
            raise VirtualMemoryException with "Attempted V2P on non-linear address";
        end if;

        return virtAddr - LINEAR_BASE;
    end V2P;

    function V2P (virtAddr : System.Address) return PhysAddress
        with SPARK_Mode => On is
    begin
        if To_Integer(virtAddr) < LINEAR_BASE then
            raise VirtualMemoryException with "Attempted V2P on non-linear address";
        end if;

        return To_Integer(virtAddr) - LINEAR_BASE;
    end V2P;

    function P2V (physAddr : in PhysAddress) return VirtAddress
        with SPARK_Mode => On is
    begin
        return physAddr + LINEAR_BASE;
    end P2V;

    function P2Va (physAddr : in PhysAddress) return System.Address
        with SPARK_Mode => On is
    begin
        return To_Address(physAddr + LINEAR_BASE);
    end P2Va;

    function K2P (kernAddr : in VirtAddress) return PhysAddress
        with SPARK_Mode => On is
    begin
        return ((kernAddr - KERNEL_BASE) + RAM_BASE) + Kernel_Phys_Delta;
    end K2P;

    function K2P (kernAddr : in System.Address) return PhysAddress
        with SPARK_Mode => On is
    begin
        return ((To_Integer(kernAddr) - KERNEL_BASE) + RAM_BASE) + Kernel_Phys_Delta;
    end K2P;

    function P2K (physAddr : in PhysAddress) return VirtAddress
        with SPARK_Mode => On is
    begin
        return ((physAddr - RAM_BASE) - Kernel_Phys_Delta) + KERNEL_BASE;
    end P2K;

end Virtmem;
