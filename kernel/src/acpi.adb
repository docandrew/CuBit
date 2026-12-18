-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2019 Jon Andrew
--
-- ACPI - Advanced Configuration and Power Interface
-------------------------------------------------------------------------------
with Ada.Unchecked_Conversion;
with System.Storage_Elements; use System.Storage_Elements;
with Boot_Info;
with CPU_Topology;
with CPU_Topology.Boot;
with CuBit_Boot_Info;
with Firmware_Tables;
with Firmware_Tables.HPET;
with Firmware_Tables.Provisioning;
with BuddyAllocator;

with TextIO; use TextIO;

-- Ada implementation: custom storage, address overlays or live context state.
-- Only separately annotated SPARK policy/state routines carry proof obligations.
package body acpi is
    use type System.Address;
    use type Firmware_Tables.Admission;
    use type Firmware_Tables.Root_Kind;

    -- Raw adapter: firmware tables are immutable during boot. Check retained
    -- backing before every overlay; shared SPARK code admits byte contents.
    function Admit_Table (Physical : Unsigned_64; Expected : String := "") return Boolean is
        Length : Unsigned_32;
        Name : Firmware_Tables.Signature;
    begin
        if not Boot_Info.Firmware_Readable (Physical, 36) then return False; end if;
        declare
            Prefix : CuBit_Boot_Info.Bytes (0 .. 35) with Import,
              Address => Virtmem.P2Va (Integer_Address (Physical));
        begin
            Length := CuBit_Boot_Info.Read_32 (Prefix, 4);
            for I in Name'Range loop Name (I) := Character'Val (Prefix (I - 1)); end loop;
        end;
        if (Expected /= "" and then Name /= Expected) or else
          Length < 36 or else Length > Unsigned_32 (Positive'Last) or else
          not Boot_Info.Firmware_Readable (Physical, Unsigned_64 (Length))
        then return False; end if;
        declare
            Raw : Firmware_Tables.Bytes (1 .. Natural (Length)) with Import,
              Address => Virtmem.P2Va (Integer_Address (Physical));
        begin
            return Firmware_Tables.Read_Table (Raw, Name).Status = Firmware_Tables.Accepted;
        end;
    end Admit_Table;
    Source_Inventory : Firmware_Tables.Catalog.State;
    -- One checked allocator reservation backs one typed snapshot construction.
    -- No allocator call is hidden in the pool callback, so ordinary exhaustion
    -- can fail closed before GNAT initializes the allocated object.
    package Capture_Storage is
    type Capture_Pool is limited record
        Base : System.Address := System.Null_Address;
        Capacity : Storage_Count := 0;
        Consumed : Boolean := False;
    end record;
    pragma Simple_Storage_Pool_Type (Capture_Pool);
    procedure Allocate
      (Pool : in out Capture_Pool; Address : out System.Address;
       Size, Alignment : Storage_Count);
    procedure Deallocate
      (Pool : in out Capture_Pool; Address : System.Address;
       Size, Alignment : Storage_Count);
    pragma Unreferenced (Allocate, Deallocate);
    function Storage_Size (Pool : Capture_Pool) return Storage_Count;
    end Capture_Storage;
    package body Capture_Storage is
    procedure Allocate
      (Pool : in out Capture_Pool; Address : out System.Address;
       Size, Alignment : Storage_Count) is
    begin
        if Pool.Consumed or else Pool.Base = System.Null_Address
          or else Size > Pool.Capacity or else Alignment = 0
          or else To_Integer (Pool.Base) mod Integer_Address (Alignment) /= 0
        then
            raise Storage_Error with "invalid ACPI snapshot reservation";
        end if;
        Address := Pool.Base;
        Pool.Consumed := True;
    end Allocate;
    procedure Deallocate
      (Pool : in out Capture_Pool; Address : System.Address;
       Size, Alignment : Storage_Count) is
    begin
        -- Boot-lifetime ownership: no recapture or deallocation is supported.
        raise Program_Error with "ACPI snapshot lifetime violation";
    end Deallocate;
    function Storage_Size (Pool : Capture_Pool) return Storage_Count is
      (Pool.Capacity);
    end Capture_Storage;
    use Capture_Storage;
    Snapshot_Pool : Capture_Pool;
    type Snapshot_Access is access Firmware_Tables.Snapshots.State;
    for Snapshot_Access'Simple_Storage_Pool use Snapshot_Pool;
    Boot_Snapshot : Snapshot_Access := null;
    Capture_Attempted : Boolean := False;
    use type Firmware_Tables.Snapshots.Phase;
    function Table_Snapshot_State return Firmware_Tables.Snapshots.Phase is
      (if Boot_Snapshot /= null then Firmware_Tables.Snapshots.Current (Boot_Snapshot.all)
       elsif Capture_Attempted then Firmware_Tables.Snapshots.Failed
       else Firmware_Tables.Snapshots.Empty);
    function Snapshot_Table_Count return Natural is
      (if Boot_Snapshot = null then 0
       else Firmware_Tables.Snapshots.Count (Boot_Snapshot.all));

    function Describe_Snapshot_Table (Index : Natural)
      return Firmware_Tables.Snapshots.Metadata_Result is
    begin
        if Boot_Snapshot = null then
            return (Status => Firmware_Tables.Snapshots.Snapshot_Not_Ready);
        end if;
        return Firmware_Tables.Snapshots.Describe (Boot_Snapshot.all, Index);
    end Describe_Snapshot_Table;

    procedure Copy_Table_Part
      (Index, Offset : Natural; Destination : out Firmware_Tables.Bytes;
       Result : out Firmware_Tables.Snapshots.Transfers.Transfer_Result) is
    begin
        if Boot_Snapshot = null then
            Destination := (others => 0);
            Result := (Status => Firmware_Tables.Snapshots.Transfers.Source_Not_Ready,
                       Copied => 0);
            return;
        end if;
        Firmware_Tables.Snapshots.Transfers.Copy_Part
          (Boot_Snapshot.all, Index, Offset, Destination, Result);
    end Copy_Table_Part;

    function Table_Inventory_State return Firmware_Tables.Catalog.Phase is
      (Firmware_Tables.Catalog.Current (Source_Inventory));
    function Table_Count return Natural is
      (Firmware_Tables.Catalog.Count (Source_Inventory));
    function Table_Source (Index : Positive)
      return Firmware_Tables.Catalog.Descriptor is
      (Firmware_Tables.Catalog.Item (Source_Inventory, Index));
    procedure Capture_Tables is
        use Firmware_Tables.Provisioning;
        -- Allocator policy, not a firmware format limit. Object metadata must
        -- also fit this block; check its actual representation before reserving.
        Block_Limit : constant Storage_Count :=
          BuddyAllocator.blockSize (BuddyAllocator.Order'Last);
        Budget : constant Positive := Positive
          (Storage_Count'Min (Block_Limit, Storage_Count (Positive'Last)));
        Layout : constant Plan := Select_Capacity
          (Source_Inventory, Firmware_Tables.Catalog.Max_Tables, Budget, Budget);
        Success : Boolean;
    begin
        if Capture_Attempted then return; end if;
        Capture_Attempted := True;
        if Layout.Status /= Approved then
            println ("ACPI: table inventory exceeds snapshot allocation policy");
            return;
        end if;
        declare
            subtype Sized_Snapshot is Firmware_Tables.Snapshots.State
              (Layout.Needed.Tables, Positive (Layout.Needed.Bytes), Layout.Needed.Largest);
            Required : constant Storage_Count :=
              Storage_Count ((Sized_Snapshot'Object_Size + 7) / 8);
            Order : BuddyAllocator.Order;
            Block : System.Address;
        begin
            if Required > Block_Limit then
                println ("ACPI: snapshot metadata exceeds allocator block limit");
                return;
            end if;
            Order := BuddyAllocator.getOrder (Required);
            BuddyAllocator.alloc (Order, Block);
            if Block = BuddyAllocator.NO_BLOCK_AVAILABLE then
                println ("ACPI: snapshot allocation failed");
                return;
            end if;
            Snapshot_Pool.Base := Block;
            Snapshot_Pool.Capacity := BuddyAllocator.blockSize (Order);
            -- Initialize the entire reserved block, including allocator rounding
            -- and record padding. This kernel object itself is never granted.
            declare
                Raw : Firmware_Tables.Bytes (1 .. Natural (Snapshot_Pool.Capacity))
                  with Import, Address => Block;
            begin
                Raw := (others => 0);
            end;
            Boot_Snapshot := new Sized_Snapshot;
        end;
        Firmware_Tables.Snapshots.Begin_Snapshot (Boot_Snapshot.all, Table_Count);
        if Table_Snapshot_State /= Firmware_Tables.Snapshots.Building then return; end if;
        for I in 1 .. Table_Count loop
            declare
                D : constant Firmware_Tables.Catalog.Descriptor := Table_Source (I);
            begin
                if not Boot_Info.Firmware_Readable (D.Physical, Unsigned_64 (D.Extent)) then
                    Firmware_Tables.Snapshots.Reject (Boot_Snapshot.all);
                    exit;
                end if;
                declare
                    Source : Firmware_Tables.Bytes (1 .. D.Extent) with Import,
                      Address => Virtmem.P2Va (Integer_Address (D.Physical));
                begin
                    Firmware_Tables.Snapshots.Append
                      (Boot_Snapshot.all, D, Source, Success);
                end;
            end;
            if not Success then exit; end if;
        end loop;
        Firmware_Tables.Snapshots.Seal (Boot_Snapshot.all);
    end Capture_Tables;

    procedure Copy_Table
      (Index : Positive; Destination : out Firmware_Tables.Bytes;
       Result : out Table_Copy_Status) is
        Success : Boolean;
    begin
        Destination := (others => 0);
        Result := Snapshot_Unavailable;
        if Table_Snapshot_State /= Firmware_Tables.Snapshots.Ready then return; end if;
        Result := No_Table;
        if Index > Snapshot_Table_Count then return; end if;
        Firmware_Tables.Snapshots.Copy (Boot_Snapshot.all, Index, Destination, Success);
        Result := (if Success then Copied else Buffer_Too_Small);
    end Copy_Table;

    function Table_Page_Exposure (Index : Positive)
      return Firmware_Tables.Exposure.Plan is
      (Firmware_Tables.Exposure.Describe (Source_Inventory, Index));
    function Table_Backing_Is_Reclaim_RAM (Index : Positive) return Boolean is
        Span : constant Firmware_Tables.Exposure.Window :=
          Firmware_Tables.Exposure.Page_Window (Table_Source (Index));
    begin
        return Boot_Info.Firmware_Reclaim_Pages
          (Span.First, Span.Pages * Firmware_Tables.Exposure.Page_Size);
    end Table_Backing_Is_Reclaim_RAM;

    -- Raw adapter: call only after Admit_Table/getRSDT/getXSDT admitted the
    -- complete immutable extent. Firmware backing remains reserved by the
    -- allocator; a future export adapter must enforce page exposure/lifetime.
    procedure Retain_Source (Physical : Unsigned_64) is
    begin
        if Physical = 0 then
            Firmware_Tables.Catalog.Reject (Source_Inventory);
            return;
        end if;
        declare
            Header : CuBit_Boot_Info.Bytes (0 .. 35) with Import,
              Address => Virtmem.P2Va (Integer_Address (Physical));
            Name : Firmware_Tables.Signature;
        begin
            for I in Name'Range loop
                Name (I) := Character'Val (Header (I - 1));
            end loop;
            Firmware_Tables.Catalog.Include (Source_Inventory,
              (Physical => Physical,
               Extent => Natural (CuBit_Boot_Info.Read_32 (Header, 4)),
               Name => Name, Revision => Header (8)));
        end;
    end Retain_Source;
    -- As we go through each of the tables, stash a copy here.

    rsdp : RSDPRecord;
    rsdt : RSDTRecord;
    xsdt : XSDTRecord;

    --------------------------------------------------------------------------
    -- checksumACPI - ensure all bytes of the ACPI table sum to 0 mod x100.
    --------------------------------------------------------------------------
    function checksumACPI(tableAddr : in System.Address; len : in Unsigned_32)
        return Boolean   -- Storage_Array
    is
        tableBytes : Storage_Array(1..Storage_Offset(len))
            with Import, Volatile, Address => tableAddr;
        sum : Unsigned_32 := 0;
    begin
        for i in 1..len loop
            sum := sum + Unsigned_32(tableBytes(Storage_Offset(i)));
        end loop;
        return (sum mod 16#100#) = 0;
    end checksumACPI;

    ---------------------------------------------------------------------------
    -- Convenience function for getting a 64-bit pointer from either 32-bit or
    -- 64-bit pointers as contained in an ACPI table. Some of the older ACPI
    -- tables contain 32-bit pointers that we need to zero-extend into the
    -- higher-half.
    -- @param acpiAddr - pointer val from the ACPI table, either a single
    --  64-bit address or a 32-bit address in the low dword followed by junk.
    -- @param ptrSize - size of the pointer. Depends on whether the table was
    --  an RSDT or an XSDT
    ---------------------------------------------------------------------------
    function makeTableAddress(acpiAddr : in Integer_Address; ptrSize : Unsigned_32)
        return Integer_Address  is
    begin
        if ptrSize = 4 then
            return virtmem.P2V(16#0000_0000_FFFF_FFFF# and acpiAddr);
        else
            return virtmem.P2V(acpiAddr);
        end if;
    end makeTableAddress;

    ---------------------------------------------------------------------------
    -- getXSDT - convenience function for getting a XSDTRecord
    ---------------------------------------------------------------------------
    procedure getXSDT(sdtAddr : in System.Address; xsdt : in out XSDTRecord;
        success : out Boolean)
    is
        retXSDT : XSDTRecord with Import, Volatile, Address => sdtAddr;
    begin
        if Admit_Table (Unsigned_64 (Virtmem.V2P (sdtAddr)), "XSDT") and then
          retXSDT.header.length >= 44 and then (retXSDT.header.length - 36) mod 8 = 0
        then
            xsdt := retXSDT;
            success := True;
        else
            success := False;
        end if;
    end getXSDT;

    ---------------------------------------------------------------------------
    -- getRSDT - convenience function for getting a RSDTRecord
    ---------------------------------------------------------------------------
    procedure getRSDT(sdtAddr : in System.Address; rsdt : in out RSDTRecord;
        success : out Boolean)
    is
        retRSDT : RSDTRecord with Import, Volatile, Address => sdtAddr;
    begin
        if Admit_Table (Unsigned_64 (Virtmem.V2P (sdtAddr)), "RSDT") and then
          retRSDT.header.length >= 40 and then (retRSDT.header.length - 36) mod 4 = 0
        then
            rsdt := retRSDT;
            success := True;
        else
            success := False;
        end if;
    end getRSDT;

    ---------------------------------------------------------------------------
    -- getLAPIC - given an APIC table entry describing a local APIC, get it.
    ---------------------------------------------------------------------------
    procedure getLAPIC(lapicAddr : in System.Address; lapic : in out LAPICRecord;
        success : out Boolean)
    is
        retLAPIC : LAPICRecord with Import, Volatile, Address => lapicAddr;
    begin
        if retLAPIC.header.length < (retLAPIC'Size / 8) then
            success := False;
        else
            lapic := retLAPIC;
            success := True;
        end if;
    end getLAPIC;

    ---------------------------------------------------------------------------
    -- getIOAPIC - given an APIC table entry describing an I/O APIC, get it.
    ---------------------------------------------------------------------------
    procedure getIOAPIC(ioapicAddr : in System.Address; ioapic : in out IOAPICRecord;
        success : out Boolean)
    is
        retIOAPIC : IOAPICRecord with Import, Volatile, Address => ioapicAddr;
    begin
        if retIOAPIC.header.length < (retIOAPIC'Size / 8) then
            success := False;
        else
            ioapic := retIOAPIC;
            success := True;
        end if;
    end getIOAPIC;

    ---------------------------------------------------------------------------
    -- parseMADT - get information from the Multiple APIC Description Table
    ---------------------------------------------------------------------------
    procedure parseMADT (madtAddr : in System.Address)

    is
        madt : MADTRecord
            with Import, Volatile, Address => madtAddr;

        madtAddrInt : constant Integer_Address := To_Integer(madtAddr);
        entries_0 : constant Integer_Address := To_Integer(madt.entries'Address);
        entries_i : Integer_Address := entries_0;

        endMADT : constant Integer_Address := madtAddrInt + Integer_Address(madt.header.length);
    begin

        while entries_i < endMADT loop
            if endMADT - entries_i < 2 then
                raise Constraint_Error with "ACPI: truncated MADT entry header";
            end if;
            ThisEntry : declare
                entryHeader : APICRecordHeader
                    with Import, Volatile, Address => To_Address(entries_i);
                lapic : LAPICRecord;
                ioapic : IOAPICRecord;
                ok : Boolean;
            begin
                if entryHeader.length < 2 or else
                  Integer_Address (entryHeader.length) > endMADT - entries_i or else
                  (entryHeader.apicType = LOCAL_APIC and entryHeader.length < 8) or else
                  (entryHeader.apicType = IO_APIC and entryHeader.length < 12) or else
                  (entryHeader.apicType = LOCAL_X2APIC and entryHeader.length < 16)
                then
                    raise Constraint_Error with "ACPI: invalid MADT entry extent";
                end if;
                -- print("Checking APIC entry, type: ");
                -- print(entryHeader.apicType);
                -- print(" length: ");
                -- println(entryHeader.length);

                case entryHeader.apicType is
                    when LOCAL_APIC =>
                        print(" Found Local APIC:");
                        getLAPIC(To_Address(entries_i), lapic, ok);
                        if ok then
                            if (lapic.flags and LAPIC_ENABLED) /= 0 then
                                if lapic.apicID = 255 then
                                    raise Constraint_Error with "ACPI: broadcast APIC ID is not a CPU";
                                end if;
                                CPU_Topology.Include_CPU
                                  (CPU_Topology.Boot.CPUs, lapic.apicID);
                                numCPUs := Natural (CPU_Topology.Count (CPU_Topology.Boot.CPUs));
                            end if;
                            print(" LAPIC ID: ");
                            print(lapic.apicID);
                            print(", CPU ID: ");
                            println(lapic.processorID);
                        else
                            println(" WARNING: Bad LAPIC record");
                        end if;
                    when IO_APIC =>
                        print(" Found I/O APIC:");
                        getIOAPIC(To_Address(entries_i), ioapic, ok);
                        if ok then
                            numIOAPICs := numIOAPICs + 1;
                            if numIOAPICs <= MAX_IOAPICS then
                                ioapicAddrs (numIOAPICs) :=
                                  Virtmem.PhysAddress (ioapic.apicAddress);
                            else
                                ioapicOverflow := True;
                            end if;
                            print(" ID: ");
                            print(ioapic.apicID);
                            print(", Address: ");
                            print(ioapic.apicAddress);
                            print(", Base Interrupt Num: ");
                            println(ioapic.globalBase);

                            -- if, for some wild reason there are more than
                            -- one I/O APIC, just use the first one we find
                            -- for now.
                            if ioapicAddr = 0 then
                                ioapicAddr := virtmem.PhysAddress(ioapic.apicAddress);
                                ioapicID := Unsigned_32(ioapic.apicID);
                                ioapicGSIBase := ioapic.globalBase;
                            end if;
                        else
                            println(" WARNING: Bad IO APIC Record");
                        end if;
                    when INT_SRC_OVERRIDE =>
                        println(" Found APIC Interrupt Source Override");
                    when NMI =>
                        println(" Found APIC NMI");
                    when LAPIC_NMI =>
                        print(" Found Local APIC NMI:");
                        ThisLAPICNMI : declare
                            record_i : LAPICNMIRecord with Import, Volatile,
                                Address => To_Address (entries_i);
                        begin
                            if entryHeader.length < (LAPICNMIRecord'Size / 8) or else
                               record_i.lapicLINT > LAPIC_LINT_Index'Last
                            then
                                println(" WARNING: Bad Local APIC NMI record");
                            elsif record_i.processorID = LAPIC_NMI_ALL_PROCESSORS then
                                lapicNMIPresent := True;
                                lapicNMILINT := record_i.lapicLINT;
                                lapicNMIFlags := record_i.flags;
                                print(" all processors, LINT");
                                println(record_i.lapicLINT);
                            else
                                lapicNMIPerProcessor := lapicNMIPerProcessor + 1;
                                print(" processor UID ");
                                print(record_i.processorID);
                                println(" (per-processor records not applied yet)");
                            end if;
                        end ThisLAPICNMI;
                    when LAPIC_ADDR_OVERRIDE =>
                        println(" Found Local APIC Address Override");
                    when LOCAL_SAPIC =>
                        println(" Found Local S-APIC");
                    when PLATFORM_INTERRUPT =>
                        println(" Found APIC Platform Interrupt");
                    when LOCAL_X2APIC =>
                        ThisX2APIC : declare
                            x2 : LocalX2APICRecord with Import, Volatile,
                                Address => To_Address (entries_i);
                        begin
                            print(" Found Local x2APIC:");
                            if (x2.flags and LAPIC_ENABLED) /= 0 then
                                if x2.x2apicID <= Unsigned_32 (CPU_Topology.APIC_ID'Last) then
                                    CPU_Topology.Include_CPU
                                      (CPU_Topology.Boot.CPUs,
                                       CPU_Topology.APIC_ID (x2.x2apicID));
                                    numCPUs := Natural (CPU_Topology.Count (CPU_Topology.Boot.CPUs));
                                else
                                    println(" WARNING: x2APIC ID exceeds 8-bit xAPIC destination range (skipped)");
                                end if;
                            end if;
                            print(" x2APIC ID: ");
                            print(x2.x2apicID);
                            print(", ACPI UID: ");
                            println(x2.acpiUID);
                        end ThisX2APIC;
                    when others =>
                        println(" WARNING: Found unrecognized APIC record");
                end case;
                -- advance to next entry.
                entries_i := entries_i + Integer_Address(entryHeader.length);

            end ThisEntry;
        end loop;

        lapicAddr := Virtmem.PhysAddress(madt.lapicAddress);
        print (" LAPIC Physical Address:   "); println (lapicAddr);
        print (" Number of CPUs: ");
        println (numCPUs);
        print (" Number of I/O APICs: ");
        println (numIOAPICs);
    end parseMADT;

    ---------------------------------------------------------------------------
    -- parseDSDT
    ---------------------------------------------------------------------------
    procedure parseDSDT (dsdtAddr : System.Address) is
        dsdt : DSDTRecord with Import, Volatile, Address => dsdtAddr;
    begin
        if dsdt.header.signature /= "DSDT" then
            println ("ACPI: Error parsing DSDT, bad address or corrupted table.");
            return;
        end if;

        -- @TODO AML bytecode...
    end parseDSDT;

    ---------------------------------------------------------------------------
    -- parseMCFG
    -- Need to get the PCIe configuration addresses here
    ---------------------------------------------------------------------------
    procedure parseMCFG (mcfgAddr : System.Address) is

        mcfg     : MCFGRecord with Import, Volatile, Address => mcfgAddr;
        tableLen : Unsigned_32;
    begin
        if mcfg.header.signature /= "MCFG" then
            println ("ACPI: Error parsing MCFG, bad address or corrupted table.");
        end if;

        println ("ACPI: PCIe Configuration Space (MCFG)");

        tableLen := 1 + (mcfg.header.length - (mcfg'Size / 8)) / (MMAPConfigurationSpace'Size / 8);

        print (" Length: "); println (mcfg.header.length);
        print (" Number of Configuration Spaces: "); println (tableLen);

        println;
        print (" Config space ");
        print ("  Base Address:  "); println (mcfg.entries.baseAddr);
        print ("  Segment Group: "); println (mcfg.entries.pciSegGroupNum);
        print ("  Start Bus:     "); println (mcfg.entries.startBusNum);
        print ("  End Bus:       "); println (mcfg.entries.endBusNum);

        -- Save this for later when we're enumerating PCI devices.
        pcieConfig := mcfg.entries;

        -- @TODO this code works if there are multiple configuration spaces, for
        -- now just use the first one we find.
        -- if tableLen = 0 then
        --     return;
        -- end if;
        --
        -- declare
        --     mmapConfigs : MMAPConfigSpaces(1..tableLen) with
        --         Import, Address => mcfg.entries'Address;
        -- begin
        --     for m of mmapConfigs loop
        --         println;
        --         print (" Config space ");    printdln (idx);
        --         print ("  Base Address:  "); println (m.baseAddr);
        --         print ("  Segment Group: "); println (m.pciSegGroupNum);
        --         print ("  Start Bus:     "); println (m.startBusNum);
        --         print ("  End Bus:       "); println (m.endBusNum);
        --         idx := idx + 1;
        --     end loop;
        -- end;
    end parseMCFG;

    ---------------------------------------------------------------------------
    -- parseDMAR (IOMMU-001)
    -- The DMA remapping table, admitted whole by the proved decoder. The
    -- table was admitted (signature, checksum, extent) and retained before
    -- this. A second DMAR is refused: the facts stay from the first.
    ---------------------------------------------------------------------------
    procedure parseDMAR (dmarAddr : System.Address; length : Natural) is
        package R renames Firmware_Tables.Remapping;
        use type R.Outcome;
        Data : Firmware_Tables.Bytes (1 .. length) with Import, Address => dmarAddr;
    begin
        if dmarStatus /= DMAR_Absent then
            println ("ACPI: second DMAR ignored");
            return;
        end if;
        declare
            Status : R.Outcome;
        begin
            R.Decode (Data, dmarFacts, Status, dmarRejection, dmarOffset);
            if Status = R.Accepted then
                dmarStatus := DMAR_Accepted;
                print ("ACPI: DMAR accepted: host address width ");
                print (Integer (dmarFacts.Width));
                print (", units ");
                print (Integer (dmarFacts.Unit_Total));
                print (", reserved regions ");
                print (Integer (dmarFacts.Region_Total));
                print (", flags");
                if dmarFacts.Interrupt_Remapping then print (" intr-remap"); end if;
                if dmarFacts.X2APIC_Opt_Out then print (" x2apic-opt-out"); end if;
                if dmarFacts.DMA_Control_Opt_In then print (" dma-ctrl-opt-in"); end if;
                println;
            else
                dmarStatus := DMAR_Rejected;
                print ("ACPI: DMAR rejected: ");
                print (R.Rejection_Name (dmarRejection));
                print (" at byte ");
                println (Integer (dmarOffset));
            end if;
        end;
    end parseDMAR;

    procedure parseIVRS (ivrsAddr : System.Address; length : Natural) is
        package IV renames Firmware_Tables.IVRS;
        use type IV.Parse_Status;
        Data : Firmware_Tables.Bytes (1 .. length) with Import, Address => ivrsAddr;
    begin
        if ivrsStatus /= IVRS_Absent then
            println ("ACPI: second IVRS ignored");
            return;
        end if;
        ivrsFacts := IV.Parse (Data);
        if ivrsFacts.Status = IV.Accepted then
            ivrsStatus := IVRS_Accepted;
            print ("ACPI: IVRS accepted: units ");
            print (Integer (ivrsFacts.Unit_Total));
            print (", ivmd regions ");
            print (Integer (ivrsFacts.Region_Total));
            print (", va=");
            print (Integer (ivrsFacts.VA_Bits));
            print (" pa=");
            println (Integer (ivrsFacts.PA_Bits));
        else
            ivrsStatus := IVRS_Rejected;
            case ivrsFacts.Status is
                when IV.Invalid_Header =>
                    println ("ACPI: IVRS rejected: invalid header");
                when IV.Truncated_Block =>
                    println ("ACPI: IVRS rejected: truncated block");
                when IV.Malformed_Block =>
                    println ("ACPI: IVRS rejected: malformed block");
                when IV.No_IVHD_Units =>
                    println ("ACPI: IVRS rejected: no IVHD units");
                when IV.Accepted =>
                    null;
            end case;
        end if;
    end parseIVRS;

    ---------------------------------------------------------------------------
    -- setup
    -- parse ACPI tables, get information we need out of them.
    ---------------------------------------------------------------------------
    function setup return Boolean

    is
        use System;
        handedRoot : constant Firmware_Tables.Root_Result := Boot_Info.Firmware_Root;

        -- use XSDT if available.
        useXSDT     : Boolean := False;

        -- sdtAddr refers to either the RSDT or the XSDT.
        sdtAddr     : Unsigned_64;
        sdtPtrSize  : Unsigned_32 := 4;
        sdtHeader   : SDTRecordHeader;

        numEntries  : Unsigned_32;      -- number of entries in the SDT
        entries_0   : Integer_Address;  -- address of first SDT entry
        offset      : Integer_Address;  -- offset to i-th SDT entry
        entries_i   : Integer_Address;  -- entries_0 + offset
        ok          : Boolean;
    begin

        if Table_Snapshot_State /= Firmware_Tables.Snapshots.Empty then
            println ("ACPI: repeated discovery after snapshot construction refused");
            return False;
        end if;
        Firmware_Tables.Catalog.Reset (Source_Inventory);

        if handedRoot.Status /= Firmware_Tables.Accepted then
            println ("ACPI: UEFI RSDP root missing");
            return False;
        end if;
        rsdp.revision := (if handedRoot.Kind = Firmware_Tables.XSDT then 2 else 0);
        rsdp.XSDTAddress := handedRoot.Address;
        rsdp.RSDTAddress := (if handedRoot.Kind = Firmware_Tables.RSDT then
          Unsigned_32 (handedRoot.Address) else 0);
        println ("ACPI: validated UEFI RSDP root handoff");

        println("Found ACPI Tables. ");
        -- print("RSDP at:      "); println(rsdpAddr);
        -- print(" checksum:    "); println(rsdp.checksum);
        -- print(" OEMID:       "); println(rsdp.OEMID);
        -- print(" revision:    "); println(rsdp.revision);
        -- print(" RSDT addr:   "); println(rsdp.RSDTAddress);

        if rsdp.revision = 2 then
            -- print(" RSDP length: "); println(rsdp.length);
            -- print(" XSDT addr:   "); println(rsdp.XSDTAddress);
            -- print(" exChecksum:  "); println(rsdp.exChecksum);

            useXSDT := True;
        end if;

        if useXSDT then
            -- Per the spec, if XSDT is available, we must use it.
            sdtAddr := rsdp.XSDTAddress;
            print("ACPI XSDT at:  "); println(sdtAddr);

            getXSDT(To_Address(virtmem.P2V(Integer_Address(sdtAddr))), xsdt, ok);
            if not ok then
                println("ACPI: invalid XSDT; refusing fallback");
                return False;
            else
                sdtPtrSize := 8;
                sdtHeader := xsdt.header;
                entries_0 := Integer_Address(sdtAddr + (SDTRecordHeader'Size / 8));
            end if;
        end if;

        -- fall back to RSDT if XSDT not available or broken.
        if not useXSDT then
            sdtAddr := Unsigned_64(rsdp.RSDTAddress);
            print("ACPI RSDT at:  "); println(sdtAddr);

            getRSDT(To_Address(virtmem.P2V(Integer_Address(sdtAddr))), rsdt, ok);
            if not ok then
                println("Error reading RSDT");
                return False;
            else
                sdtPtrSize := 4;
                sdtHeader := rsdt.header;
                entries_0 := Integer_Address(sdtAddr + (SDTRecordHeader'Size / 8));
            end if;
        end if;

        numEntries := (sdtHeader.length - (SDTRecordHeader'Size / 8)) / sdtPtrSize;

        print(" signature:   "); println(sdtHeader.signature);
        print(" length:      "); println(sdtHeader.length);
        print(" revision:    "); println(sdtHeader.revision);
        print(" checksum:    "); println(sdtHeader.checksum);
        print(" OEMID:       "); println(sdtHeader.OEMID);
        print(" OEMTableID:  "); println(sdtHeader.OEMTableID);
        print(" OEMRevision: "); println(sdtHeader.OEMRevision);
        print(" creatorID:   "); println(sdtHeader.creatorID);
        print(" creatorRev:  "); println(sdtHeader.creatorRevision);
        print(" # entries: ");
        println(numEntries);

        if not checksumACPI(To_Address(virtmem.P2V(Integer_Address(sdtAddr))),
                            sdtHeader.length) then
            println(" WARNING: ACPI Checksum error.");
            return False;
        else
            println(" ACPI Checksum OK.");
        end if;

        Retain_Source (sdtAddr);

        -- Iterate over each of the entries after the SDT header.
        for i in 0 .. numEntries-1 loop

            offset := Integer_Address(i * sdtPtrSize);
            entries_i := makeTableAddress(entries_0 + offset, sdtPtrSize);

            --print("Reading Table at ");
            --println(entries_i);
            printRecordHeader : declare

                entries_i_val : Integer_Address;
            begin
                if sdtPtrSize = 4 then
                    declare
                        Raw : Unsigned_32 with Import, Address => To_Address (entries_i);
                    begin entries_i_val := Integer_Address (Raw); end;
                else
                    declare
                        Raw : Unsigned_64 with Import, Address => To_Address (entries_i);
                    begin entries_i_val := Integer_Address (Raw); end;
                end if;
                if not Admit_Table (Unsigned_64 (entries_i_val)) then
                    println ("ACPI: child table failed admission"); return False;
                end if;
                Retain_Source (Unsigned_64 (entries_i_val));
                declare
                tableAddr : constant System.Address := Virtmem.P2Va (entries_i_val);
                descHdr : DescriptionHeader with Import, Volatile,
                  Address => tableAddr;
                begin
                -- print("entries_0: "); println(entries_0);
                -- print("offset: "); println(offset);
                -- --print("newint: "); println(newint);
                -- print("entries("); print(i); print("): "); println(entries_i);
                -- --print("entries_i_val: "); println(entries_i_val);
                -- println;
                -- print(" Found ACPI Record:  "); print(descHdr.signature);
                -- print(" length:  "); println(descHdr.length);

                if descHdr.signature = "FACP" then
                    parseFADT : declare
                    fadt : FADTRecord
                        with Import, Volatile, Address => tableAddr;
                    tableLength : constant Unsigned_32 := descHdr.length;
                    -- End offsets derive from the wire representation. ACPI
                    -- 1.0 stops after Flags; X_DSDT is an optional later field.
                    legacyBytes : constant Unsigned_32 :=
                      fadt.flags'Position + fadt.flags'Size / 8;
                    extendedDSDTEnd : constant Unsigned_32 :=
                      fadt.exDsdt'Position + fadt.exDsdt'Size / 8;
                    extendedControlEnd : constant Unsigned_32 :=
                      fadt.exFirmwareControl'Position + fadt.exFirmwareControl'Size / 8;
                    dsdtPhysical : Unsigned_64;
                    begin
                        if tableLength < legacyBytes then
                            println ("ACPI: truncated FADT");
                            return False;
                        end if;
                        facsAddr := Unsigned_64 (fadt.firmwareControl);
                        if tableLength >= extendedControlEnd then
                            declare
                                extended : constant Unsigned_64 := fadt.exFirmwareControl;
                            begin
                                if extended /= 0 then
                                    facsAddr := extended;
                                end if;
                            end;
                        end if;
                        print (" FACS address:          "); println (facsAddr);
                        dsdtPhysical := Unsigned_64 (fadt.dsdt);
                        if tableLength >= extendedDSDTEnd then
                            declare
                                extended : constant Unsigned_64 := fadt.exDsdt;
                            begin
                                if extended /= 0 then
                                    dsdtPhysical := extended;
                                end if;
                            end;
                        end if;
                        print (" DSDT selected address: "); println (dsdtPhysical);

                        declare
                            Data : Firmware_Tables.Bytes (1 .. Natural (tableLength))
                              with Import, Address => descHdr'Address;
                        begin
                            powerRegisters := Firmware_Tables.Power_Registers.Decode (Data);
                        end;
                        print (" Sleep registers:       ");
                        println (Integer (Firmware_Tables.Power_Registers.Sleep_Model'Pos
                                   (powerRegisters.Model)));

                        if dsdtPhysical = 0 or else
                          dsdtPhysical > Unsigned_64 (virtmem.PhysAddress'Last) -
                            (SDTRecordHeader'Size / 8 - 1)
                        then
                            println ("ACPI: invalid DSDT physical extent");
                            return False;
                        end if;
                        if not Admit_Table (dsdtPhysical, "DSDT") then
                            println ("ACPI: invalid DSDT"); return False;
                        end if;
                        Retain_Source (dsdtPhysical);
                        parseDSDT (To_Address(virtmem.P2V(Integer_Address(dsdtPhysical))));
                    end parseFADT;

                elsif descHdr.signature = "APIC" then
                    if descHdr.length < 44 then
                        println ("ACPI: truncated MADT"); return False;
                    end if;
                    parseMADT(descHdr'Address);

                elsif descHdr.signature = "MCFG" then
                    if descHdr.length < 60 or else (descHdr.length - 44) mod 16 /= 0 then
                        println ("ACPI: invalid MCFG extent"); return False;
                    end if;
                    parseMCFG (descHdr'Address);

                elsif descHdr.signature = "HPET" then
                    declare
                        Data : Firmware_Tables.Bytes (1 .. Natural (descHdr.length))
                          with Import, Address => descHdr'Address;
                        Item : constant Firmware_Tables.HPET.Descriptor :=
                          Firmware_Tables.HPET.Decode
                            (Data, Unsigned_64 (Integer_Address'Min
                              (Virtmem.PhysAddress'Last,
                               Integer_Address'Last - Virtmem.LINEAR_BASE)));
                    begin
                        if not Item.Valid or else hpetAddr /= 0 then
                            println ("ACPI: unsupported or duplicate HPET descriptor");
                            return False;
                        end if;
                        hpetAddr := Virtmem.PhysAddress (Item.Base);
                        print ("HPET register base: "); println (hpetAddr);
                    end;
                elsif descHdr.signature = "DMAR" then
                    parseDMAR (descHdr'Address, Natural (descHdr.length));
                elsif descHdr.signature = "TPM2" then
                    declare
                        Data : Firmware_Tables.Bytes (1 .. Natural (descHdr.length))
                          with Import, Address => descHdr'Address;
                        Item : constant Firmware_Tables.TPM2.Descriptor :=
                          Firmware_Tables.TPM2.Decode
                            (Data, Unsigned_64 (Integer_Address'Min
                              (Virtmem.PhysAddress'Last,
                               Integer_Address'Last - Virtmem.LINEAR_BASE)));
                    begin
                        if Item.Valid and then not tpm2Desc.Valid then
                            tpm2Desc := Item;
                            print ("ACPI: TPM2 table accepted (method=");
                            printd (Item.Start_Method);
                            print (", mmio=");
                            print (Item.MMIO_Base);
                            println (")");
                        else
                            println ("ACPI: unsupported or duplicate TPM2 descriptor ignored");
                        end if;
                    end;
                elsif descHdr.signature = "IVRS" then
                    parseIVRS (descHdr'Address, Natural (descHdr.length));
                elsif descHdr.signature = "SSDT" then
                    println(" SSDT present, not supported.");
                else
                    declare
                        sig : constant String (1 .. 4) := descHdr.signature;
                    begin
                        print("Unsupported ACPI table "); print(sig);
                        print(" with length "); println(descHdr.length);
                    end;
                end if;
                end;
            end printRecordHeader;
        end loop;

        Firmware_Tables.Catalog.Seal (Source_Inventory);
        Capture_Tables;
        if Table_Snapshot_State /= Firmware_Tables.Snapshots.Ready then
            println ("ACPI: immutable snapshot unavailable; userspace handoff disabled");
        end if;
        return True;
    end setup;

    type ACPI_Wire_State is record
        Lapic_Addr        : Unsigned_64;
        Ioapic_Addr       : Unsigned_64;
        Ioapic_ID         : Unsigned_32;
        Ioapic_GSI_Base   : Unsigned_32;
        Hpet_Addr         : Unsigned_64;
        Facs_Addr         : Unsigned_64;
        Power_Regs        : Firmware_Tables.Power_Registers.Description;
        DMAR_St           : DMAR_Status;
        DMAR_Rej          : Firmware_Tables.Remapping.Rejection;
        DMAR_Off          : Natural;
        DMAR_Data         : Firmware_Tables.Remapping.Facts;
        TPM2_Data         : Firmware_Tables.TPM2.Descriptor;
        Num_CPUs          : Natural;
        Num_IOAPICs       : Natural;
        Ioapic_Addrs      : IOAPICAddressArray;
        Ioapic_Overflow   : Boolean;
        Lapic_NMI_Present : Boolean;
        Lapic_NMI_LINT    : LAPIC_LINT_Index;
        Lapic_NMI_Flags   : MPSInterruptFlags;
        Lapic_NMI_Per_CPU : Natural;
        PCIe_Cfg          : MMAPConfigurationSpace;
        Inventory         : Firmware_Tables.Catalog.State;
        CPUs              : CPU_Topology.Topology;
        Snapshot_Phys     : Unsigned_64;
        Snapshot_Cap      : Unsigned_64;
        Capture_Tried     : Boolean;
    end record;

    function Addr_To_Snap is new Ada.Unchecked_Conversion (System.Address, Snapshot_Access);

    function Hot_Swap_State_Bytes return Unsigned_64 is
      (Unsigned_64 (ACPI_Wire_State'Size / System.Storage_Unit));

    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64)
    is
        Need : constant Unsigned_64 := Hot_Swap_State_Bytes;
    begin
        Written := 0;
        if Dest = System.Null_Address or else Max_Bytes < Need then
            return;
        end if;
        declare
            Wire : ACPI_Wire_State with Import, Address => Dest;
        begin
            Wire.Lapic_Addr        := Unsigned_64 (lapicAddr);
            Wire.Ioapic_Addr       := Unsigned_64 (ioapicAddr);
            Wire.Ioapic_ID         := ioapicID;
            Wire.Ioapic_GSI_Base   := ioapicGSIBase;
            Wire.Hpet_Addr         := Unsigned_64 (hpetAddr);
            Wire.Facs_Addr         := facsAddr;
            Wire.Power_Regs        := powerRegisters;
            Wire.DMAR_St           := dmarStatus;
            Wire.DMAR_Rej          := dmarRejection;
            Wire.DMAR_Off          := dmarOffset;
            Wire.DMAR_Data         := dmarFacts;
            Wire.TPM2_Data         := tpm2Desc;
            Wire.Num_CPUs          := numCPUs;
            Wire.Num_IOAPICs       := numIOAPICs;
            Wire.Ioapic_Addrs      := ioapicAddrs;
            Wire.Ioapic_Overflow   := ioapicOverflow;
            Wire.Lapic_NMI_Present := lapicNMIPresent;
            Wire.Lapic_NMI_LINT    := lapicNMILINT;
            Wire.Lapic_NMI_Flags   := lapicNMIFlags;
            Wire.Lapic_NMI_Per_CPU := lapicNMIPerProcessor;
            Wire.PCIe_Cfg          := pcieConfig;
            Wire.Inventory         := Source_Inventory;
            Wire.CPUs              := CPU_Topology.Boot.CPUs;
            Wire.Snapshot_Phys     :=
              (if Boot_Snapshot /= null and then Snapshot_Pool.Base /= System.Null_Address
               then Unsigned_64 (Virtmem.V2P (Snapshot_Pool.Base))
               else 0);
            Wire.Snapshot_Cap      := Unsigned_64 (Snapshot_Pool.Capacity);
            Wire.Capture_Tried     := Capture_Attempted;
        end;
        Written := Need;
    end Export_Hot_Swap_State;

    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean)
    is
    begin
        OK := False;
        if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
            return;
        end if;
        declare
            Wire : ACPI_Wire_State with Import, Address => Src;
        begin
            lapicAddr            := Virtmem.PhysAddress (Wire.Lapic_Addr);
            ioapicAddr           := Virtmem.PhysAddress (Wire.Ioapic_Addr);
            ioapicID             := Wire.Ioapic_ID;
            ioapicGSIBase        := Wire.Ioapic_GSI_Base;
            hpetAddr             := Virtmem.PhysAddress (Wire.Hpet_Addr);
            facsAddr             := Wire.Facs_Addr;
            powerRegisters       := Wire.Power_Regs;
            dmarStatus           := Wire.DMAR_St;
            dmarRejection        := Wire.DMAR_Rej;
            dmarOffset           := Wire.DMAR_Off;
            dmarFacts            := Wire.DMAR_Data;
            tpm2Desc             := Wire.TPM2_Data;
            numCPUs              := Wire.Num_CPUs;
            numIOAPICs           := Wire.Num_IOAPICs;
            ioapicAddrs          := Wire.Ioapic_Addrs;
            ioapicOverflow       := Wire.Ioapic_Overflow;
            lapicNMIPresent      := Wire.Lapic_NMI_Present;
            lapicNMILINT         := Wire.Lapic_NMI_LINT;
            lapicNMIFlags        := Wire.Lapic_NMI_Flags;
            lapicNMIPerProcessor := Wire.Lapic_NMI_Per_CPU;
            pcieConfig           := Wire.PCIe_Cfg;
            Source_Inventory     := Wire.Inventory;
            CPU_Topology.Boot.CPUs := Wire.CPUs;
            Capture_Attempted    := Wire.Capture_Tried;
            if Wire.Snapshot_Phys /= 0 then
                Snapshot_Pool.Base     := Virtmem.P2Va (Virtmem.PhysAddress (Wire.Snapshot_Phys));
                Snapshot_Pool.Capacity := Storage_Count (Wire.Snapshot_Cap);
                Snapshot_Pool.Consumed := True;
                Boot_Snapshot          := Addr_To_Snap (Snapshot_Pool.Base);
            else
                Snapshot_Pool.Base     := System.Null_Address;
                Snapshot_Pool.Capacity := 0;
                Snapshot_Pool.Consumed := False;
                Boot_Snapshot          := null;
            end if;
        end;
        OK := True;
    end Adopt_Hot_Swap_State;

end acpi;
