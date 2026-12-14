-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- Native 64-bit UEFI boot information adapter. Pure validation lives in
-- shared/boot/CuBit_Boot_Info; raw physical reads live strictly here.
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with TextIO; use TextIO;
with Virtmem;
with CuBit_Boot_Info.Reclaim;
with CPUID;
with Boot_Font;

package body Boot_Info with SPARK_Mode => On is
    use type Boot_Framebuffer.Status;
    use type Boot_Framebuffer.Address;

    pragma Compile_Time_Error
      (Boot_Modules.Window_End /= Virtmem.BOOTSTRAP_PHYSICAL_LIMIT or else
       Boot_Modules.Page_Bytes /= Virtmem.FRAME_SIZE or else
       Boot_Framebuffer.Page_Bytes /= Virtmem.FRAME_SIZE,
       "Boot module geometry must match bootstrap mappings");

    function Overlaps_Kernel (Base, Length : Integer_Address) return Boolean
      with SPARK_Mode => Off
    is
        Low_Overlap : constant Boolean :=
          Base < Virtmem.V2P (To_Address (Virtmem.STACK_TOP)) and then
          Base + Length > Config.MIN_PHYS_ALLOC;
        Reloc_Start : constant Integer_Address :=
          Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address));
        Reloc_End   : constant Integer_Address :=
          Virtmem.K2P (To_Integer (Virtmem.KERNEL_END_VIRT'Address));
        Reloc_Overlap : constant Boolean :=
          Virtmem.Kernel_Phys_Delta /= 0 and then
          Base < Reloc_End and then Base + Length > Reloc_Start;
    begin
        return Low_Overlap or else Reloc_Overlap;
    end Overlaps_Kernel;

    --  Single-threaded early-boot workspace (kernel-owned static storage).
    savedRawBlock     : CuBit_Boot_Info.Raw_Block;
    savedRawValid     : Boolean := False;
    bootMapSnapshot   : CuBit_Boot_Info.Entries (1 .. Config.MAX_BOOT_MEMORY_REGIONS);
    bootCatalog       : Boot_Modules.Catalog;
    bootSnapshotReady : Boolean := False;
    bootInfoPhysical  : Unsigned_64 := 0;
    bootMapCount      : Natural := 0;
    bootFramebuffer   : Boot_Framebuffer.Result := (State => Boot_Framebuffer.Headless);
    bootFirmwareRoot  : Firmware_Tables.Root_Result := (Status => Firmware_Tables.Truncated);
    bootGeneration          : Unsigned_32 := 0;
    bootSecureBoot          : Boolean := False;
    bootHasTrustAnchor      : Boolean := False;
    bootTrustAnchorEmbedded : Boolean := False;
    bootManifestSigned      : Boolean := False;
    bootPreBootDMAProtected : Boolean := False;
    bootTrustAnchor         : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>);
    bootHasNextAnchor       : Boolean := False;
    bootNextTrustAnchor     : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>);

    extraReservations      : array (1 .. Max_Extra_Reservations) of Page_Span;
    extraReservationCount  : Natural := 0;

    Framebuffer_Budget : constant Boot_Framebuffer.Byte_Count :=
      Boot_Framebuffer.Byte_Count'Last;

    type Captured_Module is record
        First : Unsigned_64 := 0;
        Limit : Unsigned_64 := 0;
        Name  : Boot_Modules.Module_Name;
    end record;
    capturedModules     : array (Boot_Modules.Module_Index) of Captured_Module;
    capturedModuleCount : Boot_Modules.Module_Count := 0;

    metadataSpans : array (1 .. Maximum_Metadata_Spans) of Page_Span;
    metadataCount : Metadata_Count := 0;

    function Has_Graphics return Boolean is
      (bootSnapshotReady and then bootFramebuffer.State = Boot_Framebuffer.Success)
      with SPARK_Mode => Off;

    function Firmware_Root return Firmware_Tables.Root_Result is
      (if bootSnapshotReady then bootFirmwareRoot
       else (Status => Firmware_Tables.Truncated))
      with SPARK_Mode => Off;

    function Boot_Generation return Unsigned_32 is
      (if savedRawValid then bootGeneration else 0)
      with SPARK_Mode => Off;

    function Secure_Boot_Enabled return Boolean is
      (savedRawValid and then bootSecureBoot)
      with SPARK_Mode => Off;

    function Has_Trust_Anchor return Boolean is
      (savedRawValid and then bootHasTrustAnchor)
      with SPARK_Mode => Off;

    function Trust_Anchor_Embedded return Boolean is
      (savedRawValid and then bootTrustAnchorEmbedded)
      with SPARK_Mode => Off;

    function Boot_Manifest_Signed return Boolean is
      (savedRawValid and then bootManifestSigned)
      with SPARK_Mode => Off;

    function PreBoot_DMA_Protected return Boolean is
      (savedRawValid and then bootPreBootDMAProtected)
      with SPARK_Mode => Off;

    function Boot_Trust_Anchor return CuBit_Boot_Info.Trust_Anchor_Record is
      (if savedRawValid and then bootHasTrustAnchor then bootTrustAnchor
       else (others => <>))
      with SPARK_Mode => Off;

    function Has_Next_Trust_Anchor return Boolean is
      (savedRawValid and then bootHasNextAnchor)
      with SPARK_Mode => Off;

    function Next_Trust_Anchor return CuBit_Boot_Info.Trust_Anchor_Record is
      (if savedRawValid and then bootHasNextAnchor then bootNextTrustAnchor
       else (others => <>))
      with SPARK_Mode => Off;

    function Min_Security_Version return Unsigned_32 is
      (if savedRawValid then savedRawBlock.Head.Min_Security_Version else 0)
      with SPARK_Mode => Off;

    function Firmware_Readable (Base, Length : Unsigned_64) return Boolean
      with SPARK_Mode => Off
    is
        use type CuBit_Boot_Info.Region_Kind;
        Covered : Boolean := False;
        Last    : Unsigned_64;
    begin
        if not bootSnapshotReady or else Base = 0 or else Length = 0 or else
          Base >= Virtmem.LINEAR_PHYSICAL_LIMIT or else
          Length > Virtmem.LINEAR_PHYSICAL_LIMIT - Base
        then
            return False;
        end if;
        Last := Base + (Length - 1);
        for Region of bootMapSnapshot (1 .. bootMapCount) loop
            if not Region.Empty and then Base <= Region.Last and then Region.First <= Last then
                if Region.Kind in CuBit_Boot_Info.Usable | CuBit_Boot_Info.Defective then
                    return False;
                end if;
                if Region.First <= Base and then Last <= Region.Last then
                    Covered := True;
                end if;
            end if;
        end loop;
        return Covered;
    end Firmware_Readable;

    function Firmware_Reclaim_Pages (Base, Length : Unsigned_64) return Boolean
      with SPARK_Mode => Off
    is
    begin
        if not bootSnapshotReady or else Base = 0 or else Length = 0 or else
          Base mod Unsigned_64 (Virtmem.PAGE_SIZE) /= 0 or else
          Length mod Unsigned_64 (Virtmem.PAGE_SIZE) /= 0 or else
          Base >= Virtmem.LINEAR_PHYSICAL_LIMIT or else
          Length > Virtmem.LINEAR_PHYSICAL_LIMIT - Base
        then
            return False;
        end if;
        return CuBit_Boot_Info.Reclaim.Covers
          (bootMapSnapshot (1 .. bootMapCount), Base, Base + (Length - 1));
    end Firmware_Reclaim_Pages;

    procedure Describe_Physical_Ranges (M : in out Physical_Ranges.Map)
      with SPARK_Mode => Off
    is
        package PR renames Physical_Ranges;
        use type CuBit_Boot_Info.Region_Kind;
        Classes : constant array (CuBit_Boot_Info.Region_Kind) of PR.Range_Class :=
          [CuBit_Boot_Info.Usable       => PR.Usable_RAM,
           CuBit_Boot_Info.Reserved     => PR.Firmware_Reserved,
           CuBit_Boot_Info.ACPI_Reclaim => PR.ACPI_Tables,
           CuBit_Boot_Info.ACPI_NVS     => PR.ACPI_NVS,
           CuBit_Boot_Info.Defective    => PR.Defective_RAM];
    begin
        if not bootSnapshotReady then
            PR.Invalidate (M);
            return;
        end if;
        for Region of bootMapSnapshot (1 .. bootMapCount) loop
            if not Region.Empty then
                PR.Add (M, Region.First, Region.Last, Classes (Region.Kind));
            end if;
        end loop;
        for Index in 1 .. Boot_Modules.Count (bootCatalog) loop
            declare
                Item : constant Boot_Modules.Image :=
                  Boot_Modules.Get (bootCatalog, Index);
            begin
                PR.Add (M, Unsigned_64 (Item.First),
                        Unsigned_64 (Item.Page_Limit) - 1, PR.Boot_Module);
            end;
        end loop;
        if Has_Graphics then
            PR.Add (M, Unsigned_64 (bootFramebuffer.Value.Map_First),
                    Unsigned_64 (bootFramebuffer.Value.Map_Limit) - 1,
                    PR.Firmware_Framebuffer);
        end if;
    end Describe_Physical_Ranges;

    function Framebuffer return Boot_Framebuffer.Description
      with SPARK_Mode => Off
    is
    begin
        if not Has_Graphics then
            raise MemoryAreas.InvalidMemoryMap with "Boot framebuffer not published";
        end if;
        return bootFramebuffer.Value;
    end Framebuffer;

    function Loader_Metadata_Count return Metadata_Count is
      (if bootSnapshotReady then metadataCount else 0)
      with SPARK_Mode => Off;

    function Loader_Metadata (Index : Positive) return Page_Span
      with SPARK_Mode => Off
    is
    begin
        if not bootSnapshotReady or else Index > metadataCount then
            raise MemoryAreas.InvalidMemoryMap with "Loader metadata span is not published";
        end if;
        return metadataSpans (Index);
    end Loader_Metadata;

    procedure Note_Metadata (Base, Length : Integer_Address)
      with SPARK_Mode => Off
    is
        Page : constant Integer_Address := Integer_Address (Boot_Modules.Page_Bytes);
        Item : constant Page_Span :=
          (First => Boot_Modules.Address (Base - Base mod Page),
           Limit => Boot_Modules.Address
             ((Base + Length + Page - 1) - (Base + Length + Page - 1) mod Page));
    begin
        metadataCount := 1;
        metadataSpans (1) := Item;
    end Note_Metadata;

    function Boot_Module_Count return Boot_Modules.Module_Count
      with SPARK_Mode => Off
    is
    begin
        return (if bootSnapshotReady then Boot_Modules.Count (bootCatalog) else 0);
    end Boot_Module_Count;

    function Boot_Module (Index : Positive) return Boot_Modules.Image
      with SPARK_Mode => Off
    is
    begin
        if not bootSnapshotReady or else Index > Boot_Modules.Count (bootCatalog) then
            raise MemoryAreas.InvalidMemoryMap with "Boot module is not published";
        end if;
        return Boot_Modules.Get (bootCatalog, Index);
    end Boot_Module;

    procedure Copy_Raw_Block
      (Dest  : out CuBit_Boot_Info.Raw_Block;
       Ready : out Boolean)
      with SPARK_Mode => Off
    is
    begin
        Ready := savedRawValid;
        if savedRawValid then
            Dest := savedRawBlock;
        else
            CuBit_Boot_Info.Initialize (Dest);
        end if;
    end Copy_Raw_Block;

    procedure Reserve_Hot_Swap_Range (First, Limit : Unsigned_64)
      with SPARK_Mode => Off
    is
        Page : constant Unsigned_64 := Unsigned_64 (Boot_Modules.Page_Bytes);
    begin
        if First = 0 or else Limit <= First
          or else First mod Page /= 0 or else Limit mod Page /= 0
          or else extraReservationCount >= Max_Extra_Reservations
        then
            return;
        end if;
        extraReservationCount := extraReservationCount + 1;
        extraReservations (extraReservationCount) :=
          (First => Boot_Modules.Address (First),
           Limit => Boot_Modules.Address (Limit));
    end Reserve_Hot_Swap_Range;

    procedure Parse_Raw_Block
      (Raw : CuBit_Boot_Info.Raw_Block;
       OK  : out Boolean)
      with SPARK_Mode => Off
    is
        use type CuBit_Boot_Info.Admission_Status;
        use type Firmware_Tables.Admission;
        Status : CuBit_Boot_Info.Admission_Status;
    begin
        OK := False;
        CuBit_Boot_Info.Validate
          (Raw, Unsigned_64 (Virtmem.PhysAddress'Last),
           bootMapSnapshot, bootMapCount, Status);
        if Status /= CuBit_Boot_Info.Success then
            print ("CuBit boot info admission: ");
            println (Natural'Image (CuBit_Boot_Info.Admission_Status'Pos (Status)));
            return;
        end if;

        savedRawBlock := Raw;
        savedRawValid := True;
        bootGeneration := Raw.Head.Boot_Generation;
        bootSecureBoot :=
          (Raw.Head.Flags and CuBit_Boot_Info.Flag_Secure_Boot_On) /= 0;
        bootHasTrustAnchor :=
          (Raw.Head.Flags and CuBit_Boot_Info.Flag_Has_Trust_Anchor) /= 0;
        bootTrustAnchorEmbedded :=
          (Raw.Head.Flags and CuBit_Boot_Info.Flag_Trust_Anchor_Embedded) /= 0;
        bootManifestSigned :=
          (Raw.Head.Flags and CuBit_Boot_Info.Flag_Boot_Manifest_Signed) /= 0;
        bootPreBootDMAProtected :=
          (Raw.Head.Flags and CuBit_Boot_Info.Flag_PreBoot_DMA_Protected) /= 0;
        if bootHasTrustAnchor then
            bootTrustAnchor := Raw.Trust_Anchor;
        else
            bootTrustAnchor := (others => <>);
        end if;
        bootHasNextAnchor :=
          (Raw.Head.Flags and CuBit_Boot_Info.Flag_Has_Next_Anchor) /= 0;
        if bootHasNextAnchor then
            bootNextTrustAnchor := Raw.Next_Trust_Anchor;
        else
            bootNextTrustAnchor := (others => <>);
        end if;

        --  Snapshot boot module descriptors into kernel-owned storage
        capturedModuleCount := Boot_Modules.Module_Count (Raw.Head.Module_Count);
        for I in 1 .. capturedModuleCount loop
            declare
                Len : constant Natural := Natural (Raw.Modules (I).Name_Length);
            begin
                capturedModules (I).First := Raw.Modules (I).First;
                capturedModules (I).Limit := Raw.Modules (I).Limit;
                capturedModules (I).Name := (Text => [others => ' '], Length => Len);
                for C in 1 .. Len loop
                    capturedModules (I).Name.Text (C) := Raw.Modules (I).Name (C);
                end loop;
            end;
        end loop;

        --  Validate ACPI RSDP copy via shared SPARK Firmware_Tables.Read_Root
        bootFirmwareRoot := (Status => Firmware_Tables.Truncated);
        if (Raw.Head.Flags and CuBit_Boot_Info.Flag_Has_ACPI_RSDP) /= 0 then
            declare
                Len : constant Natural := Natural (Raw.Head.RSDP_Length);
                RSDP_Buf : Firmware_Tables.Bytes (0 .. Len - 1);
            begin
                for I in 0 .. Len - 1 loop
                    RSDP_Buf (I) := Raw.RSDP (I);
                end loop;
                bootFirmwareRoot := Firmware_Tables.Read_Root (RSDP_Buf);
                if bootFirmwareRoot.Status /= Firmware_Tables.Accepted
                  or else bootFirmwareRoot.Extent /= Len
                then
                    return;
                end if;
            end;
        end if;

        --  Admit optional GOP linear framebuffer (headless UEFI has none)
        if (Raw.Head.Flags and CuBit_Boot_Info.Flag_Has_Framebuffer) /= 0 then
            bootFramebuffer := Boot_Framebuffer.Decode
              ((Base           => Raw.Framebuffer.Base,
                Width          => Raw.Framebuffer.Width,
                Height         => Raw.Framebuffer.Height,
                Pitch          => Raw.Framebuffer.Pitch,
                Kind           => 1,
                Depth          => Raw.Framebuffer.Depth,
                Red_Position   => Raw.Framebuffer.Red_Position,
                Red_Size       => Raw.Framebuffer.Red_Size,
                Green_Position => Raw.Framebuffer.Green_Position,
                Green_Size     => Raw.Framebuffer.Green_Size,
                Blue_Position  => Raw.Framebuffer.Blue_Position,
                Blue_Size      => Raw.Framebuffer.Blue_Size),
               Boot_Framebuffer.Address (Unsigned_64'Min
                 (Virtmem.LINEAR_PHYSICAL_LIMIT, CPUID.Physical_Address_Limit)),
               Framebuffer_Budget);
            if bootFramebuffer.State /= Boot_Framebuffer.Success
              or else bootFramebuffer.Value.Width < Boot_Font.Width + 1
              or else bootFramebuffer.Value.Height < 2 * Boot_Font.Height
            then
                return;
            end if;
        else
            bootFramebuffer := (State => Boot_Framebuffer.Headless);
        end if;

        OK := True;
    end Parse_Raw_Block;

    procedure Adopt_Raw_Block
      (Raw : CuBit_Boot_Info.Raw_Block;
       OK  : out Boolean)
      with SPARK_Mode => Off
    is
    begin
        bootInfoPhysical := 0;
        metadataCount := 0;
        Parse_Raw_Block (Raw, OK);
    end Adopt_Raw_Block;

    procedure Read_Information (Magic, Physical : Unsigned_64)
      with SPARK_Mode => Off
    is
        use type CuBit_Boot_Info.Admission_Status;
        Status : CuBit_Boot_Info.Admission_Status;
        Parsed : Boolean;
    begin
        CuBit_Boot_Info.Admit_Address
          (Magic, Physical, CuBit_Boot_Info.Bootstrap_Limit, Status);
        if Status /= CuBit_Boot_Info.Success then
            raise MemoryAreas.InvalidMemoryMap with "Invalid CuBit boot info address/magic";
        end if;
        if Overlaps_Kernel (Integer_Address (Physical), CuBit_Boot_Info.Raw_Block_Bytes) then
            raise MemoryAreas.InvalidMemoryMap with "CuBit boot info overlaps kernel storage";
        end if;

        declare
            Raw : CuBit_Boot_Info.Raw_Block
              with Import, Address => To_Address (Integer_Address (Physical));
        begin
            Parse_Raw_Block (Raw, Parsed);
            if not Parsed then
                raise MemoryAreas.InvalidMemoryMap with "Invalid CuBit boot metadata";
            end if;
            bootInfoPhysical := Physical;
        end;

        println ("UEFI: owned CuBit boot metadata admitted (64-bit direct long mode)");
    end Read_Information;

    procedure getMemoryAreas
      (Areas                : out Boot_Memory_Map;
       Last                 : out Natural;
       Preserve_Live_Memory : Boolean := False)
      with SPARK_Mode => Off
    is
        use type CuBit_Boot_Info.Region_Kind;
        Kinds : constant array (CuBit_Boot_Info.Region_Kind) of MemoryAreas.MemoryAreaType :=
          [CuBit_Boot_Info.Usable       => MemoryAreas.USABLE,
           CuBit_Boot_Info.Reserved     => MemoryAreas.RESERVED,
           CuBit_Boot_Info.ACPI_Reclaim => MemoryAreas.ACPI,
           CuBit_Boot_Info.ACPI_NVS     => MemoryAreas.HIBERNATE,
           CuBit_Boot_Info.Defective    => MemoryAreas.BAD];
        Count     : constant Natural := bootMapCount;
        kernelEnd : constant Integer_Address :=
          Virtmem.V2P (To_Address (Virtmem.STACK_TOP));
        Next      : Natural;

        procedure Require_Source_RAM (Base, Length : Integer_Address) is
        begin
            if Base = 0 or else Length = 0 or else
              Base >= Virtmem.BOOTSTRAP_PHYSICAL_LIMIT or else
              Length > Virtmem.BOOTSTRAP_PHYSICAL_LIMIT - Base
            then
                raise MemoryAreas.InvalidMemoryMap with "Loader buffer outside bootstrap mapping";
            end if;
            if Overlaps_Kernel (Base, Length) then
                raise MemoryAreas.InvalidMemoryMap with "Boot source overlaps kernel storage";
            end if;
            if not Boot_Modules.In_RAM (bootMapSnapshot (1 .. Count),
              Boot_Modules.Address (Base), Boot_Modules.Address (Base + Length))
            then
                raise MemoryAreas.InvalidMemoryMap with "Boot metadata is not independent RAM";
            end if;
        end Require_Source_RAM;

        procedure Reject_Metadata_Overlap
          (Item : Boot_Modules.Image; Base, Length : Integer_Address) is
        begin
            if Integer_Address (Item.First) < Base + Length and then
              Base < Integer_Address (Item.Page_Limit)
            then
                raise MemoryAreas.InvalidMemoryMap with "Boot payload overlaps metadata";
            end if;
        end Reject_Metadata_Overlap;
    begin
        Last := 0;
        Areas := [others => MemoryAreas.Empty_Area];
        if Boot_Modules.Sealed (bootCatalog) then
            raise MemoryAreas.InvalidMemoryMap with "Boot module snapshot already sealed";
        end if;
        if Count = 0 then
            raise MemoryAreas.InvalidMemoryMap with "Missing UEFI memory map";
        end if;

        if bootInfoPhysical /= 0 then
            Require_Source_RAM
              (Integer_Address (bootInfoPhysical), CuBit_Boot_Info.Raw_Block_Bytes);
            Note_Metadata
              (Integer_Address (bootInfoPhysical), CuBit_Boot_Info.Raw_Block_Bytes);
        end if;

        for I in 1 .. capturedModuleCount loop
            declare
                Status : Boot_Modules.Status;
                use type Boot_Modules.Status;
            begin
                Boot_Modules.Append
                  (bootCatalog, bootMapSnapshot (1 .. Count),
                   capturedModules (I).First, capturedModules (I).Limit,
                   Boot_Modules.Address (kernelEnd),
                   capturedModules (I).Name, Status);
                if Status /= Boot_Modules.Success then
                    print ("Boot module admission: ");
                    case Status is
                        when Boot_Modules.Duplicate_Name => println ("duplicate module name");
                        when Boot_Modules.Overlapping_Payload => println ("overlapping payload pages");
                        when Boot_Modules.Invalid_Range => println ("invalid payload range/alignment");
                        when Boot_Modules.Invalid_Name => println ("empty module name");
                        when Boot_Modules.Not_RAM => println ("payload pages are not usable RAM");
                        when Boot_Modules.Capacity_Exceeded => println ("catalog capacity exceeded");
                        when Boot_Modules.Already_Sealed => println ("catalog already sealed");
                        when Boot_Modules.Success => null;
                    end case;
                    raise MemoryAreas.InvalidMemoryMap with "Invalid boot module catalog";
                end if;
            end;
        end loop;
        Boot_Modules.Seal (bootCatalog);

        if bootInfoPhysical /= 0 then
            for I in 1 .. capturedModuleCount loop
                declare
                    Item : constant Boot_Modules.Image := Boot_Modules.Get (bootCatalog, I);
                begin
                    Reject_Metadata_Overlap
                      (Item, Integer_Address (bootInfoPhysical), CuBit_Boot_Info.Raw_Block_Bytes);
                end;
            end loop;
        end if;

        print ("Boot reservations: kernel image to "); print (kernelEnd);
        print (", "); print (Integer (capturedModuleCount)); print (" modules, ");
        print (Integer (metadataCount)); println (" loader metadata spans");

        for I in 1 .. Count loop
            if not bootMapSnapshot (I).Empty then
                Areas (I) := (kind      => Kinds (bootMapSnapshot (I).Kind),
                              startAddr => Integer_Address (bootMapSnapshot (I).First),
                              endAddr   => Integer_Address (bootMapSnapshot (I).Last));
                if bootMapSnapshot (I).Kind = CuBit_Boot_Info.Usable then
                    if Areas (I).endAddr < kernelEnd then
                        Areas (I).kind := MemoryAreas.RESERVED;
                    elsif Areas (I).startAddr < kernelEnd then
                        Areas (I).startAddr := kernelEnd;
                    end if;
                end if;
            end if;
        end loop;

        Areas (Count + 1) :=
          (kind => MemoryAreas.RESERVED, startAddr => Config.MIN_PHYS_ALLOC,
           endAddr => kernelEnd - 1);

        Next := Count + Boot_Records;
        for I in 1 .. capturedModuleCount loop
            declare
                Item : constant Boot_Modules.Image := Boot_Modules.Get (bootCatalog, I);
            begin
                Next := Next + 1;
                Areas (Next) := (kind      => MemoryAreas.BOOT_RESERVED,
                                 startAddr => Integer_Address (Item.First),
                                 endAddr   => Integer_Address (Item.Page_Limit) - 1);
            end;
        end loop;

        for I in 1 .. metadataCount loop
            Next := Next + 1;
            Areas (Next) := (kind      => MemoryAreas.BOOT_RESERVED,
                             startAddr => Integer_Address (metadataSpans (I).First),
                             endAddr   => Integer_Address (metadataSpans (I).Limit) - 1);
        end loop;

        for I in 1 .. extraReservationCount loop
            Next := Next + 1;
            Areas (Next) := (kind      => MemoryAreas.BOOT_RESERVED,
                             startAddr => Integer_Address (extraReservations (I).First),
                             endAddr   => Integer_Address (extraReservations (I).Limit) - 1);
        end loop;

        if bootFramebuffer.State = Boot_Framebuffer.Success then
            declare
                Item : constant Boot_Framebuffer.Description := bootFramebuffer.Value;
            begin
                if Item.Map_First < Boot_Framebuffer.Address (kernelEnd) then
                    raise MemoryAreas.InvalidMemoryMap with
                      "Boot framebuffer overlaps retained boot memory";
                end if;
                for R in Count + Boot_Records + 1 .. Next loop
                    if Boot_Framebuffer.Overlaps (Item,
                        Boot_Framebuffer.Address (Areas (R).startAddr),
                        Boot_Framebuffer.Address (Areas (R).endAddr) + 1)
                    then
                        raise MemoryAreas.InvalidMemoryMap with
                          "Boot framebuffer overlaps retained boot memory";
                    end if;
                end loop;
                for Region of bootMapSnapshot (1 .. Count) loop
                    if not Region.Empty and then
                      Region.Kind in CuBit_Boot_Info.ACPI_Reclaim |
                                     CuBit_Boot_Info.ACPI_NVS |
                                     CuBit_Boot_Info.Defective and then
                      Boot_Framebuffer.Overlaps (Item,
                        Boot_Framebuffer.Address (Region.First),
                        Boot_Framebuffer.Address (Region.Last) + 1)
                    then
                        raise MemoryAreas.InvalidMemoryMap with
                          "Boot framebuffer overlaps protected firmware memory";
                    end if;
                end loop;
                Areas (Count + 2) :=
                  (kind      => MemoryAreas.VIDEO,
                   startAddr => Integer_Address (Item.Map_First),
                   endAddr   => Integer_Address (Item.Map_Limit - 1));
            end;
        end if;

        if not Preserve_Live_Memory then
            for I in 1 .. capturedModuleCount loop
                declare
                    Item : constant Boot_Modules.Image := Boot_Modules.Get (bootCatalog, I);
                begin
                    if Item.Limit < Item.Page_Limit then
                        declare
                            Payload : CuBit_Boot_Info.Bytes
                              (0 .. Natural (Item.Page_Limit - Item.First) - 1)
                              with Import, Address => Virtmem.P2Va (Integer_Address (Item.First));
                        begin
                            Boot_Modules.Clear_Padding (Payload, Natural (Item.Limit - Item.First));
                        end;
                    end if;
                end;
            end loop;
        end if;

        bootSnapshotReady := True;
        Last := Next;
    end getMemoryAreas;

end Boot_Info;
