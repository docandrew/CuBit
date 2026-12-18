------------------------------------------------------------------------------
--  CuBitOS — AArch64 ACPI Parser (RSDP/XSDT/MADT GICC/GICD/GICR) with
--  QEMU virt GICv3/SMP Fallback
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Conversion;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with ACPI_IORT;
with Acpi_Its;
with Acpi_Gtdt;
with Boot_Info;
with BuddyAllocator;
with Config;
with CPU_Topology;
with CPU_Topology.Boot;
with CuBit_Boot_Info;
with Firmware_Tables;
with Firmware_Tables.Provisioning;
with GICv3;
with GICv3_ITS;
with Mem_mgr;
with PL011;
with PSCI;
with TextIO; use TextIO;

package body acpi is
   use type System.Address;
   use type Firmware_Tables.Admission;
   use type Firmware_Tables.Root_Kind;

   QEMU_Virt_GICD_Phys     : constant Unsigned_64 := 16#0800_0000#;
   QEMU_Virt_GICR_Phys     : constant Unsigned_64 := 16#080A_0000#;
   QEMU_Virt_Fallback_CPUs : constant Natural     := 4;

   --  ARM64 MADT entry types (ACPI 5.0+ / 6.x)
   MADT_GICC          : constant Unsigned_8 := 11;
   MADT_GICD          : constant Unsigned_8 := 12;
   MADT_GIC_MSI_FRAME : constant Unsigned_8 := 13;
   MADT_GICR          : constant Unsigned_8 := 14;
   MADT_GIC_ITS       : constant Unsigned_8 := 15;

   GICD_Phys_Found      : Unsigned_64 := 0;
   GICR_Phys_Found      : Unsigned_64 := 0;
   GICC_Phys_Found      : Unsigned_64 := 0;
   GIC_Version_Found    : Unsigned_8  := 0;
   MSI_Frame_Phys_Found : Unsigned_64 := 0;
   MSI_SPI_Base_Found   : Unsigned_32 := 0;
   MSI_SPI_Count_Found  : Unsigned_32 := 0;
   MSI_Read_TYPER       : Boolean     := False;
   PSCI_Conduit_Found   : Boolean     := False;
   PSCI_Use_HVC_Found   : Boolean     := True;
   SPCR_UART_Phys_Found : Unsigned_64 := 0;
   GICC_CPU_Count       : Natural     := 0;
   MADT_CPU_MPIDRs      : GICv3.MPIDR_Array := [others => 0];
   Discovered_MPIDRs    : GICv3.MPIDR_Array := [others => 0];

   function Read_MPIDR_EL1_Aff return Unsigned_64 is
      Raw : Unsigned_64;
   begin
      Asm ("mrs %0, mpidr_el1",
           Outputs  => Unsigned_64'Asm_Output ("=r", Raw),
           Volatile => True);
      return Raw and 16#FF_00FF_FFFF#;
   end Read_MPIDR_EL1_Aff;

   procedure Map_MMIO_Range (Phys_Base : Unsigned_64; Byte_Length : Unsigned_64) is
      function Map_Page is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
      Page_Mask  : constant Unsigned_64 := not Unsigned_64'(16#FFF#);
      First_Page : Unsigned_64;
      Last_Page  : Unsigned_64;
      Cur        : Unsigned_64;
      OK         : Boolean;
   begin
      if Phys_Base = 0 or else Byte_Length = 0 then
         return;
      end if;
      First_Page := Phys_Base and Page_Mask;
      Last_Page  := (Phys_Base + Byte_Length - 1) and Page_Mask;
      if Last_Page > Unsigned_64 (Virtmem.PhysAddress'Last) then
         return;
      end if;
      Cur := First_Page;
      loop
         OK := Map_Page (Virtmem.PhysAddress (Cur), Virtmem.PG_IO);
         if not OK then
            println ("ACPI: WARNING failed to map MMIO page");
            return;
         end if;
         exit when Cur = Last_Page;
         Cur := Cur + 4096;
      end loop;
   end Map_MMIO_Range;

   function Read_U8 (Addr : Integer_Address) return Unsigned_8 is
      B : Unsigned_8 with Import, Address => To_Address (Addr);
   begin
      return B;
   end Read_U8;

   function Read_U16 (Addr : Integer_Address) return Unsigned_16 is
   begin
      return Unsigned_16 (Read_U8 (Addr))
        or Shift_Left (Unsigned_16 (Read_U8 (Addr + 1)), 8);
   end Read_U16;

   function Read_U32 (Addr : Integer_Address) return Unsigned_32 is
   begin
      return Unsigned_32 (Read_U8 (Addr))
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 1)), 8)
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 2)), 16)
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 3)), 24);
   end Read_U32;

   function Read_U64 (Addr : Integer_Address) return Unsigned_64 is
   begin
      return Unsigned_64 (Read_U32 (Addr))
        or Shift_Left (Unsigned_64 (Read_U32 (Addr + 4)), 32);
   end Read_U64;

   function Admit_Table (Physical : Unsigned_64; Expected : String := "") return Boolean is
      Length : Unsigned_32;
      Name   : Firmware_Tables.Signature;
   begin
      if not Boot_Info.Firmware_Readable (Physical, 36) then
         return False;
      end if;
      declare
         Prefix : CuBit_Boot_Info.Bytes (0 .. 35) with Import,
           Address => Virtmem.P2Va (Integer_Address (Physical));
      begin
         Length := CuBit_Boot_Info.Read_32 (Prefix, 4);
         for I in Name'Range loop
            Name (I) := Character'Val (Prefix (I - 1));
         end loop;
      end;
      if (Expected /= "" and then Name /= Expected) or else
        Length < 36 or else Length > Unsigned_32 (Positive'Last) or else
        not Boot_Info.Firmware_Readable (Physical, Unsigned_64 (Length))
      then
         return False;
      end if;
      declare
         Raw : Firmware_Tables.Bytes (1 .. Natural (Length)) with Import,
           Address => Virtmem.P2Va (Integer_Address (Physical));
      begin
         return Firmware_Tables.Read_Table (Raw, Name).Status = Firmware_Tables.Accepted;
      end;
   end Admit_Table;

   Source_Inventory : Firmware_Tables.Catalog.State;

   package Capture_Storage is
      type Capture_Pool is limited record
         Base     : System.Address := System.Null_Address;
         Capacity : Storage_Count  := 0;
         Consumed : Boolean        := False;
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
         Size, Alignment : Storage_Count)
      is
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
         Size, Alignment : Storage_Count)
      is
         pragma Unreferenced (Pool, Address, Size, Alignment);
      begin
         raise Program_Error with "ACPI snapshot lifetime violation";
      end Deallocate;

      function Storage_Size (Pool : Capture_Pool) return Storage_Count is
        (Pool.Capacity);
   end Capture_Storage;

   use Capture_Storage;
   Snapshot_Pool : Capture_Pool;
   type Snapshot_Access is access Firmware_Tables.Snapshots.State;
   for Snapshot_Access'Simple_Storage_Pool use Snapshot_Pool;
   Boot_Snapshot     : Snapshot_Access := null;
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
      Result : out Firmware_Tables.Snapshots.Transfers.Transfer_Result)
   is
   begin
      if Boot_Snapshot = null then
         Destination := [others => 0];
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
      Block_Limit : constant Storage_Count :=
        BuddyAllocator.blockSize (BuddyAllocator.Order'Last);
      Budget : constant Positive := Positive
        (Storage_Count'Min (Block_Limit, Storage_Count (Positive'Last)));
      Layout : constant Plan := Select_Capacity
        (Source_Inventory, Firmware_Tables.Catalog.Max_Tables, Budget, Budget);
      Success : Boolean;
   begin
      if Capture_Attempted then
         return;
      end if;
      Capture_Attempted := True;
      if Layout.Status /= Approved then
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
         Snapshot_Pool.Base     := Block;
         Snapshot_Pool.Capacity := BuddyAllocator.blockSize (Order);
         declare
            Raw : Firmware_Tables.Bytes (1 .. Natural (Snapshot_Pool.Capacity))
              with Import, Address => Block;
         begin
            Raw := [others => 0];
         end;
         Boot_Snapshot := new Sized_Snapshot;
      end;
      Firmware_Tables.Snapshots.Begin_Snapshot (Boot_Snapshot.all, Table_Count);
      if Table_Snapshot_State /= Firmware_Tables.Snapshots.Building then
         return;
      end if;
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
         if not Success then
            exit;
         end if;
      end loop;
      Firmware_Tables.Snapshots.Seal (Boot_Snapshot.all);
   end Capture_Tables;

   procedure Copy_Table
     (Index : Positive; Destination : out Firmware_Tables.Bytes;
      Result : out Table_Copy_Status)
   is
      Success : Boolean;
   begin
      Destination := [others => 0];
      Result := Snapshot_Unavailable;
      if Table_Snapshot_State /= Firmware_Tables.Snapshots.Ready then
         return;
      end if;
      Result := No_Table;
      if Index > Snapshot_Table_Count then
         return;
      end if;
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
         Firmware_Tables.Catalog.Include
           (Source_Inventory,
            (Physical => Physical,
             Extent   => Natural (CuBit_Boot_Info.Read_32 (Header, 4)),
             Name     => Name,
             Revision => Header (8)));
      end;
   end Retain_Source;

   function checksumACPI (tableAddr : in System.Address; len : in Unsigned_32)
     return Boolean
   is
      tableBytes : Storage_Array (1 .. Storage_Offset (len))
        with Import, Volatile, Address => tableAddr;
      sum : Unsigned_32 := 0;
   begin
      for i in 1 .. len loop
         sum := sum + Unsigned_32 (tableBytes (Storage_Offset (i)));
      end loop;
      return (sum mod 16#100#) = 0;
   end checksumACPI;

   procedure parseMADT (madtAddr : in System.Address) is
      madtAddrInt : constant Integer_Address := To_Integer (madtAddr);
      madtLength  : constant Unsigned_32 := Read_U32 (madtAddrInt + 4);
      entries_i   : Integer_Address := madtAddrInt + 44;
      endMADT     : constant Integer_Address := madtAddrInt + Integer_Address (madtLength);
      entryType   : Unsigned_8;
      entryLen    : Unsigned_8;
   begin
      while entries_i < endMADT loop
         exit when endMADT - entries_i < 2;
         entryType := Read_U8 (entries_i);
         entryLen  := Read_U8 (entries_i + 1);
         exit when entryLen < 2 or else Integer_Address (entryLen) > endMADT - entries_i;

         case entryType is
            when MADT_GICC =>
               if entryLen >= 76 then
                  declare
                     Flags        : constant Unsigned_32 := Read_U32 (entries_i + 12);
                     GICC_Base    : constant Unsigned_64 := Read_U64 (entries_i + 32);
                     Per_CPU_GICR : constant Unsigned_64 := Read_U64 (entries_i + 60);
                     MPIDR        : constant Unsigned_64 := Read_U64 (entries_i + 68);
                  begin
                     if GICC_Phys_Found = 0 and then GICC_Base /= 0 then
                        GICC_Phys_Found := GICC_Base;
                     end if;
                     --  Bit 0 = Enabled, Bit 3 = Online Capable (ACPI 6.3+)
                     if (Flags and 16#09#) /= 0 and then
                        GICC_CPU_Count < Config.MAX_SMP_CPUS and then
                        GICC_CPU_Count < 255
                     then
                        MADT_CPU_MPIDRs (GICC_CPU_Count) := MPIDR and 16#FF_00FF_FFFF#;
                        if GICR_Phys_Found = 0 and then Per_CPU_GICR /= 0 then
                           GICR_Phys_Found := Per_CPU_GICR;
                        end if;
                        GICC_CPU_Count := GICC_CPU_Count + 1;
                     end if;
                  end;
               end if;

            when MADT_GICD =>
               if entryLen >= 24 then
                  GICD_Phys_Found   := Read_U64 (entries_i + 8);
                  GIC_Version_Found := Read_U8 (entries_i + 20);
               end if;

            when MADT_GIC_MSI_FRAME =>
               if entryLen >= 24 and then MSI_Frame_Phys_Found = 0 then
                  declare
                     Phys  : constant Unsigned_64 := Read_U64 (entries_i + 8);
                     Flags : constant Unsigned_32 := Read_U32 (entries_i + 16);
                     Count : constant Unsigned_32 := Unsigned_32 (Read_U16 (entries_i + 20));
                     Base  : constant Unsigned_32 := Unsigned_32 (Read_U16 (entries_i + 22));
                  begin
                     if Phys /= 0 then
                        MSI_Frame_Phys_Found := Phys;
                        MSI_SPI_Count_Found := Count;
                        MSI_SPI_Base_Found := Base;
                        MSI_Read_TYPER := (Flags and 1) = 0;
                     end if;
                  end;
               end if;

            when MADT_GICR =>
               if entryLen >= 16 and then GICR_Phys_Found = 0 then
                  GICR_Phys_Found := Read_U64 (entries_i + 4);
               end if;

            when MADT_GIC_ITS =>
               if entryLen >= 20 then
                  declare
                     ITS_ID   : constant Unsigned_32 := Read_U32 (entries_i + 4);
                     ITS_Phys : constant Unsigned_64 := Read_U64 (entries_i + 8);
                  begin
                     Acpi_Its.Record_MADT_ITS (ITS_ID, ITS_Phys);
                  end;
               end if;

            when others =>
               null;
         end case;

         entries_i := entries_i + Integer_Address (entryLen);
      end loop;
   end parseMADT;

   procedure Apply_Platform_Defaults is
      use type GICv3.GIC_Mode;
      use type PSCI.Conduit_Kind;
      Discovered_Count : Natural := 0;
      Count            : Natural;
      Use_GICv2        : Boolean := False;
      BSP_MPIDR        : constant Unsigned_64 := Read_MPIDR_EL1_Aff;
   begin
      if PSCI_Conduit_Found then
         if PSCI_Use_HVC_Found then
            PSCI.Configure (PSCI.Conduit_HVC);
         else
            PSCI.Configure (PSCI.Conduit_SMC);
         end if;
      end if;

      if SPCR_UART_Phys_Found /= 0 then
         Map_MMIO_Range (SPCR_UART_Phys_Found, 4096);
         PL011.Configure (SPCR_UART_Phys_Found);
      end if;

      if GIC_Version_Found in 3 | 4 or else GICR_Phys_Found /= 0 then
         Use_GICv2 := False;
      elsif GIC_Version_Found in 1 | 2 or else GICC_Phys_Found /= 0 then
         Use_GICv2 := True;
      else
         Use_GICv2 := False;
      end if;

      if GICD_Phys_Found = 0 then
         GICD_Phys_Found := QEMU_Virt_GICD_Phys;
      end if;

      if Use_GICv2 then
         Map_MMIO_Range (GICD_Phys_Found, 16#1000#);
         Map_MMIO_Range (GICC_Phys_Found, 16#2000#);
         GICv3.Configure_GICv2 (GICD_Phys_Found, GICC_Phys_Found);
      else
         if GICR_Phys_Found = 0 then
            GICR_Phys_Found := QEMU_Virt_GICR_Phys;
         end if;
         declare
            Redist_Cnt : constant Unsigned_64 :=
              Unsigned_64 (Natural'Max (GICC_CPU_Count, QEMU_Virt_Fallback_CPUs));
         begin
            Map_MMIO_Range (GICD_Phys_Found, 16#1_0000#);
            Map_MMIO_Range (GICR_Phys_Found, Redist_Cnt * 16#0002_0000#);
         end;
         GICv3.Configure (GICD_Phys_Found, GICR_Phys_Found);
      end if;

      lapicAddr := Virtmem.PhysAddress (GICD_Phys_Found);
      if not Use_GICv2 and then MSI_Frame_Phys_Found /= 0 then
         Map_MMIO_Range (MSI_Frame_Phys_Found, 16#1000#);
         GICv3.Configure_MSI_Frame
           (MSI_Frame_Phys_Found, MSI_SPI_Base_Found, MSI_SPI_Count_Found,
            Read_TYPER => MSI_Read_TYPER);
      end if;

      if GICC_CPU_Count > 0 then
         --  Ensure logical CPU 0 always maps to the running BSP MPIDR.
         for I in 1 .. GICC_CPU_Count - 1 loop
            if MADT_CPU_MPIDRs (I) = BSP_MPIDR then
               declare
                  Tmp : constant Unsigned_64 := MADT_CPU_MPIDRs (0);
               begin
                  MADT_CPU_MPIDRs (0) := MADT_CPU_MPIDRs (I);
                  MADT_CPU_MPIDRs (I) := Tmp;
               end;
               exit;
            end if;
         end loop;
         CPU_Topology.Initialize (CPU_Topology.Boot.CPUs, 0);
         GICv3.Register_CPU_MPIDR (0, MADT_CPU_MPIDRs (0));
         for C in 1 .. GICC_CPU_Count - 1 loop
            CPU_Topology.Include_CPU
              (CPU_Topology.Boot.CPUs, CPU_Topology.APIC_ID (C));
            GICv3.Register_CPU_MPIDR (C, MADT_CPU_MPIDRs (C));
         end loop;
      elsif not Use_GICv2 then
         GICv3.Discover_Redistributors (Discovered_MPIDRs, Discovered_Count);
         if Discovered_Count > 0 then
            Count := Natural'Min (Discovered_Count, Config.MAX_SMP_CPUS);
            CPU_Topology.Initialize (CPU_Topology.Boot.CPUs, 0);
            GICv3.Register_CPU_MPIDR (0, Discovered_MPIDRs (0));
            for C in 1 .. Count - 1 loop
               CPU_Topology.Include_CPU
                 (CPU_Topology.Boot.CPUs, CPU_Topology.APIC_ID (C));
               GICv3.Register_CPU_MPIDR (C, Discovered_MPIDRs (C));
            end loop;
            GICC_CPU_Count := Count;
         else
            CPU_Topology.Initialize (CPU_Topology.Boot.CPUs, 0);
            GICv3.Register_CPU_MPIDR (0, 0);
            for C in 1 .. QEMU_Virt_Fallback_CPUs - 1 loop
               CPU_Topology.Include_CPU
                 (CPU_Topology.Boot.CPUs, CPU_Topology.APIC_ID (C));
               GICv3.Register_CPU_MPIDR (C, Unsigned_64 (C));
            end loop;
            GICC_CPU_Count := QEMU_Virt_Fallback_CPUs;
         end if;
      else
         CPU_Topology.Initialize (CPU_Topology.Boot.CPUs, 0);
         GICv3.Register_CPU_MPIDR (0, BSP_MPIDR);
         GICC_CPU_Count := 1;
      end if;

      numCPUs := Natural (CPU_Topology.Count (CPU_Topology.Boot.CPUs));
      if GICv3.Active_Mode = GICv3.Mode_GICv2 then
         print ("GICv2: GICD=");
         print (lapicAddr);
         print (" GICC=");
         println (Virtmem.PhysAddress (GICv3.GICC_Phys_Base));
         print ("GICv2: CPUs=");
         println (numCPUs);
      else
         print ("GICv3: GICD="); println (lapicAddr);
         if Acpi_Its.Present then
            for I in 0 .. Acpi_Its.ITS_Count - 1 loop
               print ("GICv3-ITS: base=");
               print (Virtmem.PhysAddress (Acpi_Its.ITS_Phys_Base (I)));
               print (" id=");
               println (Natural (Acpi_Its.ITS_ID (I)));
            end loop;
            if Acpi_Its.IORT_Present then
               print ("GICv3-ITS: IORT RC mappings=");
               println (Acpi_Its.RC_Mapping_Count);
            end if;
         elsif GICv3.MSI_Frame_Base /= 0 then
            print ("GICv2m: base=");
            print (Virtmem.PhysAddress (GICv3.MSI_Frame_Base));
            print (" spi=");
            print (Natural (GICv3.MSI_SPI_Base));
            print (" count=");
            println (Natural (GICv3.MSI_SPI_Count));
         end if;
         print ("GICv3: CPUs="); println (numCPUs);
      end if;
      print ("PSCI: conduit=");
      println (if PSCI.Active_Conduit = PSCI.Conduit_SMC then "SMC" else "HVC");
      if PL011.Is_Enabled then
         print ("PL011: base=");
         println (Virtmem.PhysAddress (PL011.Phys_Base));
      end if;
      if Acpi_Gtdt.Watchdog.Valid then
         print ("GTDT: SBSA watchdog refresh=");
         print (Virtmem.PhysAddress (Acpi_Gtdt.Watchdog.Refresh_Base));
         print (" control=");
         print (Virtmem.PhysAddress (Acpi_Gtdt.Watchdog.Control_Base));
         print (" gsiv=");
         println (Natural (Acpi_Gtdt.Watchdog.GSIV));
      end if;
   end Apply_Platform_Defaults;

   function setup return Boolean is
      handedRoot : constant Firmware_Tables.Root_Result := Boot_Info.Firmware_Root;
      useXSDT    : Boolean;
      sdtAddr    : Unsigned_64;
      sdtPtrSize : Unsigned_32;
      sdtLen     : Unsigned_32;
      numEntries : Unsigned_32;
      entries_0  : Integer_Address;
      entryPhys  : Unsigned_64;
   begin
      if Table_Snapshot_State /= Firmware_Tables.Snapshots.Empty then
         println ("ACPI: repeated discovery after snapshot construction refused");
         return False;
      end if;
      Firmware_Tables.Catalog.Reset (Source_Inventory);
      Acpi_Its.Reset;
      Acpi_Gtdt.Reset;
      GICD_Phys_Found      := 0;
      GICR_Phys_Found      := 0;
      GICC_Phys_Found      := 0;
      GIC_Version_Found    := 0;
      MSI_Frame_Phys_Found := 0;
      MSI_SPI_Base_Found   := 0;
      MSI_SPI_Count_Found  := 0;
      MSI_Read_TYPER       := False;
      PSCI_Conduit_Found   := False;
      PSCI_Use_HVC_Found   := True;
      SPCR_UART_Phys_Found := 0;
      MADT_CPU_MPIDRs      := [others => 0];
      tpm2Desc := (others => <>);
      GICC_CPU_Count  := 0;
      ACPI_IORT.Reset;

      if handedRoot.Status /= Firmware_Tables.Accepted then
         println ("ACPI: UEFI RSDP root missing; using QEMU virt GICv3/SMP fallback");
         Firmware_Tables.Catalog.Seal (Source_Inventory);
         Capture_Tables;
         Apply_Platform_Defaults;
         return True;
      end if;

      useXSDT := handedRoot.Kind = Firmware_Tables.XSDT;
      sdtAddr := handedRoot.Address;
      sdtPtrSize := (if useXSDT then 8 else 4);

      if not Admit_Table (sdtAddr, (if useXSDT then "XSDT" else "RSDT")) then
         println ("ACPI: invalid root SDT; using QEMU virt GICv3/SMP fallback");
         Firmware_Tables.Catalog.Seal (Source_Inventory);
         Capture_Tables;
         Apply_Platform_Defaults;
         return True;
      end if;

      declare
         sdtVirt : constant System.Address := Virtmem.P2Va (Integer_Address (sdtAddr));
         sdtInt  : constant Integer_Address := To_Integer (sdtVirt);
      begin
         sdtLen := Read_U32 (sdtInt + 4);
         if sdtLen < 36 or else (sdtLen - 36) mod sdtPtrSize /= 0
           or else not checksumACPI (sdtVirt, sdtLen)
         then
            println ("ACPI: root SDT checksum/length invalid; using QEMU virt fallback");
            Firmware_Tables.Catalog.Seal (Source_Inventory);
            Capture_Tables;
            Apply_Platform_Defaults;
            return True;
         end if;
      end;

      Retain_Source (sdtAddr);
      numEntries := (sdtLen - 36) / sdtPtrSize;
      entries_0 := Integer_Address (Virtmem.P2V (Integer_Address (sdtAddr))) + 36;

      for I in 0 .. numEntries - 1 loop
         declare
            Slot_Addr : constant Integer_Address :=
              entries_0 + Integer_Address (I * sdtPtrSize);
         begin
            if sdtPtrSize = 4 then
               entryPhys := Unsigned_64 (Read_U32 (Slot_Addr));
            else
               entryPhys := Read_U64 (Slot_Addr);
            end if;
         end;

         if entryPhys /= 0 and then Admit_Table (entryPhys) then
            Retain_Source (entryPhys);
            declare
               tableAddr : constant System.Address :=
                 Virtmem.P2Va (Integer_Address (entryPhys));
               descHdr   : DescriptionHeader with Import, Volatile,
                 Address => tableAddr;
            begin
               if descHdr.signature = "APIC" and then descHdr.length >= 44 then
                  parseMADT (tableAddr);
               elsif descHdr.signature = "FACP" then
                  declare
                     fadt        : FADTRecord with Import, Volatile, Address => tableAddr;
                     tableLength : constant Unsigned_32 := descHdr.length;
                     legacyBytes : constant Unsigned_32 :=
                       fadt.flags'Position + fadt.flags'Size / 8;
                     extendedDSDTEnd : constant Unsigned_32 :=
                       fadt.exDsdt'Position + fadt.exDsdt'Size / 8;
                     extendedControlEnd : constant Unsigned_32 :=
                       fadt.exFirmwareControl'Position + fadt.exFirmwareControl'Size / 8;
                     dsdtPhysical : Unsigned_64;
                  begin
                     if tableLength >= legacyBytes then
                        declare
                           Data : Firmware_Tables.Bytes (1 .. Natural (tableLength))
                             with Import, Address => tableAddr;
                        begin
                           powerRegisters := Firmware_Tables.Power_Registers.Decode (Data);
                        end;
                        facsAddr := Unsigned_64 (fadt.firmwareControl);
                        if tableLength >= extendedControlEnd and then fadt.exFirmwareControl /= 0 then
                           facsAddr := fadt.exFirmwareControl;
                        end if;
                        dsdtPhysical := Unsigned_64 (fadt.dsdt);
                        if tableLength >= extendedDSDTEnd and then fadt.exDsdt /= 0 then
                           dsdtPhysical := fadt.exDsdt;
                        end if;
                        if dsdtPhysical /= 0 and then
                          dsdtPhysical <= Unsigned_64 (Virtmem.PhysAddress'Last) -
                            (SDTRecordHeader'Size / 8 - 1) and then
                          Admit_Table (dsdtPhysical, "DSDT")
                        then
                           Retain_Source (dsdtPhysical);
                        end if;
                     end if;
                     --  ACPI 5.1+ FADT ARM_BOOT_ARCH (offset 129, 2 bytes):
                     --    bit 0 = PSCI_COMPLIANT, bit 1 = PSCI_USE_HVC (0 => SMC).
                     if tableLength >= 131 then
                        declare
                           ARM_Boot : constant Unsigned_16 :=
                             Read_U16 (To_Integer (tableAddr) + 129);
                        begin
                           if (ARM_Boot and 16#0001#) /= 0 then
                              PSCI_Conduit_Found := True;
                              PSCI_Use_HVC_Found := (ARM_Boot and 16#0002#) /= 0;
                           end if;
                        end;
                     end if;
                  end;
               elsif descHdr.signature = "SPCR" and then descHdr.length >= 52 then
                  declare
                     Base_Int : constant Integer_Address := To_Integer (tableAddr);
                     If_Type  : constant Unsigned_8  := Read_U8 (Base_Int + 36);
                     Space_ID : constant Unsigned_8  := Read_U8 (Base_Int + 40);
                     Addr     : constant Unsigned_64 := Read_U64 (Base_Int + 44);
                  begin
                     --  0x03 = ARM PL011, 0x0D = SBSA 32-bit, 0x0E = SBSA Generic
                     if Space_ID = 0 and then Addr /= 0
                       and then If_Type in 16#03# | 16#0D# | 16#0E#
                     then
                        SPCR_UART_Phys_Found := Addr;
                     end if;
                  end;
               elsif descHdr.signature = "MCFG" and then descHdr.length >= 60 then
                  declare
                     mcfg : MCFGRecord with Import, Volatile, Address => tableAddr;
                  begin
                     pcieConfig := mcfg.entries;
                  end;
               elsif descHdr.signature = "GTDT" and then descHdr.length >= 96 then
                  Acpi_Gtdt.Parse (tableAddr, descHdr.length);
               elsif descHdr.signature = "TPM2" then
                  declare
                     Data : Firmware_Tables.Bytes (1 .. Natural (descHdr.length))
                       with Import, Address => tableAddr;
                     Item : constant Firmware_Tables.TPM2.Descriptor :=
                       Firmware_Tables.TPM2.Decode
                         (Data, Unsigned_64 (Integer_Address'Min
                           (Virtmem.PhysAddress'Last,
                            Integer_Address'Last - Virtmem.LINEAR_BASE)));
                  begin
                     if Item.Valid and then not tpm2Desc.Valid then
                        tpm2Desc := Item;
                     end if;
                  end;
               elsif descHdr.signature = "IORT" then
                  if descHdr.length >= 48 then
                     Acpi_Its.Parse_IORT (tableAddr, descHdr.length);
                  end if;
                  ACPI_IORT.Parse (tableAddr, descHdr.length);
               end if;
            end;
         end if;
      end loop;

      Firmware_Tables.Catalog.Seal (Source_Inventory);
      Capture_Tables;
      Apply_Platform_Defaults;
      return True;
   end setup;

   type MPIDR_Wire_Array is array (0 .. Config.MAX_SMP_CPUS - 1) of Unsigned_64;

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
      IORT_Data         : ACPI_IORT.IORT_Facts;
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
      GICD_Phys         : Unsigned_64;
      GICR_Phys         : Unsigned_64;
      GICC_Phys         : Unsigned_64;
      GIC_Is_V2         : Boolean;
      PSCI_Use_SMC      : Boolean;
      PL011_Phys        : Unsigned_64;
      MSI_Frame_Phys    : Unsigned_64;
      MSI_SPI_Base      : Unsigned_32;
      MSI_SPI_Count     : Unsigned_32;
      CPU_MPIDRs        : MPIDR_Wire_Array;
      Watchdog          : Acpi_Gtdt.Watchdog_Descriptor;
      ITS_Data          : Acpi_Its.ITS_Facts;
      GICv3_ITS_Data    : GICv3_ITS.Hot_Swap_State;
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
         ACPI_IORT.Export_Facts (Wire.IORT_Data);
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
         Wire.GICD_Phys         := GICv3.GICD_Phys_Base;
         Wire.GICR_Phys         := GICv3.GICR_Phys_Base;
         Wire.GICC_Phys         := GICv3.GICC_Phys_Base;
         Wire.GIC_Is_V2         :=
           GICv3."=" (GICv3.Active_Mode, GICv3.Mode_GICv2);
         Wire.PSCI_Use_SMC      :=
           PSCI."=" (PSCI.Active_Conduit, PSCI.Conduit_SMC);
         Wire.PL011_Phys        := PL011.Phys_Base;
         Wire.MSI_Frame_Phys    := GICv3.MSI_Frame_Base;
         Wire.MSI_SPI_Base      := GICv3.MSI_SPI_Base;
         Wire.MSI_SPI_Count     := GICv3.MSI_SPI_Count;
         for C in MPIDR_Wire_Array'Range loop
            Wire.CPU_MPIDRs (C) := GICv3.Get_CPU_MPIDR (C);
         end loop;
         Wire.Watchdog          := Acpi_Gtdt.Watchdog;
         Acpi_Its.Export_Facts (Wire.ITS_Data);
         GICv3_ITS.Export_Hot_Swap_State (Wire.GICv3_ITS_Data);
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
         ACPI_IORT.Adopt_Facts (Wire.IORT_Data);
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
         if Wire.PSCI_Use_SMC then
            PSCI.Configure (PSCI.Conduit_SMC);
         else
            PSCI.Configure (PSCI.Conduit_HVC);
         end if;
         if Wire.PL011_Phys /= 0 then
            Map_MMIO_Range (Wire.PL011_Phys, 4096);
            PL011.Configure (Wire.PL011_Phys);
         end if;
         if Wire.GIC_Is_V2 then
            Map_MMIO_Range (Wire.GICD_Phys, 16#1000#);
            Map_MMIO_Range (Wire.GICC_Phys, 16#2000#);
            GICv3.Configure_GICv2 (Wire.GICD_Phys, Wire.GICC_Phys);
         else
            Map_MMIO_Range (Wire.GICD_Phys, 16#1_0000#);
            Map_MMIO_Range
              (Wire.GICR_Phys,
               Unsigned_64 (Natural'Max (Wire.Num_CPUs, 1)) * 16#0002_0000#);
            GICv3.Configure (Wire.GICD_Phys, Wire.GICR_Phys);
         end if;
         if not Wire.GIC_Is_V2 and then Wire.MSI_Frame_Phys /= 0 then
            Map_MMIO_Range (Wire.MSI_Frame_Phys, 16#1000#);
            GICv3.Configure_MSI_Frame
              (Wire.MSI_Frame_Phys, Wire.MSI_SPI_Base, Wire.MSI_SPI_Count,
               Read_TYPER => False);
         end if;
         for C in MPIDR_Wire_Array'Range loop
            GICv3.Register_CPU_MPIDR (C, Wire.CPU_MPIDRs (C));
         end loop;
         Acpi_Gtdt.Adopt (Wire.Watchdog);
         Acpi_Its.Adopt_Facts (Wire.ITS_Data);
         GICv3_ITS.Adopt_Hot_Swap_State (Wire.GICv3_ITS_Data);
      end;
      OK := True;
   end Adopt_Hot_Swap_State;

end acpi;
