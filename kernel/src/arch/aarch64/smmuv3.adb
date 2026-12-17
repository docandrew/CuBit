-------------------------------------------------------------------------------
-- CuBitOS — AArch64 ARM SMMUv3 Driver
-- Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;

with ACPI_IORT;
with Acpi_Its;
with BuddyAllocator;
with Device_Memory_Diagnostics;
with Device_Memory_Publication;
with GICv3;
with GICv3_ITS;
with IO_Page_Tables; use IO_Page_Tables;
with IOMMU_Domains;
with Mem_mgr;
with Process.Stuck_Calls;
with Spinlocks;
with TextIO; use TextIO;
with Time;
with Util;
with Virtmem;

package body SMMUv3 with SPARK_Mode => Off is

   package ID  renames IOMMU_Domains;
   package Pub renames Device_Memory_Publication;
   use type ACPI_IORT.IORT_Status;
   use type System.Address;
   use type ID.Domain_Status;
   use type ID.Bind_Status;
   use type ID.Map_Status;
   use type ID.Release_Status;

   ---------------------------------------------------------------------------
   -- ARM SMMUv3 Registers (ARM IHI 0070)
   ---------------------------------------------------------------------------
   SMMU_IDR0            : constant Unsigned_64 := 16#0000#;
   SMMU_IDR1            : constant Unsigned_64 := 16#0004#;
   SMMU_IDR5            : constant Unsigned_64 := 16#0014#;
   SMMU_IIDR            : constant Unsigned_64 := 16#0018#;
   SMMU_AIDR            : constant Unsigned_64 := 16#001C#;
   SMMU_CR0             : constant Unsigned_64 := 16#0020#;
   SMMU_CR0ACK          : constant Unsigned_64 := 16#0024#;
   SMMU_CR1             : constant Unsigned_64 := 16#0028#;
   SMMU_CR2             : constant Unsigned_64 := 16#002C#;
   SMMU_IRQ_CTRL        : constant Unsigned_64 := 16#0050#;
   SMMU_IRQ_CTRLACK     : constant Unsigned_64 := 16#0054#;
   SMMU_GERROR          : constant Unsigned_64 := 16#0060#;
   SMMU_GERRORN         : constant Unsigned_64 := 16#0064#;
   SMMU_STRTAB_BASE     : constant Unsigned_64 := 16#0080#;
   SMMU_STRTAB_BASE_CFG : constant Unsigned_64 := 16#0088#;
   SMMU_CMDQ_BASE       : constant Unsigned_64 := 16#0090#;
   SMMU_CMDQ_PROD       : constant Unsigned_64 := 16#0098#;
   SMMU_CMDQ_CONS       : constant Unsigned_64 := 16#009C#;
   SMMU_EVENTQ_BASE     : constant Unsigned_64 := 16#00A0#;
   -- Page 1 (+64 KiB) holds EventQ PROD/CONS
   SMMU_EVENTQ_PROD     : constant Unsigned_64 := 16#100A8#;
   SMMU_EVENTQ_CONS     : constant Unsigned_64 := 16#100AC#;

   -- IDR0 bits (ARM IHI 0070 6.3.1)
   IDR0_S1P             : constant Unsigned_32 := 2 ** 1;
   IDR0_TTF_AARCH64     : constant Unsigned_32 := 2 ** 3;
   IDR0_COHACC          : constant Unsigned_32 := 2 ** 4;
   IDR0_TTENDIAN_SHIFT    : constant := 21;
   IDR0_TTENDIAN_MASK     : constant Unsigned_32 := 16#0000_0003#;
   IDR0_TTENDIAN_BE       : constant Unsigned_32 := 3;
   IDR0_STALL_MODEL_SHIFT : constant := 24;
   IDR0_STALL_MODEL_MASK  : constant Unsigned_32 := 16#0000_0003#;

   -- IDR1 bits (ARM IHI 0070 6.3.2)
   IDR1_SIDSIZE_MASK    : constant Unsigned_32 := 16#0000_003F#;
   IDR1_EVENTQS_SHIFT   : constant := 16;
   IDR1_EVENTQS_MASK    : constant Unsigned_32 := 16#0000_001F#;
   IDR1_CMDQS_SHIFT     : constant := 21;
   IDR1_CMDQS_MASK      : constant Unsigned_32 := 16#0000_001F#;
   IDR1_QUEUES_PRESET   : constant Unsigned_32 := 2 ** 29;
   IDR1_TABLES_PRESET   : constant Unsigned_32 := 2 ** 30;

   -- IDR5 bits
   IDR5_OAS_MASK        : constant Unsigned_32 := 16#0000_000F#;
   IDR5_GRAN4K          : constant Unsigned_32 := 2 ** 4;

   -- CR0 bits
   CR0_SMMUEN           : constant Unsigned_32 := 2 ** 0;
   CR0_PRIQEN           : constant Unsigned_32 := 2 ** 1;
   CR0_EVENTQEN         : constant Unsigned_32 := 2 ** 2;
   CR0_CMDQEN           : constant Unsigned_32 := 2 ** 3;
   CR0_ATSCHK           : constant Unsigned_32 := 2 ** 4;
   CR0_ALL_ENABLES      : constant Unsigned_32 :=
     CR0_SMMUEN or CR0_PRIQEN or CR0_EVENTQEN or CR0_CMDQEN or CR0_ATSCHK;

   -- CR1 cacheability/shareability
   CR1_WB_ISH           : constant Unsigned_32 := 16#0D75#; -- QUEUE/TABLE IC=WB, OC=WB, SH=ISH
   CR1_NC_OSH           : constant Unsigned_32 := 16#0820#; -- QUEUE/TABLE IC=NC, OC=NC, SH=OSH

   -- CR2 bits
   CR2_RECINVSID        : constant Unsigned_32 := 2 ** 1;
   CR2_PTM              : constant Unsigned_32 := 2 ** 2;

   -- IRQ_CTRL bits
   IRQ_CTRL_GERROR_EN   : constant Unsigned_32 := 2 ** 0;
   IRQ_CTRL_EVENTQ_EN   : constant Unsigned_32 := 2 ** 2;

   -- GERROR bits
   GERROR_CMDQ_ERR      : constant Unsigned_32 := 2 ** 0;
   GERROR_EVENTQ_ABT    : constant Unsigned_32 := 2 ** 2;

   -- Queue/Table geometry
   STE_Bytes            : constant := 64;
   CD_Bytes             : constant := 64;
   CMD_Bytes            : constant := 16;
   EVENT_Bytes          : constant := 32;
   CMDQ_Max_Log2        : constant := 8;  -- 256 * 16B = 4 KiB (1 page)
   EVENTQ_Max_Log2      : constant := 7;  -- 128 * 32B = 4 KiB (1 page)
   ST_Max_Log2          : constant := 16; -- 65536 * 64B = 4 MiB (order 10)
   ST_Min_Log2          : constant := 8;  -- 256 * 64B = 16 KiB (order 2)
   CD_Pool_Order        : constant := 1;  -- 2 pages = 8 KiB = 128 * 64B CDs

   -- STE fields
   STE0_V               : constant Unsigned_64 := 1;
   STE0_CONFIG_S1_TRANS : constant Unsigned_64 := Shift_Left (Unsigned_64'(5), 1); -- 0b101
   STE1_S1DSS_CD0       : constant Unsigned_64 := 2; -- 0b10
   STE1_WB_ISH          : constant Unsigned_64 :=
     Shift_Left (Unsigned_64'(1), 2)   -- S1CIR = WB
     or Shift_Left (Unsigned_64'(1), 4) -- S1COR = WB
     or Shift_Left (Unsigned_64'(3), 6); -- S1CSH = ISH
   STE1_NC_OSH          : constant Unsigned_64 :=
     Shift_Left (Unsigned_64'(2), 6);  -- S1CSH = OSH
   STE1_S1STALLD        : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 27);

   -- CD fields
   CD0_T0SZ_48          : constant Unsigned_64 := 16; -- 64 - 48
   CD0_WB_ISH           : constant Unsigned_64 :=
     Shift_Left (Unsigned_64'(1), 8)    -- IR0 = WB
     or Shift_Left (Unsigned_64'(1), 10) -- OR0 = WB
     or Shift_Left (Unsigned_64'(3), 12); -- SH0 = ISH
   CD0_NC_OSH           : constant Unsigned_64 :=
     Shift_Left (Unsigned_64'(2), 12);  -- SH0 = OSH
   CD0_EPD1             : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 30);
   CD0_V                : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 31);
   CD0_IPS_SHIFT        : constant := 32;
   CD0_AFFD             : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 35);
   CD0_AA64             : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 41);
   CD0_R                : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 45);
   CD0_A                : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 46);
   CD0_ASET             : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), 47);
   CD0_ASID_SHIFT       : constant := 48;
   CD_MAIR_WB           : constant Unsigned_64 := 16#0000_0000_0000_00FF#; -- Attr0 = Normal WB-WA

   -- Stage-1 VMSAv8-64 PTE bits (4 KiB granule, AP[1]=1, AF=1, nG=1, PXN=1, UXN=1)
   -- AttrIndx=0 (MAIR byte 0 = 0xFF Normal WB-WA), SH=ISH (0b11)
   -- AttrIndx=1 (MAIR byte 1 = 0x00 Device-nGnRnE), SH=OSH (0b10)
   S1_Table_Bits        : constant Unsigned_64 := 16#0000_0000_0000_0003#;
   S1_Leaf_Base         : constant Unsigned_64 := 16#0060_0000_0000_0F43#;
   S1_Leaf_Device       : constant Unsigned_64 := 16#0060_0000_0000_0E47#;
   S1_Leaf_AP2_RO       : constant Unsigned_64 := 16#0000_0000_0000_0080#;
   S1_Addr_Mask         : constant Unsigned_64 := 16#000F_FFFF_FFFF_F000#;

   -- SMMUv3 Commands
   CMD_CFGI_STE         : constant Unsigned_64 := 16#03#;
   CMD_CFGI_ALL         : constant Unsigned_64 := 16#04#;
   CMD_CFGI_CD          : constant Unsigned_64 := 16#05#;
   CMD_TLBI_NH_ALL      : constant Unsigned_64 := 16#10#;
   CMD_TLBI_NH_ASID     : constant Unsigned_64 := 16#11#;
   CMD_TLBI_NH_VA       : constant Unsigned_64 := 16#12#;
   CMD_SYNC             : constant Unsigned_64 := 16#46#;

   -- Event codes
   EVT_F_UUT            : constant Unsigned_64 := 16#01#;
   EVT_C_BAD_STREAMID   : constant Unsigned_64 := 16#02#;
   EVT_F_STE_FETCH      : constant Unsigned_64 := 16#03#;
   EVT_C_BAD_STE        : constant Unsigned_64 := 16#04#;
   EVT_C_BAD_SUBSTREAM  : constant Unsigned_64 := 16#08#;
   EVT_F_CD_FETCH       : constant Unsigned_64 := 16#09#;
   EVT_C_BAD_CD         : constant Unsigned_64 := 16#0A#;
   EVT_F_WALK_EABT      : constant Unsigned_64 := 16#0B#;
   EVT_F_TRANSLATION    : constant Unsigned_64 := 16#10#;
   EVT_F_ADDR_SIZE      : constant Unsigned_64 := 16#11#;
   EVT_F_ACCESS         : constant Unsigned_64 := 16#12#;
   EVT_F_PERMISSION     : constant Unsigned_64 := 16#13#;

   -- Deadlines (matching VT-d driver bounds)
   Command_Deadline_US      : constant := 1_000_000;
   Invalidation_Deadline_US : constant := 1_000_000;
   Wait_Poll_Limit          : constant := 100_000_000;

   Fault_Reports_Per_Second : constant := 32;
   Milliseconds_Per_Second  : constant := 1000;

   ---------------------------------------------------------------------------
   -- State
   ---------------------------------------------------------------------------
   subtype Unit_Index is Positive range 1 .. ID.Maximum_Units;

   type Unit_State is (Unused, Ready, Translating, Failed);

   type Unit_Record is record
      State          : Unit_State      := Unused;
      Physical       : Unsigned_64     := 0;
      Registers      : Integer_Address := 0;
      Coherent        : Boolean         := False;
      Stall_Supported : Boolean         := False;
      OAS             : Natural         := 0; -- IDR5.OAS code (0..6)
      SIDSize        : Natural         := 0;
      ST_Phys        : Unsigned_64     := 0;
      ST_Log2        : Natural         := 0;
      CMDQ_Phys      : Unsigned_64     := 0;
      CMDQ_Log2      : Natural         := 0;
      CMDQ_Prod      : Unsigned_32     := 0;
      EVENTQ_Phys    : Unsigned_64     := 0;
      EVENTQ_Log2    : Natural         := 0;
      Event_GSIV     : Unsigned_32     := 0;
      GError_GSIV    : Unsigned_32     := 0;
   end record;

   type Unit_Array is array (Unit_Index) of Unit_Record;
   type Domain_Root_Array is array (ID.Domain_Index) of Unsigned_64;
   type Domain_Flag_Array is array (ID.Domain_Index) of Boolean;
   type Domain_SID_Array  is array (ID.Domain_Index) of Unsigned_32;

   Units             : Unit_Array;
   Unit_Total        : Natural := 0;
   Ledger            : ID.Ledger;
   CD_Pool_Phys      : Unsigned_64 := 0;
   Domain_Roots      : Domain_Root_Array := [others => 0];
   Domain_Programmed : Domain_Flag_Array := [others => False];
   Domain_Stream_ID  : Domain_SID_Array  := [others => 0];

   Lock            : Spinlocks.Spinlock;
   Fault_Lock      : Spinlocks.Spinlock;
   Lock_Name       : aliased constant String := "SMMUv3";
   Fault_Lock_Name : aliased constant String := "SMMUv3 faults";

   Setup_Done      : Boolean := False;
   Any_Translating : Boolean := False with Volatile;

   Fault_Window     : Unsigned_64 := 0;
   Faults_In_Window : Natural := 0;
   Suppressed       : Unsigned_64 := 0;

   ---------------------------------------------------------------------------
   -- Low-level HVF-safe MMIO and cache-coherency helpers
   ---------------------------------------------------------------------------
   procedure Clean_DCache_PoC (Addr : System.Address; Len : Unsigned_64)
     with Import, Convention => C, External_Name => "aarch64_clean_dcache_poc";

   function Linear (Physical : Unsigned_64) return System.Address is
     (Virtmem.P2Va (Virtmem.PhysAddress (Physical)));

   procedure Make_Visible
     (Addr     : System.Address;
      Bytes    : Storage_Count;
      Coherent : Boolean)
   is
   begin
      if not Coherent then
         Clean_DCache_PoC (Addr, Unsigned_64 (Bytes));
      else
         Asm ("dsb ishst", Clobber => "memory", Volatile => True);
      end if;
   end Make_Visible;

   procedure Prepare_Read
     (Addr     : System.Address;
      Bytes    : Storage_Count;
      Coherent : Boolean)
   is
   begin
      if not Coherent then
         Clean_DCache_PoC (Addr, Unsigned_64 (Bytes));
      else
         Asm ("dsb ishld", Clobber => "memory", Volatile => True);
      end if;
   end Prepare_Read;

   function Read_32 (U : Unit_Index; Offset : Unsigned_64) return Unsigned_32 is
      Addr : constant Unsigned_64 :=
        Unsigned_64 (Units (U).Registers) + Offset;
      Val  : Unsigned_32;
   begin
      Asm ("ldr %w0, [%1]",
           Outputs  => Unsigned_32'Asm_Output ("=r", Val),
           Inputs   => Unsigned_64'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Val;
   end Read_32;

   procedure Write_32 (U : Unit_Index; Offset : Unsigned_64; Value : Unsigned_32) is
      Addr : constant Unsigned_64 :=
        Unsigned_64 (Units (U).Registers) + Offset;
   begin
      Asm ("str %w0, [%1]",
           Inputs   => [Unsigned_32'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write_32;

   procedure Write_64 (U : Unit_Index; Offset : Unsigned_64; Value : Unsigned_64) is
      Addr : constant Unsigned_64 :=
        Unsigned_64 (Units (U).Registers) + Offset;
   begin
      Asm ("str %0, [%1]",
           Inputs   => [Unsigned_64'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write_64;

   procedure Wait_32
     (U           : Unit_Index;
      Offset      : Unsigned_64;
      Mask        : Unsigned_32;
      Expect      : Unsigned_32;
      Deadline_US : Unsigned_64;
      OK          : out Boolean)
   is
      Start, Now : Unsigned_64;
      Clock      : Boolean;
   begin
      Time.Read_Monotonic (Start, Clock);
      for Poll in 1 .. Wait_Poll_Limit loop
         if (Read_32 (U, Offset) and Mask) = Expect then
            OK := True;
            return;
         end if;
         if Clock then
            Time.Read_Monotonic (Now, Clock);
            exit when Clock and then Now >= Start and then Now - Start > Deadline_US;
         end if;
         Asm ("yield", Volatile => True);
      end loop;
      OK := (Read_32 (U, Offset) and Mask) = Expect;
   end Wait_32;

   procedure Set_CR0_Bits
     (U    : Unit_Index;
      Val  : Unsigned_32;
      Mask : Unsigned_32;
      OK   : out Boolean)
   is
   begin
      Write_32 (U, SMMU_CR0, Val);
      Wait_32 (U, SMMU_CR0ACK, Mask, Val and Mask, Command_Deadline_US, OK);
   end Set_CR0_Bits;

   ---------------------------------------------------------------------------
   -- Memory & Page-table helpers (4-level VMSAv8-64 Stage-1)
   ---------------------------------------------------------------------------
   procedure New_Page (Coherent : Boolean; Page : out Unsigned_64) is
      Frame  : Virtmem.PhysAddress;
      Ignore : System.Address;
      pragma Unreferenced (Ignore);
   begin
      BuddyAllocator.allocFrame (Frame);
      Page := Unsigned_64 (Frame);
      if Frame = 0 then
         return;
      end if;
      Ignore := Util.memset (Linear (Page), 0, IO_Page_Tables.Page_Bytes);
      Make_Visible (Linear (Page), IO_Page_Tables.Page_Bytes, Coherent);
   end New_Page;

   function Table_Read (Table : Unsigned_64; Index : Table_Index) return Unsigned_64 is
      Value : Unsigned_64 with Import, Volatile,
        Address => Linear (Table) + Storage_Offset (Index * Entry_Bytes);
   begin
      return Value;
   end Table_Read;

   procedure Table_Write
     (Table    : Unsigned_64;
      Index    : Table_Index;
      Value    : Unsigned_64;
      Coherent : Boolean)
   is
      Target : Unsigned_64 with Import, Volatile,
        Address => Linear (Table) + Storage_Offset (Index * Entry_Bytes);
   begin
      Target := Value;
      Make_Visible (Target'Address, Entry_Bytes, Coherent);
   end Table_Write;

   procedure Map_Page_S1
     (Root        : Unsigned_64;
      Address     : Unsigned_64;
      Frame       : Unsigned_64;
      Writable    : Boolean;
      Coherent    : Boolean;
      Success     : out Boolean;
      Device_MMIO : Boolean := False)
   is
      Table      : Unsigned_64 := Root;
      Idx        : Table_Index;
      Ent        : Unsigned_64;
      Next_Table : Unsigned_64;
      Leaf       : Unsigned_64;
   begin
      Success := False;
      if not In_Width (Address, Width_48) or else not Page_Aligned (Address)
        or else not Page_Aligned (Frame) or else Frame >= 2 ** 48
      then
         return;
      end if;

      for L in reverse Level range 2 .. 4 loop
         Idx := Index_Of (Address, L);
         Ent := Table_Read (Table, Idx);
         if (Ent and 1) = 0 then
            New_Page (Coherent, Next_Table);
            if Next_Table = 0 then
               return;
            end if;
            Table_Write (Table, Idx, (Next_Table and S1_Addr_Mask) or S1_Table_Bits, Coherent);
            Table := Next_Table;
         else
            Table := Ent and S1_Addr_Mask;
         end if;
      end loop;

      Idx := Index_Of (Address, 1);
      Ent := Table_Read (Table, Idx);
      if (Ent and 1) /= 0 then
         return;
      end if;
      Leaf := (Frame and S1_Addr_Mask)
        or (if Device_MMIO then S1_Leaf_Device else S1_Leaf_Base)
        or (if Writable then 0 else S1_Leaf_AP2_RO);
      Table_Write (Table, Idx, Leaf, Coherent);
      Success := True;
   end Map_Page_S1;

   procedure Unmap_Page_S1
     (Root     : Unsigned_64;
      Address  : Unsigned_64;
      Coherent : Boolean)
   is
      Table : Unsigned_64 := Root;
      Idx   : Table_Index;
      Ent   : Unsigned_64;
   begin
      if not In_Width (Address, Width_48) or else not Page_Aligned (Address) then
         return;
      end if;

      for L in reverse Level range 2 .. 4 loop
         Idx := Index_Of (Address, L);
         Ent := Table_Read (Table, Idx);
         if (Ent and 1) = 0 then
            return;
         end if;
         Table := Ent and S1_Addr_Mask;
      end loop;

      Idx := Index_Of (Address, 1);
      if (Table_Read (Table, Idx) and 1) /= 0 then
         Table_Write (Table, Idx, 0, Coherent);
      end if;
   end Unmap_Page_S1;

   ---------------------------------------------------------------------------
   -- Command Queue helpers
   ---------------------------------------------------------------------------
   function Queue_Wrap_Mask (Log2 : Natural) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), Log2));

   function Queue_Idx_Mask (Log2 : Natural) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), Log2) - 1);

   function Queue_Pos_Mask (Log2 : Natural) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), Log2 + 1) - 1);

   function Next_Queue_Pos (Pos : Unsigned_32; Log2 : Natural) return Unsigned_32 is
      Size      : constant Unsigned_32 := Shift_Left (Unsigned_32'(1), Log2);
      Idx       : constant Unsigned_32 := Pos and (Size - 1);
      Wrap      : constant Unsigned_32 := Pos and Size;
      Next_Idx  : constant Unsigned_32 := Idx + 1;
   begin
      if Next_Idx = Size then
         return Wrap xor Size;
      else
         return Wrap or Next_Idx;
      end if;
   end Next_Queue_Pos;

   function CMDQ_Has_Error (U : Unit_Index) return Boolean is
      Gerr  : constant Unsigned_32 := Read_32 (U, SMMU_GERROR);
      GerrN : constant Unsigned_32 := Read_32 (U, SMMU_GERRORN);
   begin
      return ((Gerr xor GerrN) and GERROR_CMDQ_ERR) /= 0;
   end CMDQ_Has_Error;

   procedure Enqueue_Command
     (U           : Unit_Index;
      Word0       : Unsigned_64;
      Word1       : Unsigned_64;
      Deadline_US : Unsigned_64;
      OK          : out Boolean)
   is
      Log2     : constant Natural := Units (U).CMDQ_Log2;
      Wrap_Bit : constant Unsigned_32 := Queue_Wrap_Mask (Log2);
      Idx_Mask : constant Unsigned_32 := Queue_Idx_Mask (Log2);
      Pos_Mask : constant Unsigned_32 := Queue_Pos_Mask (Log2);
      Prod     : constant Unsigned_32 := Units (U).CMDQ_Prod;
      Cons     : Unsigned_32;
      Start, Now : Unsigned_64;
      Clock    : Boolean;
   begin
      OK := False;
      if Units (U).CMDQ_Phys = 0 then
         return;
      end if;

      --  Wait until CMDQ is not full.
      Time.Read_Monotonic (Start, Clock);
      for Poll in 1 .. Wait_Poll_Limit loop
         if CMDQ_Has_Error (U) then
            return;
         end if;
         Cons := Read_32 (U, SMMU_CMDQ_CONS) and Pos_Mask;
         exit when (Prod xor Cons) /= Wrap_Bit;
         if Clock then
            Time.Read_Monotonic (Now, Clock);
            if Clock and then Now >= Start and then Now - Start > Deadline_US then
               return;
            end if;
         end if;
         Asm ("yield", Volatile => True);
      end loop;

      Cons := Read_32 (U, SMMU_CMDQ_CONS) and Pos_Mask;
      if (Prod xor Cons) = Wrap_Bit or else CMDQ_Has_Error (U) then
         return;
      end if;

      declare
         Slot_Idx  : constant Unsigned_32 := Prod and Idx_Mask;
         Slot_Addr : constant System.Address :=
           Linear (Units (U).CMDQ_Phys) + Storage_Offset (Slot_Idx) * CMD_Bytes;
         W0 : Unsigned_64 with Import, Volatile, Address => Slot_Addr;
         W1 : Unsigned_64 with Import, Volatile, Address => Slot_Addr + 8;
      begin
         W0 := Word0;
         W1 := Word1;
         Make_Visible (Slot_Addr, CMD_Bytes, Units (U).Coherent);
      end;

      Units (U).CMDQ_Prod := Next_Queue_Pos (Prod, Log2);
      Write_32 (U, SMMU_CMDQ_PROD, Units (U).CMDQ_Prod);
      OK := True;
   end Enqueue_Command;

   procedure Sync_CMDQ
     (U           : Unit_Index;
      Deadline_US : Unsigned_64;
      OK          : out Boolean)
   is
      Pos_Mask   : constant Unsigned_32 := Queue_Pos_Mask (Units (U).CMDQ_Log2);
      Start, Now : Unsigned_64;
      Clock      : Boolean;
      Cons       : Unsigned_32;
   begin
      Enqueue_Command (U, CMD_SYNC, 0, Deadline_US, OK);
      if not OK then
         return;
      end if;

      OK := False;
      Time.Read_Monotonic (Start, Clock);
      for Poll in 1 .. Wait_Poll_Limit loop
         if CMDQ_Has_Error (U) then
            return;
         end if;
         Cons := Read_32 (U, SMMU_CMDQ_CONS) and Pos_Mask;
         if Cons = (Units (U).CMDQ_Prod and Pos_Mask) then
            OK := True;
            return;
         end if;
         if Clock then
            Time.Read_Monotonic (Now, Clock);
            exit when Clock and then Now >= Start and then Now - Start > Deadline_US;
         end if;
         Asm ("yield", Volatile => True);
      end loop;
      Cons := Read_32 (U, SMMU_CMDQ_CONS) and Pos_Mask;
      OK := (not CMDQ_Has_Error (U)) and then Cons = (Units (U).CMDQ_Prod and Pos_Mask);
   end Sync_CMDQ;

   procedure Invalidate_All (U : Unit_Index; OK : out Boolean) is
   begin
      Enqueue_Command (U, CMD_CFGI_ALL, 31, Command_Deadline_US, OK);
      if not OK then
         return;
      end if;
      Enqueue_Command (U, CMD_TLBI_NH_ALL, 0, Command_Deadline_US, OK);
      if not OK then
         return;
      end if;
      Sync_CMDQ (U, Command_Deadline_US, OK);
   end Invalidate_All;

   procedure Invalidate_Device_Cfg
     (U         : Unit_Index;
      Stream_ID : Unsigned_32;
      OK        : out Boolean)
   is
      SID_High : constant Unsigned_64 := Shift_Left (Unsigned_64 (Stream_ID), 32);
   begin
      Enqueue_Command (U, CMD_CFGI_STE or SID_High, 1, Command_Deadline_US, OK);
      if not OK then
         return;
      end if;
      Enqueue_Command (U, CMD_CFGI_CD or SID_High, 1, Command_Deadline_US, OK);
      if not OK then
         return;
      end if;
      Sync_CMDQ (U, Command_Deadline_US, OK);
   end Invalidate_Device_Cfg;

   procedure Invalidate_Domain_TLB
     (U         : Unit_Index;
      Domain    : ID.Domain_Index;
      First     : Unsigned_64;
      Pages     : Unsigned_64;
      OK        : out Boolean)
   is
      ASID_High : constant Unsigned_64 := Shift_Left (Unsigned_64 (Domain), 48);
   begin
      if Pages > 256 then
         Enqueue_Command
           (U, CMD_TLBI_NH_ASID or ASID_High, 0, Invalidation_Deadline_US, OK);
         if not OK then
            return;
         end if;
      else
         for P in 0 .. Pages - 1 loop
            declare
               VA : constant Unsigned_64 :=
                 (First + P * IO_Page_Tables.Page_Bytes) and S1_Addr_Mask;
            begin
               Enqueue_Command
                 (U, CMD_TLBI_NH_VA or ASID_High, VA or 1,
                  Invalidation_Deadline_US, OK);
               if not OK then
                  return;
               end if;
            end;
         end loop;
      end if;
      Sync_CMDQ (U, Invalidation_Deadline_US, OK);
   end Invalidate_Domain_TLB;

   ---------------------------------------------------------------------------
   -- Context Descriptors & Stream Table Entries
   ---------------------------------------------------------------------------
   function CD_Phys_Of (D : ID.Domain_Index) return Unsigned_64 is
     (CD_Pool_Phys + Unsigned_64 (D - 1) * CD_Bytes);

   procedure Write_CD
     (U        : Unit_Index;
      D        : ID.Domain_Index;
      TTB0     : Unsigned_64)
   is
      Phys     : constant Unsigned_64 := CD_Phys_Of (D);
      Base     : constant System.Address := Linear (Phys);
      IPS      : constant Unsigned_64 := Unsigned_64 (Natural'Min (Units (U).OAS, 5));
      Cache    : constant Unsigned_64 :=
        (if Units (U).Coherent then CD0_WB_ISH else CD0_NC_OSH);
      DW0      : constant Unsigned_64 :=
        CD0_T0SZ_48
        or Cache
        or CD0_EPD1
        or CD0_V
        or Shift_Left (IPS, CD0_IPS_SHIFT)
        or CD0_AFFD
        or CD0_AA64
        or CD0_R
        or CD0_A
        or CD0_ASET
        or Shift_Left (Unsigned_64 (D), CD0_ASID_SHIFT);
      type CD_Words is array (0 .. 7) of Unsigned_64;
      CD : CD_Words with Import, Volatile, Address => Base;
   begin
      CD (7) := 0;
      CD (6) := 0;
      CD (5) := 0;
      CD (4) := 0;
      CD (3) := CD_MAIR_WB;
      CD (2) := 0;
      CD (1) := TTB0 and S1_Addr_Mask;
      Asm ("dsb ishst", Clobber => "memory", Volatile => True);
      CD (0) := DW0;
      Make_Visible (Base, CD_Bytes, Units (U).Coherent);
   end Write_CD;

   procedure Write_STE
     (U         : Unit_Index;
      Stream_ID : Unsigned_32;
      CD_Phys   : Unsigned_64)
   is
      Base  : constant System.Address :=
        Linear (Units (U).ST_Phys) + Storage_Offset (Stream_ID) * STE_Bytes;
      Cache : constant Unsigned_64 :=
        (if Units (U).Coherent then STE1_WB_ISH else STE1_NC_OSH);
      Stall : constant Unsigned_64 :=
        (if Units (U).Stall_Supported then STE1_S1STALLD else 0);
      DW1   : constant Unsigned_64 := STE1_S1DSS_CD0 or Cache or Stall;
      DW0   : constant Unsigned_64 :=
        STE0_V or STE0_CONFIG_S1_TRANS or (CD_Phys and 16#000F_FFFF_FFFF_FFC0#);
      type STE_Words is array (0 .. 7) of Unsigned_64;
      STE : STE_Words with Import, Volatile, Address => Base;
   begin
      for I in 2 .. 7 loop
         STE (I) := 0;
      end loop;
      STE (1) := DW1;
      Make_Visible (Base, STE_Bytes, Units (U).Coherent);
      STE (0) := DW0;
      Make_Visible (Base, 8, Units (U).Coherent);
   end Write_STE;

   ---------------------------------------------------------------------------
   -- Helpers & Domain management
   ---------------------------------------------------------------------------
   function Location (Who : Requester_ID) return String is
      Hex_Digits : constant String := "0123456789abcdef";
      function Two (V : Natural) return String is
        ([Hex_Digits (V / 16 + 1), Hex_Digits (V mod 16 + 1)]);
   begin
      return Two (Bus_Of (Who)) & ":" & Two (Device_Of (Who)) & "."
        & [Hex_Digits (Function_Of (Who) + 1)];
   end Location;

   procedure Unit_Note (U : Unit_Index; Text : String) is
   begin
      print ("SMMUv3: unit");
      print (Integer (U));
      print (" at ");
      print (Units (U).Physical);
      print (": ");
      println (Text);
   end Unit_Note;

   procedure Ensure_Domain
     (U         : Unit_Index;
      Who       : Requester_ID;
      Stream_ID : Unsigned_32;
      D         : out ID.Domain_Index;
      OK        : out Boolean)
   is
      Created : Boolean;
      Status  : ID.Domain_Status;
   begin
      OK := False;
      D := ID.Domain_Index'First;
      if Unsigned_64 (Stream_ID) >= Shift_Left (Unsigned_64'(1), Units (U).ST_Log2) then
         println ("SMMUv3: StreamID outside linear stream table");
         return;
      end if;

      ID.Create_Domain (Ledger, U, Who, D, Created, Status);
      if Status /= ID.Ready then
         println ("SMMUv3: CAPACITY domains (" & Natural'Image (ID.Maximum_Domains) & ")");
         return;
      end if;
      if Created then
         println ("SMMUv3: domain" & Natural'Image (D) & " for requester " & Location (Who)
                  & " SID" & Unsigned_32'Image (Stream_ID) & " on unit" & Natural'Image (U));
      end if;

      if Domain_Roots (D) = 0 then
         New_Page (Units (U).Coherent, Domain_Roots (D));
         if Domain_Roots (D) = 0 then
            println ("SMMUv3: no frame for domain page-table root");
            return;
         end if;
         --  ARM64 MSI writes (GICv2m and/or GICv3 ITS GITS_TRANSLATER) traverse
         --  the SMMUv3 Stage-1 table.
         if GICv3.MSI_Frame_Base /= 0 then
            declare
               MSI_Page : constant Unsigned_64 :=
                 GICv3.MSI_Frame_Base and S1_Addr_Mask;
               MSI_OK   : Boolean;
            begin
               Map_Page_S1
                 (Domain_Roots (D), MSI_Page, MSI_Page,
                  Writable => True, Coherent => Units (U).Coherent,
                  Success => MSI_OK, Device_MMIO => True);
               if not MSI_OK then
                  println ("SMMUv3: failed to map MSI doorbell page");
                  return;
               end if;
            end;
         end if;
         if GICv3_ITS.Is_Enabled then
            declare
               MSI_Page : constant Unsigned_64 :=
                 (if GICv3.MSI_Frame_Base /= 0
                  then GICv3.MSI_Frame_Base and S1_Addr_Mask
                  else 0);
            begin
               for I in 0 .. Acpi_Its.ITS_Count - 1 loop
                  declare
                     ITS_Base      : constant Unsigned_64 := Acpi_Its.ITS_Phys_Base (I);
                     Doorbell_Page : constant Unsigned_64 :=
                       (ITS_Base + GICv3_ITS.GITS_TRANSLATER_Offset) and S1_Addr_Mask;
                     Duplicate     : Boolean :=
                       (MSI_Page /= 0 and then Doorbell_Page = MSI_Page);
                     ITS_OK        : Boolean;
                  begin
                     for J in 0 .. I - 1 loop
                        if ((Acpi_Its.ITS_Phys_Base (J) + GICv3_ITS.GITS_TRANSLATER_Offset)
                            and S1_Addr_Mask) = Doorbell_Page
                        then
                           Duplicate := True;
                           exit;
                        end if;
                     end loop;
                     if ITS_Base /= 0 and then not Duplicate then
                        Map_Page_S1
                          (Domain_Roots (D), Doorbell_Page, Doorbell_Page,
                           Writable => True, Coherent => Units (U).Coherent,
                           Success => ITS_OK, Device_MMIO => True);
                        if not ITS_OK then
                           println ("SMMUv3: failed to map ITS doorbell page");
                           return;
                        end if;
                     end if;
                  end;
               end loop;
            end;
         end if;
      end if;

      if not Domain_Programmed (D) then
         Domain_Stream_ID (D) := Stream_ID;
         Write_CD (U, D, Domain_Roots (D));
         Write_STE (U, Stream_ID, CD_Phys_Of (D));
         Invalidate_Device_Cfg (U, Stream_ID, OK);
         if not OK then
            println ("SMMUv3: CFGI STE/CD failed");
            return;
         end if;
         Domain_Programmed (D) := True;
      end if;
      OK := True;
   end Ensure_Domain;

   procedure Map_Pages
     (U        : Unit_Index;
      D        : ID.Domain_Index;
      First    : Unsigned_64;
      Pages    : Unsigned_64;
      Writable : Boolean;
      Mapped   : out Unsigned_64)
   is
      Done : Boolean;
   begin
      Mapped := 0;
      while Mapped < Pages loop
         Map_Page_S1
           (Domain_Roots (D),
            First + Mapped * IO_Page_Tables.Page_Bytes,
            First + Mapped * IO_Page_Tables.Page_Bytes,
            Writable, Units (U).Coherent, Done);
         exit when not Done;
         Mapped := Mapped + 1;
      end loop;
   end Map_Pages;

   procedure Unmap_Pages
     (U     : Unit_Index;
      D     : ID.Domain_Index;
      First : Unsigned_64;
      Pages : Unsigned_64)
   is
   begin
      for P in 0 .. Pages - 1 loop
         Unmap_Page_S1
           (Domain_Roots (D),
            First + P * IO_Page_Tables.Page_Bytes,
            Units (U).Coherent);
      end loop;
   end Unmap_Pages;

   procedure Retire_Run (M : ID.Mapping_Index; Released : out Boolean) is
      D      : constant ID.Domain_Index := Ledger.Mappings (M).Domain;
      U      : constant Unit_Index := Ledger.Domains (D).Unit;
      First  : constant Unsigned_64 := Ledger.Mappings (M).First * IO_Page_Tables.Page_Bytes;
      Pages  : constant Unsigned_64 := Ledger.Mappings (M).Pages;
      Stamp  : Unsigned_64;
      OK     : Boolean;
      Status : ID.Release_Status;
   begin
      Released := False;
      Unmap_Pages (U, D, First, Pages);
      ID.Begin_Unmap (Ledger, M, Stamp);
      Invalidate_Domain_TLB (U, D, First, Pages, OK);
      if not OK then
         println ("SMMUv3: TLBI_NH_VA/CMD_SYNC timed out; frames quarantined");
         return;
      end if;
      ID.Complete_Flush (Ledger, D, Stamp);
      ID.Release (Ledger, M, Status);
      Released := Status = ID.Released;
   end Retire_Run;

   ---------------------------------------------------------------------------
   -- Setup
   ---------------------------------------------------------------------------
   procedure Prepare_Unit (U : Unit_Index) is
      function mapIOFrame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
      Info   : constant ACPI_IORT.SMMU_Unit := ACPI_IORT.Get_Unit (U);
      Pages  : constant Unsigned_64 := ACPI_IORT.SMMU_MMIO_Bytes / IO_Page_Tables.Page_Bytes;
      IDR0, IDR1, IDR5 : Unsigned_32;
      CR0_Now : Unsigned_32;
      OK      : Boolean;
      Ignore  : System.Address;
      pragma Unreferenced (Ignore);
   begin
      Units (U).Physical := Info.MMIO_Base;
      Units (U).Event_GSIV := Info.Event_GSIV;
      Units (U).GError_GSIV := Info.GError_GSIV;

      for P in 0 .. Pages - 1 loop
         if not mapIOFrame
           (Virtmem.PhysAddress (Info.MMIO_Base + P * IO_Page_Tables.Page_Bytes),
            Virtmem.PG_IO)
         then
            Units (U).State := Failed;
            Unit_Note (U, "MMIO registers could not be mapped");
            return;
         end if;
      end loop;
      Units (U).Registers := Virtmem.P2V (Virtmem.PhysAddress (Info.MMIO_Base));

      IDR0 := Read_32 (U, SMMU_IDR0);
      IDR1 := Read_32 (U, SMMU_IDR1);
      IDR5 := Read_32 (U, SMMU_IDR5);
      if IDR0 = Unsigned_32'Last or else IDR0 = 0 then
         Units (U).State := Failed;
         Unit_Note (U, "not responding (IDR0 all ones or zero)");
         return;
      end if;
      if (IDR0 and IDR0_S1P) = 0 or else (IDR0 and IDR0_TTF_AARCH64) = 0 then
         Units (U).State := Failed;
         Unit_Note (U, "Stage-1 AArch64 VMSAv8-64 unsupported");
         return;
      end if;
      if (Shift_Right (IDR0, IDR0_TTENDIAN_SHIFT) and IDR0_TTENDIAN_MASK) = IDR0_TTENDIAN_BE then
         Units (U).State := Failed;
         Unit_Note (U, "big-endian-only tables unsupported");
         return;
      end if;
      if (IDR1 and (IDR1_TABLES_PRESET or IDR1_QUEUES_PRESET)) /= 0 then
         Units (U).State := Failed;
         Unit_Note (U, "preset tables/queues unsupported");
         return;
      end if;
      if (IDR5 and IDR5_GRAN4K) = 0 then
         Units (U).State := Failed;
         Unit_Note (U, "4 KiB granule unsupported");
         return;
      end if;

      Units (U).Coherent := ((IDR0 and IDR0_COHACC) /= 0) and then Info.Coherent;
      Units (U).Stall_Supported :=
        (Shift_Right (IDR0, IDR0_STALL_MODEL_SHIFT) and IDR0_STALL_MODEL_MASK) = 0;
      Units (U).OAS      := Natural (IDR5 and IDR5_OAS_MASK);
      Units (U).SIDSize  := Natural'Min (Natural (IDR1 and IDR1_SIDSIZE_MASK), 32);
      if Units (U).SIDSize = 0 then
         Units (U).State := Failed;
         Unit_Note (U, "SIDSIZE is zero");
         return;
      end if;

      declare
         CMDQS   : constant Natural :=
           Natural (Shift_Right (IDR1, IDR1_CMDQS_SHIFT) and IDR1_CMDQS_MASK);
         EVENTQS : constant Natural :=
           Natural (Shift_Right (IDR1, IDR1_EVENTQS_SHIFT) and IDR1_EVENTQS_MASK);
      begin
         Units (U).CMDQ_Log2   := Natural'Min (CMDQS, CMDQ_Max_Log2);
         Units (U).EVENTQ_Log2 := Natural'Min (EVENTQS, EVENTQ_Max_Log2);
      end;

      --  Disable SMMU before touching CR1/CR2/base pointers.
      CR0_Now := Read_32 (U, SMMU_CR0);
      if (CR0_Now and CR0_ALL_ENABLES) /= 0 then
         Set_CR0_Bits (U, 0, CR0_ALL_ENABLES, OK);
         if not OK then
            Units (U).State := Failed;
            Unit_Note (U, "pre-boot CR0 disable timed out");
            return;
         end if;
      end if;

      --  Allocate linear Stream Table (try largest coverage up to ST_Max_Log2).
      declare
         Max_Log2   : constant Natural := Natural'Min (Units (U).SIDSize, ST_Max_Log2);
         Min_Log2   : constant Natural := Natural'Min (Units (U).SIDSize, ST_Min_Log2);
         Log2       : Natural := Max_Log2;
         Block      : System.Address := BuddyAllocator.NO_BLOCK_AVAILABLE;
         Order      : BuddyAllocator.Order;
         Total_Bytes : Unsigned_64;
      begin
         while Log2 >= Min_Log2 loop
            if Log2 <= 6 or else Log2 - 6 <= Natural (BuddyAllocator.Order'Last) then
               Order := (if Log2 <= 6 then 0 else BuddyAllocator.Order (Log2 - 6));
               BuddyAllocator.alloc (Order, Block);
               exit when Block /= BuddyAllocator.NO_BLOCK_AVAILABLE;
            end if;
            exit when Log2 = 0;
            Log2 := Log2 - 1;
         end loop;
         if Block = BuddyAllocator.NO_BLOCK_AVAILABLE then
            Units (U).State := Failed;
            Unit_Note (U, "no memory for linear stream table");
            return;
         end if;
         Total_Bytes := Shift_Left (Unsigned_64'(STE_Bytes), Log2);
         Ignore := Util.memset (Block, 0, Storage_Count (Total_Bytes));
         Make_Visible (Block, Storage_Count (Total_Bytes), Units (U).Coherent);
         Units (U).ST_Phys := Unsigned_64 (Virtmem.V2P (Block));
         Units (U).ST_Log2 := Log2;
      end;

      --  Allocate CMDQ and EVENTQ (1 page each).
      New_Page (Units (U).Coherent, Units (U).CMDQ_Phys);
      New_Page (Units (U).Coherent, Units (U).EVENTQ_Phys);
      if Units (U).CMDQ_Phys = 0 or else Units (U).EVENTQ_Phys = 0 then
         Units (U).State := Failed;
         Unit_Note (U, "no frame for CMDQ/EVENTQ");
         return;
      end if;
      Units (U).CMDQ_Prod := 0;

      Units (U).State := Ready;
      print ("SMMUv3: unit");
      print (Integer (U));
      print (" at ");
      print (Units (U).Physical);
      print (" IIDR=");
      print (Read_32 (U, SMMU_IIDR));
      print (" AIDR=");
      print (Read_32 (U, SMMU_AIDR));
      print (" SIDSIZE=");
      print (Units (U).SIDSize);
      print (" ST_Log2=");
      print (Units (U).ST_Log2);
      println (if Units (U).Coherent then " coherent" else " non-coherent");
   end Prepare_Unit;

   procedure Enable_Unit (U : Unit_Index) is
      OK       : Boolean;
      Gerr     : Unsigned_32;
      GerrN    : Unsigned_32;
      IRQ_Mask : Unsigned_32 := 0;
      CR0_En   : Unsigned_32 := CR0_CMDQEN or CR0_EVENTQEN;

      procedure Fail (Stage : String) is
      begin
         Units (U).State := Failed;
         Unit_Note (U, Stage & " timed out");
      end Fail;
   begin
      Write_32 (U, SMMU_CR1, (if Units (U).Coherent then CR1_WB_ISH else CR1_NC_OSH));
      Write_32 (U, SMMU_CR2, CR2_RECINVSID or CR2_PTM);

      Write_64 (U, SMMU_STRTAB_BASE, Units (U).ST_Phys);
      Write_32 (U, SMMU_STRTAB_BASE_CFG, Unsigned_32 (Units (U).ST_Log2));

      Write_64 (U, SMMU_CMDQ_BASE,
                Units (U).CMDQ_Phys or Unsigned_64 (Units (U).CMDQ_Log2));
      Write_32 (U, SMMU_CMDQ_PROD, 0);
      Write_32 (U, SMMU_CMDQ_CONS, 0);

      Write_64 (U, SMMU_EVENTQ_BASE,
                Units (U).EVENTQ_Phys or Unsigned_64 (Units (U).EVENTQ_Log2));
      Write_32 (U, SMMU_EVENTQ_PROD, 0);
      Write_32 (U, SMMU_EVENTQ_CONS, 0);

      --  Acknowledge any stale GERROR flags before enabling queues.
      Gerr  := Read_32 (U, SMMU_GERROR);
      GerrN := Read_32 (U, SMMU_GERRORN);
      if Gerr /= GerrN then
         Write_32 (U, SMMU_GERRORN, Gerr);
      end if;

      Set_CR0_Bits (U, CR0_En, CR0_En, OK);
      if not OK then
         Fail ("enabling CMDQ/EVENTQ");
         return;
      end if;

      Invalidate_All (U, OK);
      if not OK then
         Fail ("initial CFGI_ALL/TLBI_NH_ALL/SYNC");
         return;
      end if;

      --  Enable wired EventQ / GError GSIVs in GICv3 and SMMU_IRQ_CTRL.
      if Units (U).Event_GSIV >= 32 and then Units (U).Event_GSIV < 1020 then
         GICv3.Enable_IRQ (Units (U).Event_GSIV, Target_CPU => 0, Level_Triggered => False);
         IRQ_Mask := IRQ_Mask or IRQ_CTRL_EVENTQ_EN;
      end if;
      if Units (U).GError_GSIV >= 32 and then Units (U).GError_GSIV < 1020 then
         if Units (U).GError_GSIV /= Units (U).Event_GSIV then
            GICv3.Enable_IRQ (Units (U).GError_GSIV, Target_CPU => 0, Level_Triggered => False);
         end if;
         IRQ_Mask := IRQ_Mask or IRQ_CTRL_GERROR_EN;
      end if;
      if IRQ_Mask /= 0 then
         Write_32 (U, SMMU_IRQ_CTRL, IRQ_Mask);
         Wait_32 (U, SMMU_IRQ_CTRLACK, IRQ_Mask, IRQ_Mask, Command_Deadline_US, OK);
         if not OK then
            Fail ("SMMU_IRQ_CTRLACK");
            return;
         end if;
      end if;

      CR0_En := CR0_En or CR0_SMMUEN;
      Set_CR0_Bits (U, CR0_En, CR0_En, OK);
      if not OK then
         Fail ("enabling SMMUEN");
         return;
      end if;

      Units (U).State := Translating;
      Unit_Note (U, "translating");
   end Enable_Unit;

   procedure Report_State is
      Status            : Pub.IOMMU_Status := Pub.Active;
      Reason            : Pub.IOMMU_Reason := Pub.No_Reason;
      Translating_Units : Unsigned_64 := 0;
      Units_Listed      : Unsigned_64 := 0;
   begin
      case ACPI_IORT.Status is
         when ACPI_IORT.IORT_Absent =>
            Status := Pub.Degraded;
            Reason := Pub.No_DMAR;
         when ACPI_IORT.IORT_Rejected =>
            Status := Pub.Degraded;
            Reason := Pub.DMAR_Rejected;
         when ACPI_IORT.IORT_Accepted =>
            Units_Listed := Unsigned_64 (Unit_Total);
            for U in 1 .. Unit_Total loop
               if Units (U).State = Translating then
                  Translating_Units := Translating_Units + 1;
               else
                  Status := Pub.Degraded;
                  Reason := Pub.Unit_Failed;
               end if;
            end loop;
            if Translating_Units = 0 then
               Status := Pub.Degraded;
               Reason := Pub.No_Unit_Translating;
            end if;
      end case;

      Device_Memory_Diagnostics.Record_IOMMU_State
        (Shift_Left (Unsigned_64 (Pub.IOMMU_Status'Pos (Status)), Pub.State_Status_Shift)
         or Shift_Left (Unsigned_64 (Pub.IOMMU_Reason'Pos (Reason)), Pub.State_Reason_Shift)
         or Shift_Left (Units_Listed, Pub.State_Units_Shift)
         or Shift_Left (Translating_Units, Pub.State_Translating_Shift));
   end Report_State;

   procedure Setup is
      CD_Block : System.Address;
      Ignore   : System.Address;
      pragma Unreferenced (Ignore);
   begin
      if Setup_Done then
         return;
      end if;
      Setup_Done := True;
      Spinlocks.Initialize (Lock, Lock_Name'Access);
      Spinlocks.Initialize (Fault_Lock, Fault_Lock_Name'Access);

      if ACPI_IORT.Status = ACPI_IORT.IORT_Accepted and then ACPI_IORT.Unit_Count > 0 then
         BuddyAllocator.alloc (CD_Pool_Order, CD_Block);
         if CD_Block /= BuddyAllocator.NO_BLOCK_AVAILABLE then
            Ignore := Util.memset (CD_Block, 0, BuddyAllocator.blockSize (CD_Pool_Order));
            Clean_DCache_PoC (CD_Block, Unsigned_64 (BuddyAllocator.blockSize (CD_Pool_Order)));
            CD_Pool_Phys := Unsigned_64 (Virtmem.V2P (CD_Block));

            Unit_Total := ACPI_IORT.Unit_Count;
            for U in 1 .. Unit_Total loop
               Prepare_Unit (U);
            end loop;
            for U in 1 .. Unit_Total loop
               if Units (U).State = Ready then
                  Enable_Unit (U);
               end if;
               if Units (U).State = Translating then
                  Any_Translating := True;
               end if;
            end loop;
         else
            println ("SMMUv3: no memory for CD pool");
         end if;
      end if;

      Report_State;
   end Setup;

   function Translating return Boolean is (Any_Translating);

   ---------------------------------------------------------------------------
   -- Grants
   ---------------------------------------------------------------------------
   procedure Map_Grant
     (Requester : Unsigned_16;
      Owner     : Unsigned_64;
      Physical  : Unsigned_64;
      Pages     : Unsigned_64;
      Writable  : Boolean;
      Domain    : out Unsigned_64;
      Result    : out DMA_Remapping.Grant_Result)
   is
      Who       : constant Requester_ID := Requester;
      U         : Natural;
      Stream_ID : Unsigned_32;
      Found     : Boolean;
      D         : ID.Domain_Index;
      M         : ID.Mapping_Index;
      OK        : Boolean;
      Bound     : ID.Bind_Status;
      Status    : ID.Map_Status;
      Mapped    : Unsigned_64;
   begin
      Domain := 0;
      Result := DMA_Remapping.Unconfined;
      if not Any_Translating then
         return;
      end if;

      ACPI_IORT.Resolve_Stream_ID (0, Requester, U, Stream_ID, Found);
      if not Found or else U = 0 or else U > Unit_Total
        or else Units (U).State /= Translating
      then
         return;
      end if;

      Result := DMA_Remapping.Refused;
      if Owner = 0 or else Pages = 0 or else Pages > ID.Maximum_Run_Pages
        or else Physical mod IO_Page_Tables.Page_Bytes /= 0
        or else Physical / IO_Page_Tables.Page_Bytes >= ID.Frame_Limit
        or else not Run_In_Width (Physical, Pages, Width_48)
      then
         println ("SMMUv3: grant outside 48-bit address width refused");
         return;
      end if;

      Spinlocks.enterCriticalSection (Lock);
      Ensure_Domain (U, Who, Stream_ID, D, OK);
      if not OK then
         Spinlocks.exitCriticalSection (Lock);
         return;
      end if;

      ID.Bind_Owner (Ledger, D, ID.Owner_Key (Owner), Bound);
      if Bound /= ID.Bound then
         Spinlocks.exitCriticalSection (Lock);
         println ("SMMUv3: device domain is bound to another live driver");
         return;
      end if;

      ID.Map_Grant
        (Ledger, D, ID.Owner_Key (Owner), Physical / IO_Page_Tables.Page_Bytes,
         Pages, Writable, M, Status);
      if Status /= ID.Added then
         Spinlocks.exitCriticalSection (Lock);
         println ("SMMUv3: grant refused: " &
                  (case Status is
                     when ID.Not_Owner    => "domain bound to another owner",
                     when ID.Overlaps     => "frames already mapped or reserved",
                     when ID.Not_Reserved => "not reserved",
                     when ID.Capacity     => "CAPACITY mappings",
                     when ID.Added        => "added"));
         return;
      end if;

      Map_Pages (U, D, Physical, Pages, Writable, Mapped);
      if Mapped /= Pages then
         declare
            Released : Boolean;
         begin
            Retire_Run (M, Released);
            Spinlocks.exitCriticalSection (Lock);
            println ("SMMUv3: no frame for I/O page table; grant refused");
            if not Released then
               Domain := Unsigned_64 (D);
            end if;
            return;
         end;
      end if;

      Spinlocks.exitCriticalSection (Lock);
      Domain := Unsigned_64 (D);
      Result := DMA_Remapping.Mapped_In_Domain;
   end Map_Grant;

   procedure Unmap_Grant
     (Domain   : Unsigned_64;
      Physical : Unsigned_64;
      Pages    : Unsigned_64;
      Released : out Boolean)
   is
      M : Natural;
   begin
      Released := False;
      if Domain not in 1 .. ID.Maximum_Domains
        or else Pages not in 1 .. ID.Maximum_Run_Pages
        or else Physical / IO_Page_Tables.Page_Bytes >= ID.Frame_Limit
      then
         return;
      end if;

      Spinlocks.enterCriticalSection (Lock);
      M := ID.Find_Grant
        (Ledger, ID.Domain_Index (Domain),
         Physical / IO_Page_Tables.Page_Bytes, Pages);
      if M = 0 then
         Released := ID.Reusable (Ledger, Physical / IO_Page_Tables.Page_Bytes, Pages);
      elsif Ledger.Domains (ID.Domain_Index (Domain)).Epoch = Unsigned_64'Last then
         Released := False;
      else
         Retire_Run (M, Released);
      end if;
      Spinlocks.exitCriticalSection (Lock);
   end Unmap_Grant;

   procedure Release_Owner (Owner : Unsigned_64) is
   begin
      if Owner = 0 or else not Setup_Done then
         return;
      end if;
      Spinlocks.enterCriticalSection (Lock);
      ID.Release_Owner (Ledger, ID.Owner_Key (Owner));
      Spinlocks.exitCriticalSection (Lock);
   end Release_Owner;

   ---------------------------------------------------------------------------
   -- Faults & Event Queue draining
   ---------------------------------------------------------------------------
   function Is_Fault_IRQ (IntID : Unsigned_32) return Boolean is
   begin
      if not Setup_Done or else IntID < 32 or else IntID >= 1020 then
         return False;
      end if;
      for U in 1 .. Unit_Total loop
         if Units (U).State = Translating
           and then (Units (U).Event_GSIV = IntID or else Units (U).GError_GSIV = IntID)
         then
            return True;
         end if;
      end loop;
      return False;
   end Is_Fault_IRQ;

   function Canonical_Fault_Code
     (Evt_Code : Unsigned_64;
      Write    : Boolean) return Unsigned_64
   is
   begin
      case Evt_Code is
         when EVT_C_BAD_STREAMID | EVT_C_BAD_STE =>
            return Unsigned_64 (Pub.DMA_Fault_Reason'Pos (Pub.Context_Not_Present));
         when EVT_F_STE_FETCH | EVT_C_BAD_SUBSTREAM | EVT_F_CD_FETCH | EVT_C_BAD_CD =>
            return Unsigned_64 (Pub.DMA_Fault_Reason'Pos (Pub.Context_Invalid));
         when EVT_F_ADDR_SIZE =>
            return Unsigned_64 (Pub.DMA_Fault_Reason'Pos (Pub.Beyond_Address_Width));
         when EVT_F_PERMISSION =>
            return Unsigned_64 (Pub.DMA_Fault_Reason'Pos
              (if Write then Pub.Write_Not_Permitted else Pub.Read_Not_Permitted));
         when EVT_F_TRANSLATION | EVT_F_ACCESS | EVT_F_UUT | EVT_F_WALK_EABT =>
            return Unsigned_64 (Pub.DMA_Fault_Reason'Pos (Pub.Read_Not_Permitted));
         when others =>
            return 0;
      end case;
   end Canonical_Fault_Code;

   procedure Drain_Unit (U : Unit_Index) is
      Log2       : constant Natural := Units (U).EVENTQ_Log2;
      Idx_Mask   : constant Unsigned_32 := Queue_Idx_Mask (Log2);
      Pos_Mask   : constant Unsigned_32 := Queue_Pos_Mask (Log2);
      Prod       : Unsigned_32 := Read_32 (U, SMMU_EVENTQ_PROD);
      Cons       : Unsigned_32 := Read_32 (U, SMMU_EVENTQ_CONS);
      Ovfl       : constant Unsigned_32 := Prod and 16#8000_0000#;
      Gerr       : constant Unsigned_32 := Read_32 (U, SMMU_GERROR);
      GerrN      : constant Unsigned_32 := Read_32 (U, SMMU_GERRORN);
      Gerr_Diff  : constant Unsigned_32 := Gerr xor GerrN;
      Now_Window : constant Unsigned_64 := Time.msTicks / Milliseconds_Per_Second;
      Max_Events : constant Natural := Natural (Shift_Left (Unsigned_32'(1), Log2));
   begin
      if Gerr_Diff /= 0 then
         print ("SMMUv3: unit");
         print (Integer (U));
         print (" GERROR=");
         println (Gerr_Diff);
         if (Gerr_Diff and GERROR_EVENTQ_ABT) /= 0 then
            println ("SMMUv3: EventQ abort error");
         end if;
         Write_32 (U, SMMU_GERRORN, Gerr);
      end if;

      if (Prod and Pos_Mask) = (Cons and Pos_Mask) and then Ovfl = (Cons and 16#8000_0000#) then
         return;
      end if;

      for Step in 1 .. Max_Events loop
         exit when (Prod and Pos_Mask) = (Cons and Pos_Mask);
         declare
            Slot_Idx  : constant Unsigned_32 := Cons and Idx_Mask;
            Slot_Addr : constant System.Address :=
              Linear (Units (U).EVENTQ_Phys) + Storage_Offset (Slot_Idx) * EVENT_Bytes;
            type Event_Words is array (0 .. 3) of Unsigned_64;
            Evt : Event_Words with Import, Volatile, Address => Slot_Addr;
            DW0, DW1, DW2 : Unsigned_64;
            Evt_Code      : Unsigned_64;
            Stream_ID     : Unsigned_64;
            Write_Op      : Boolean;
            Fault_Addr    : Unsigned_64;
         begin
            Prepare_Read (Slot_Addr, EVENT_Bytes, Units (U).Coherent);
            DW0 := Evt (0);
            DW1 := Evt (1);
            DW2 := Evt (2);
            Evt_Code  := DW0 and 16#FF#;
            Stream_ID := Shift_Right (DW0, 32) and 16#FFFF_FFFF#;
            Write_Op  :=
              (Evt_Code in EVT_F_TRANSLATION | EVT_F_ADDR_SIZE | EVT_F_ACCESS | EVT_F_PERMISSION)
              and then ((DW1 and 16#4#) = 0);
            Fault_Addr :=
              (if Evt_Code in EVT_F_TRANSLATION | EVT_F_ADDR_SIZE | EVT_F_ACCESS | EVT_F_PERMISSION
               then DW2 and S1_Addr_Mask
               else 0);

            if Now_Window /= Fault_Window then
               if Suppressed > 0 then
                  print ("kernel: DMA faults not printed in the last window: ");
                  println (Suppressed);
               end if;
               Fault_Window := Now_Window;
               Faults_In_Window := 0;
               Suppressed := 0;
            end if;

            if Faults_In_Window < Fault_Reports_Per_Second then
               Faults_In_Window := Faults_In_Window + 1;
               Device_Memory_Diagnostics.Record_DMA_Fault
                 (Requester => Stream_ID and 16#FFFF#,
                  Address   => Fault_Addr,
                  Code      => Canonical_Fault_Code (Evt_Code, Write_Op),
                  Write     => Write_Op,
                  Unit      => Unsigned_64 (U));
               Process.Stuck_Calls.noteEvidence
                 ("SMMUv3 fault evt=" & Unsigned_64'Image (Evt_Code) &
                  " sid=" & Unsigned_64'Image (Stream_ID));
            else
               Suppressed := Suppressed + 1;
            end if;
         end;

         Cons := Next_Queue_Pos (Cons and Pos_Mask, Log2) or Ovfl;
         Prod := Read_32 (U, SMMU_EVENTQ_PROD);
      end loop;

      Write_32 (U, SMMU_EVENTQ_CONS, (Cons and Pos_Mask) or (Prod and 16#8000_0000#));
   end Drain_Unit;

   procedure Service_Faults is
   begin
      if not Setup_Done then
         return;
      end if;
      Spinlocks.enterCriticalSection (Fault_Lock);
      for U in 1 .. Unit_Total loop
         if Units (U).State = Translating then
            Drain_Unit (U);
         end if;
      end loop;
      Spinlocks.exitCriticalSection (Fault_Lock);
   end Service_Faults;

   ---------------------------------------------------------------------------
   -- Hot-Swap State Snapshot / Adoption
   ---------------------------------------------------------------------------
   type SMMU_Wire_State is record
      W_Units             : Unit_Array;
      W_Unit_Total        : Natural;
      W_Ledger            : ID.Ledger;
      W_CD_Pool_Phys      : Unsigned_64;
      W_Domain_Roots      : Domain_Root_Array;
      W_Domain_Programmed : Domain_Flag_Array;
      W_Domain_Stream_ID  : Domain_SID_Array;
      W_Setup_Done        : Boolean;
      W_Any_Translating   : Boolean;
   end record;

   function Hot_Swap_State_Bytes return Unsigned_64 is
     (Unsigned_64 (SMMU_Wire_State'Size / System.Storage_Unit));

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
         Wire : SMMU_Wire_State with Import, Address => Dest;
      begin
         Wire.W_Units             := Units;
         Wire.W_Unit_Total        := Unit_Total;
         Wire.W_Ledger            := Ledger;
         Wire.W_CD_Pool_Phys      := CD_Pool_Phys;
         Wire.W_Domain_Roots      := Domain_Roots;
         Wire.W_Domain_Programmed := Domain_Programmed;
         Wire.W_Domain_Stream_ID  := Domain_Stream_ID;
         Wire.W_Setup_Done        := Setup_Done;
         Wire.W_Any_Translating   := Any_Translating;
      end;
      Written := Need;
   end Export_Hot_Swap_State;

   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean)
   is
      function mapIOFrame is new Mem_mgr.mapIOFrame (BuddyAllocator.allocFrame);
      Pages : constant Unsigned_64 := ACPI_IORT.SMMU_MMIO_Bytes / IO_Page_Tables.Page_Bytes;
   begin
      OK := False;
      if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
         return;
      end if;
      Spinlocks.Initialize (Lock, Lock_Name'Access);
      Spinlocks.Initialize (Fault_Lock, Fault_Lock_Name'Access);
      declare
         Wire : SMMU_Wire_State with Import, Address => Src;
      begin
         Units             := Wire.W_Units;
         Unit_Total        := Wire.W_Unit_Total;
         Ledger            := Wire.W_Ledger;
         CD_Pool_Phys      := Wire.W_CD_Pool_Phys;
         Domain_Roots      := Wire.W_Domain_Roots;
         Domain_Programmed := Wire.W_Domain_Programmed;
         Domain_Stream_ID  := Wire.W_Domain_Stream_ID;
         Setup_Done        := Wire.W_Setup_Done;
         Any_Translating   := Wire.W_Any_Translating;
      end;

      --  Map live SMMUv3 MMIO windows into Kernel B's kernelP4 WITHOUT
      --  resetting hardware, and re-arm GICv3 fault GSIVs.
      for U in 1 .. Unit_Total loop
         if Units (U).Physical /= 0 then
            for P in 0 .. Pages - 1 loop
               if not mapIOFrame
                 (Virtmem.PhysAddress (Units (U).Physical + P * IO_Page_Tables.Page_Bytes),
                  Virtmem.PG_IO)
               then
                  return;
               end if;
            end loop;
            Units (U).Registers := Virtmem.P2V (Virtmem.PhysAddress (Units (U).Physical));
            if Units (U).State = Translating then
               if Units (U).Event_GSIV >= 32 and then Units (U).Event_GSIV < 1020 then
                  GICv3.Enable_IRQ (Units (U).Event_GSIV, Target_CPU => 0, Level_Triggered => False);
               end if;
               if Units (U).GError_GSIV >= 32 and then Units (U).GError_GSIV < 1020
                 and then Units (U).GError_GSIV /= Units (U).Event_GSIV
               then
                  GICv3.Enable_IRQ (Units (U).GError_GSIV, Target_CPU => 0, Level_Triggered => False);
               end if;
            end if;
         end if;
      end loop;

      OK := True;
   end Adopt_Hot_Swap_State;

end SMMUv3;
