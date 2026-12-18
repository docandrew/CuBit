------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK GMC 10.3.6 4-level 48-bit GPUVM page table codec, VMID 0 GART
--  layout, and isolated VMID 1..15 per-session allocator with LRU eviction
--  and TLB flush generation tracking (Phase 3 / RADEON-001.6).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Radeon_GPU_GPUVM with SPARK_Mode, Pure is
   ---------------------------------------------------------------------------
   --  GC 10.3.6 / GFXHUB 2.1 (GC base[0] = 0x1260) & MMHUB 2.4.1 (base[1] = 0x1A000)
   ---------------------------------------------------------------------------
   GC_Reg_VM_L2_Fault_Status          : constant Unsigned_32 := 16#15C8#;
   GC_Reg_VM_L2_Fault_Addr_Lo         : constant Unsigned_32 := 16#15C9#;
   GC_Reg_VM_L2_Fault_Addr_Hi         : constant Unsigned_32 := 16#15CA#;
   GC_Reg_VM_Context0_Cntl            : constant Unsigned_32 := 16#15FC#; -- + VMID
   GC_Reg_VM_Context1_Cntl            : constant Unsigned_32 := 16#15FD#;
   GC_Reg_VM_Invalidate_Eng0_Req      : constant Unsigned_32 := 16#161F#;
   GC_Reg_VM_Invalidate_Eng0_Ack      : constant Unsigned_32 := 16#1631#;
   GC_Reg_VM_Invalidate_Eng17_Req     : constant Unsigned_32 := 16#1630#;
   GC_Reg_VM_Invalidate_Eng17_Ack     : constant Unsigned_32 := 16#161E#;
   GC_Reg_VM_Context0_PT_Base_Lo      : constant Unsigned_32 := 16#1667#; -- + 2*VMID
   GC_Reg_VM_Context0_PT_Base_Hi      : constant Unsigned_32 := 16#1668#;
   GC_Reg_VM_Context0_PT_Start_Lo     : constant Unsigned_32 := 16#1687#; -- + 2*VMID
   GC_Reg_VM_Context0_PT_Start_Hi     : constant Unsigned_32 := 16#1688#;
   GC_Reg_VM_Context0_PT_End_Lo       : constant Unsigned_32 := 16#16A7#; -- + 2*VMID
   GC_Reg_VM_Context0_PT_End_Hi       : constant Unsigned_32 := 16#16A8#;

   --  MMHUB 2.4.1 registers (relative to MMHUB base[1] = 0x1A000 on Chungus):
   MMHUB_Reg_VM_L2_CNTL               : constant Unsigned_32 := 16#0700#;
   MMHUB_Reg_VM_L2_CNTL2              : constant Unsigned_32 := 16#0701#;
   MMHUB_Reg_VM_L2_CNTL3              : constant Unsigned_32 := 16#0702#;
   MMHUB_Reg_VM_L2_FAULT_CNTL         : constant Unsigned_32 := 16#0708#;
   MMHUB_Reg_VM_L2_FAULT_STATUS       : constant Unsigned_32 := 16#070C#;
   MMHUB_Reg_VM_L2_FAULT_DEF_LO       : constant Unsigned_32 := 16#070F#;
   MMHUB_Reg_VM_L2_FAULT_DEF_HI       : constant Unsigned_32 := 16#0710#;
   MMHUB_Reg_VM_L2_ID_APER_LO_LO      : constant Unsigned_32 := 16#0712#;
   MMHUB_Reg_VM_L2_ID_APER_LO_HI      : constant Unsigned_32 := 16#0713#;
   MMHUB_Reg_VM_L2_ID_APER_HI_LO      : constant Unsigned_32 := 16#0714#;
   MMHUB_Reg_VM_L2_ID_APER_HI_HI      : constant Unsigned_32 := 16#0715#;
   MMHUB_Reg_VM_L2_ID_PHYS_LO         : constant Unsigned_32 := 16#0716#;
   MMHUB_Reg_VM_L2_ID_PHYS_HI         : constant Unsigned_32 := 16#0717#;
   MMHUB_Reg_VM_L2_CNTL4              : constant Unsigned_32 := 16#0718#;
   MMHUB_Reg_VM_L2_CNTL5              : constant Unsigned_32 := 16#0720#;
   MMHUB_Reg_VM_Context0_Cntl         : constant Unsigned_32 := 16#0740#; -- + VMID
   MMHUB_Reg_MC_VM_SYS_DEF_LSB        : constant Unsigned_32 := 16#08D8#;
   MMHUB_Reg_MC_VM_SYS_DEF_MSB        : constant Unsigned_32 := 16#08D9#;
   MMHUB_Reg_MC_VM_FB_BASE            : constant Unsigned_32 := 16#08EC#;
   MMHUB_Reg_MC_VM_FB_TOP             : constant Unsigned_32 := 16#08ED#;
   MMHUB_Reg_MC_VM_AGP_TOP            : constant Unsigned_32 := 16#08EE#;
   MMHUB_Reg_MC_VM_AGP_BOT            : constant Unsigned_32 := 16#08EF#;
   MMHUB_Reg_MC_VM_AGP_BASE           : constant Unsigned_32 := 16#08F0#;
   MMHUB_Reg_MC_VM_SYS_APER_LOW       : constant Unsigned_32 := 16#08F1#;
   MMHUB_Reg_MC_VM_SYS_APER_HIGH      : constant Unsigned_32 := 16#08F2#;
   MMHUB_Reg_MC_VM_MX_L1_TLB_CNTL     : constant Unsigned_32 := 16#08F3#;
   MMHUB_Reg_VM_Context0_PT_Base_Lo   : constant Unsigned_32 := 16#0940#; -- + 8*VMID
   MMHUB_Reg_VM_Context0_PT_Base_Hi   : constant Unsigned_32 := 16#0941#;
   MMHUB_Reg_VM_Context0_PT_Start_Lo  : constant Unsigned_32 := 16#0942#;
   MMHUB_Reg_VM_Context0_PT_Start_Hi  : constant Unsigned_32 := 16#0943#;
   MMHUB_Reg_VM_Context0_PT_End_Lo    : constant Unsigned_32 := 16#0944#;
   MMHUB_Reg_VM_Context0_PT_End_Hi    : constant Unsigned_32 := 16#0945#;
   MMHUB_Reg_VM_Invalidate_Eng0_Req   : constant Unsigned_32 := 16#0A01#;
   MMHUB_Reg_VM_Invalidate_Eng0_Ack   : constant Unsigned_32 := 16#0A02#;
   MMHUB_Reg_VM_Invalidate_Range_Lo   : constant Unsigned_32 := 16#0A03#;
   MMHUB_Reg_VM_Invalidate_Range_Hi   : constant Unsigned_32 := 16#0A04#;

   --  DCN 3.1.5 MMHUBBUB / HUBP VMID 0 & 15 GART registers (DMU base[2] = 0x34C0):
   DCN_Reg_VM_FB_BASE                 : constant Unsigned_32 := 16#0475#;
   DCN_Reg_VM_FB_TOP                  : constant Unsigned_32 := 16#0476#;
   DCN_Reg_VM_FB_OFFSET               : constant Unsigned_32 := 16#0477#;
   DCN_Reg_VM_AGP_BOT                 : constant Unsigned_32 := 16#0478#;
   DCN_Reg_VM_AGP_TOP                 : constant Unsigned_32 := 16#0479#;
   DCN_Reg_VM_AGP_BASE                : constant Unsigned_32 := 16#047A#;
   DCN_Reg_VM_Context0_Cntl           : constant Unsigned_32 := 16#0559#;
   DCN_Reg_VM_Context0_PT_Base_Hi     : constant Unsigned_32 := 16#055A#;
   DCN_Reg_VM_Context0_PT_Base_Lo     : constant Unsigned_32 := 16#055B#;
   DCN_Reg_VM_Context0_PT_Start_Hi    : constant Unsigned_32 := 16#055C#;
   DCN_Reg_VM_Context0_PT_Start_Lo    : constant Unsigned_32 := 16#055D#;
   DCN_Reg_VM_Context0_PT_End_Hi      : constant Unsigned_32 := 16#055E#;
   DCN_Reg_VM_Context0_PT_End_Lo      : constant Unsigned_32 := 16#055F#;
   DCN_Reg_VM_Context15_Cntl          : constant Unsigned_32 := 16#05C2#;
   DCN_Reg_VM_Context15_PT_Base_Hi    : constant Unsigned_32 := 16#05C3#;
   DCN_Reg_VM_Context15_PT_Base_Lo    : constant Unsigned_32 := 16#05C4#;
   DCN_Reg_VM_Context15_PT_Start_Hi   : constant Unsigned_32 := 16#05C5#;
   DCN_Reg_VM_Context15_PT_Start_Lo   : constant Unsigned_32 := 16#05C6#;
   DCN_Reg_VM_Context15_PT_End_Hi     : constant Unsigned_32 := 16#05C7#;
   DCN_Reg_VM_Context15_PT_End_Lo     : constant Unsigned_32 := 16#05C8#;
   --  Per-HUBP control, VMID & L1 TLB registers (stride Regs.HUBP_Stride = 0xDC):
   HUBP0_DCHUBP_REQ_SIZE_CONFIG       : constant Unsigned_32 := 16#05F1#;
   HUBP0_DCHUBP_CNTL                  : constant Unsigned_32 := 16#05F3#;
   HUBP0_DCHUBP_VMPG_CONFIG           : constant Unsigned_32 := 16#05F5#;
   HUBPREQ0_VMID_SETTINGS_0           : constant Unsigned_32 := 16#0609#;
   HUBPREQ0_DCN_VM_SYS_APER_LOW       : constant Unsigned_32 := 16#0635#;
   HUBPREQ0_DCN_VM_SYS_APER_HIGH      : constant Unsigned_32 := 16#0636#;
   HUBPREQ0_DCN_VM_MX_L1_TLB_CNTL     : constant Unsigned_32 := 16#0643#;

   --  GCVM/MMVM_CONTEXT1_CNTL protection-fault default bits (gc_10_3_0_sh_mask.h):
   --  bits 10, 12, 14, 16, 18, 20, 22 = RANGE/DUMMY/PDE0/VALID/READ/WRITE/EXECUTE
   --  _PROTECTION_FAULT_ENABLE_DEFAULT. Setting these redirects VMID 1..15 faults
   --  to the default page instead of stalling the GPU (gfxhub_v2_1_setup_vmid_config).
   VM_Context_Fault_Default_Mask : constant Unsigned_32 := 16#0055_5400#;

   --  Encode GCVM/MMVM_CONTEXTx_CNTL: ENABLE=1 (bit 0), PAGE_TABLE_DEPTH in [2:1]
   --  (0 = 1-level flat GART, 3 = 4-level 48-bit GPUVM), RETRY_PERMISSION_OR_INVALID_PAGE_FAULT=0,
   --  and protection-fault default redirection for user contexts (Depth > 0).
   function Encode_VM_Context_Cntl (Depth : Natural; Enable : Boolean := True) return Unsigned_32 is
     (if not Enable then 0
      else Unsigned_32'(1)
           or Shift_Left (Unsigned_32 (Depth mod 4), 1)
           or (if Depth > 0 then VM_Context_Fault_Default_Mask else 0))
     with Pre => Depth <= 3;

   --  VMID 0 flat GART layout & PTE encoder (RADEON-001.11 zero-copy scanout):
   --  32,768 x 4 KiB pages = 128 MiB flat GART aperture placed immediately above VRAM
   --  (holds 3 x 32 MiB 4K triple-buffered coherent WB DDR5 scanout slots).
   GART_Aperture_Pages : constant := 32_768;
   GART_Aperture_Bytes : constant Unsigned_64 := Unsigned_64 (GART_Aperture_Pages) * 4_096;
   subtype GART_Page_Index is Natural range 0 .. GART_Aperture_Pages - 1;

   function GART_GPU_VA (GART_Base : Unsigned_64; Page : GART_Page_Index) return Unsigned_64 is
     (GART_Base + Unsigned_64 (Page) * 4_096)
     with Pre => GART_Base <= Unsigned_64'Last - GART_Aperture_Bytes
                 and then GART_Base mod 4_096 = 0;

   subtype PTE_Fragment_Log2 is Natural range 0 .. 31;
   PTE_Fragment_Shift  : constant := 7;
   PTE_Fragment_Mask   : constant Unsigned_64 := 16#0000_0000_0000_0F80#;

   --  Return the largest GFX10.3 GPUVM PTE fragment size (log2 pages) valid for
   --  a contiguous run starting at (VA, PA) with Contig_Pages remaining:
   --    9 = 2 MiB (512 pages), 6 = 256 KiB (64 pages, L2 BigK), 4 = 64 KiB (16 pages), 0 = 4 KiB.
   function Max_Fragment_Log2
     (VA           : Unsigned_64;
      PA           : Unsigned_64;
      Contig_Pages : Unsigned_64) return PTE_Fragment_Log2;

   function Encode_GART_PTE
     (Sysmem_Phys : Unsigned_64;
      Writeable   : Boolean := True;
      Snooped     : Boolean := True;
      Fragment    : PTE_Fragment_Log2 := 0) return Unsigned_64
     with Pre  => (Sysmem_Phys and not 16#0000_FFFF_FFFF_F000#) = 0,
          Post => (Encode_GART_PTE'Result and 16#0000_FFFF_FFFF_F000#) = Sysmem_Phys
                  and then (Encode_GART_PTE'Result and 16#0000_0000_0000_0003#) = 3;

   --  Encode GCVM/MMVM_INVALIDATE_ENG0_REQ for a VMID mask (bits 15:0),
   --  flushing L2 PTEs + PDE0..2 + L1 PTEs (bits 23:19 = 0x1F, FLUSH_TYPE = 0 legacy).
   function Encode_VM_Invalidate_Req (VMID_Mask : Unsigned_16) return Unsigned_32 is
     (Unsigned_32 (VMID_Mask) or 16#00F8_0000#);

   --  4 MiB VRAM page-table page pool (1024 x 4 KiB pages for PDB2/PDB1/PDB0/PTB).
   PT_Pool_Pages : constant := 1_024;
   subtype PT_Page_Index is Natural range 0 .. PT_Pool_Pages - 1;
   type PT_Used_Map is array (PT_Page_Index) of Boolean;

   type PT_Pool is record
      Used       : PT_Used_Map := [others => False];
      Used_Count : Natural range 0 .. PT_Pool_Pages := 0;
   end record;

   procedure Alloc_PT_Page
     (Pool  : in out PT_Pool;
      OK    : out Boolean;
      Index : out PT_Page_Index)
     with Post => (if OK then Pool.Used (Index) and then Pool.Used_Count <= PT_Pool_Pages);

   procedure Free_PT_Page
     (Pool  : in out PT_Pool;
      Index : PT_Page_Index)
     with Post => not Pool.Used (Index);

   ---------------------------------------------------------------------------
   --  GMC 10.3.6 64-bit PTE / PDE bit definitions (amdgpu_vm.h)
   ---------------------------------------------------------------------------
   PTE_Valid_Bit       : constant Unsigned_64 := 16#0000_0000_0000_0001#;
   PTE_System_Bit      : constant Unsigned_64 := 16#0000_0000_0000_0002#;
   PTE_Snooped_Bit     : constant Unsigned_64 := 16#0000_0000_0000_0004#;
   PTE_TMZ_Bit         : constant Unsigned_64 := 16#0000_0000_0000_0008#;
   PTE_Executable_Bit  : constant Unsigned_64 := 16#0000_0000_0000_0010#;
   PTE_Readable_Bit    : constant Unsigned_64 := 16#0000_0000_0000_0020#;
   PTE_Writeable_Bit   : constant Unsigned_64 := 16#0000_0000_0000_0040#;
   PTE_PRT_Bit         : constant Unsigned_64 := 16#0008_0000_0000_0000#;
   PTE_PDE_PTE_Bit     : constant Unsigned_64 := 16#0040_0000_0000_0000#; -- 2 MiB leaf

   --  MTYPE bits [59:57] on GFX10 / GMC 10.3.6:
   --    0 = NC (normal coherent/cached), 1 = RW, 2 = CC (coherent cached), 3 = UC
   type Memory_Type is (MTYPE_NC, MTYPE_RW, MTYPE_CC, MTYPE_UC);

   MTYPE_Shift : constant := 57;
   MTYPE_Mask  : constant Unsigned_64 := 16#0E00_0000_0000_0000#;

   --  48-bit physical/MC page address mask: bits [47:12].
   Page_Addr_Mask : constant Unsigned_64 := 16#0000_FFFF_FFFF_F000#;
   VA_48_Mask     : constant Unsigned_64 := 16#0000_FFFF_FFFF_FFFF#;
   VA_48_Mod      : constant Unsigned_64 := 16#0001_0000_0000_0000#;
   Page_Bytes     : constant Unsigned_64 := 4_096;
   Big_Page_Bytes : constant Unsigned_64 := 2 * 1_024 * 1_024;

   subtype Level_Index is Unsigned_64 range 0 .. 511;
   subtype Page_Offset is Unsigned_64 range 0 .. 4_095;

   type VA_Indices is record
      PDB2   : Level_Index := 0; -- bits [47:39]
      PDB1   : Level_Index := 0; -- bits [38:30]
      PDB0   : Level_Index := 0; -- bits [29:21]
      PTB    : Level_Index := 0; -- bits [20:12]
      Offset : Page_Offset := 0; -- bits [11:0]
   end record;

   function Split_VA (VA : Unsigned_64) return VA_Indices
     with Post => Compose_VA (Split_VA'Result) = (VA and VA_48_Mask);

   function Compose_VA (Idx : VA_Indices) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (Idx.PDB2), 39)
      or Shift_Left (Unsigned_64 (Idx.PDB1), 30)
      or Shift_Left (Unsigned_64 (Idx.PDB0), 21)
      or Shift_Left (Unsigned_64 (Idx.PTB), 12)
      or Unsigned_64 (Idx.Offset));

   function Encode_MTYPE (M : Memory_Type) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (Memory_Type'Pos (M)), MTYPE_Shift));

   function Decode_Phys_Addr (Entry_Word : Unsigned_64) return Unsigned_64 is
     (Entry_Word and Page_Addr_Mask);

   --  Encode a 4 KiB or 2 MiB leaf PTE pointing to snoopable system RAM.
   function Encode_Sysmem_PTE
     (Phys_Addr  : Unsigned_64;
      Readable   : Boolean;
      Writeable  : Boolean;
      Executable : Boolean := False;
      Snooped    : Boolean := True;
      MTYPE      : Memory_Type := MTYPE_NC;
      Huge_2MiB  : Boolean := False;
      Fragment   : PTE_Fragment_Log2 := 0) return Unsigned_64
     with Pre  => (Phys_Addr and not Page_Addr_Mask) = 0
                  and then (if Huge_2MiB then Phys_Addr mod Big_Page_Bytes = 0),
          Post => Decode_Phys_Addr (Encode_Sysmem_PTE'Result) = Phys_Addr
                  and then (Encode_Sysmem_PTE'Result and PTE_Valid_Bit) /= 0
                  and then (Encode_Sysmem_PTE'Result and PTE_System_Bit) /= 0;

   --  Encode a 4 KiB or 2 MiB leaf PTE pointing to GPU VRAM (System=0).
   function Encode_VRAM_PTE
     (VRAM_PA    : Unsigned_64;
      Readable   : Boolean;
      Writeable  : Boolean;
      Executable : Boolean := False;
      MTYPE      : Memory_Type := MTYPE_NC;
      Huge_2MiB  : Boolean := False;
      Fragment   : PTE_Fragment_Log2 := 0) return Unsigned_64
     with Pre  => (VRAM_PA and not Page_Addr_Mask) = 0
                  and then (if Huge_2MiB then VRAM_PA mod Big_Page_Bytes = 0),
          Post => Decode_Phys_Addr (Encode_VRAM_PTE'Result) = VRAM_PA
                  and then (Encode_VRAM_PTE'Result and PTE_Valid_Bit) /= 0
                  and then (Encode_VRAM_PTE'Result and PTE_System_Bit) = 0;

   --  Encode an intermediate page directory entry (PDB2 / PDB1 / PDB0).
   function Encode_PDE
     (Next_Table_Addr : Unsigned_64;
      In_Sysmem       : Boolean := True) return Unsigned_64
     with Pre  => (Next_Table_Addr and not Page_Addr_Mask) = 0,
          Post => Decode_Phys_Addr (Encode_PDE'Result) = Next_Table_Addr
                  and then (Encode_PDE'Result and PTE_Valid_Bit) /= 0
                  and then (Encode_PDE'Result and PTE_PDE_PTE_Bit) = 0;

   ---------------------------------------------------------------------------
   --  VMID 1..15 per-session allocator (VMID 0 reserved for driver GART)
   ---------------------------------------------------------------------------
   subtype User_VMID is Natural range 1 .. 15;
   subtype Session_ID is Unsigned_64;
   No_Session : constant Session_ID := 0;

   type VMID_Slot is record
      Assigned    : Boolean     := False;
      Session     : Session_ID  := No_Session;
      PT_Root_PA  : Unsigned_64 := 0;
      Last_Use    : Unsigned_64 := 0;
      Active_Jobs : Natural     := 0;
      Flush_Gen   : Unsigned_64 := 0;
   end record;

   type VMID_Slot_Array is array (User_VMID) of VMID_Slot;

   type VMID_Allocator is record
      Slots           : VMID_Slot_Array := [others => <>];
      Clock_Tick      : Unsigned_64     := 0;
      Global_Flush    : Unsigned_64     := 0;
      Evictions       : Unsigned_64     := 0;
      Reuses          : Unsigned_64     := 0;
   end record;

   --  Invariant: no two assigned hardware VMIDs ever hold the same Session_ID.
   function No_Duplicate_Sessions (A : VMID_Allocator) return Boolean is
     (for all I in User_VMID =>
        (if A.Slots (I).Assigned then
           A.Slots (I).Session /= No_Session
           and then (for all J in User_VMID =>
                       (if J /= I and then A.Slots (J).Assigned
                        then A.Slots (J).Session /= A.Slots (I).Session))));

   type Acquire_Outcome is (Bound_Existing, Allocated_Fresh, Evicted_LRU, All_Busy);

   type Acquire_Result is record
      Outcome    : Acquire_Outcome := All_Busy;
      VMID       : User_VMID       := 1;
      Needs_Flush : Boolean        := False;
      Evicted_ID : Session_ID      := No_Session;
   end record;

   --  Acquire a hardware VMID (1..15) for Session with root page table PT_Root_PA.
   --  Never evicts a VMID with Active_Jobs > 0; preserves No_Duplicate_Sessions.
   procedure Acquire_VMID
     (A          : in out VMID_Allocator;
      Session    : Session_ID;
      PT_Root_PA : Unsigned_64;
      Result     : out Acquire_Result)
     with Pre  => Session /= No_Session
                  and then (PT_Root_PA and not Page_Addr_Mask) = 0
                  and then No_Duplicate_Sessions (A),
          Post => No_Duplicate_Sessions (A)
                  and then (if Result.Outcome /= All_Busy then
                              A.Slots (Result.VMID).Assigned
                              and then A.Slots (Result.VMID).Session = Session
                              and then A.Slots (Result.VMID).Active_Jobs >= 1);

   --  Complete one in-flight job on VMID (decrements Active_Jobs).
   procedure Complete_Job
     (A    : in out VMID_Allocator;
      VMID : User_VMID)
     with Pre  => No_Duplicate_Sessions (A),
          Post => No_Duplicate_Sessions (A);

   --  Release Session (e.g. client process exit): frees its VMID if idle and
   --  bumps Global_Flush so the next owner performs a full TLB invalidation.
   procedure Release_Session
     (A       : in out VMID_Allocator;
      Session : Session_ID)
     with Pre  => Session /= No_Session and then No_Duplicate_Sessions (A),
          Post => No_Duplicate_Sessions (A);

   --  Build the 16-bit VMID bitmask for GCVM_INVALIDATE_ENG17_REQ.
   function Invalidate_VMID_Mask (VMID : User_VMID) return Unsigned_32 is
     (Shift_Left (Unsigned_32'(1), VMID));
end Radeon_GPU_GPUVM;
