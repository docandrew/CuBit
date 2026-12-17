------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  AArch64 VMSAv8-64 4 KiB granule bootstrap page tables (TTBR0 identity +
--  TTBR1 linear physical map at 0xFFFF_8000_0000_0000 and higher-half kernel
--  at 0xFFFF_FFFF_8000_0000), trampoline parameter population, and I-cache
--  maintenance.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;

package body Boot_Arch is

   procedure Flush_ICache_Range (Base : Unsigned_64; Len : Unsigned_64)
     with Import, Convention => C, External_Name => "flush_icache_range";

   procedure Write_U64_Raw (Addr : System.Address; Value : Unsigned_64) is
      Slot : Unsigned_64 with Import, Address => Addr;
   begin
      Slot := Value;
   end Write_U64_Raw;

   --  VMSAv8-64 4 KiB granule constants:
   --    MAIR_EL1: Attr0 = 0x00 (Device-nGnRnE), Attr1 = 0xFF (Normal WB-WA)
   --    TCR_EL1:  T0SZ=16 (48-bit), T1SZ=16 (48-bit), TG0=4KiB (00),
   --              TG1=4KiB (10), SH0/1=Inner (11), IRGN/ORGN=WB-WA (01).
   --              IPS[34:32] is populated from ID_AA64MMFR0_EL1 in handoff.S.
   MAIR_Value     : constant Unsigned_64 := 16#0000_0000_0000_FF00#;
   TCR_Base_Value : constant Unsigned_64 := 16#0000_0000_B510_3510#;

   --  Table descriptor: Valid (bit 0) | Table (bit 1)
   Table_Bits : constant Unsigned_64 := 16#3#;

   --  1 GiB block descriptors:
   --    Device-nGnRnE: AttrIndx=0, AP=00 (EL1 RW), SH=00, AF=1, PXN=1, UXN=1, Valid=1
   Block_Device_Bits : constant Unsigned_64 := 16#0060_0000_0000_0401#;
   --    Normal WB-WA Exec (EL1): AttrIndx=1, AP=00, SH=11 (IS), AF=1, PXN=0, UXN=1, Valid=1
   Block_Normal_Exec_Bits : constant Unsigned_64 := 16#0040_0000_0000_0705#;
   --    Normal WB-WA NoExec:     AttrIndx=1, AP=00, SH=11 (IS), AF=1, PXN=1, UXN=1, Valid=1
   Block_Normal_NoExec_Bits : constant Unsigned_64 := 16#0060_0000_0000_0705#;

   GiB : constant Unsigned_64 := 16#4000_0000#;

   --  Build 5-page 4 KiB granule 48-bit VA translation hierarchy at PT_Phys:
   --    Page 0: TTBR0_L0        [0]   -> TTBR0_L1
   --    Page 1: TTBR0_L1        [0]   -> 0x0000_0000..0x3FFF_FFFF Device-nGnRnE
   --                            [1..4]-> 0x4000_0000..0x1_3FFF_FFFF Normal WB-WA (exec for tramp)
   --    Page 2: TTBR1_L0        [256] -> TTBR1_L1_Linear (0xFFFF_8000_0000_0000)
   --                            [511] -> TTBR1_L1_Kernel (0xFFFF_FF80_0000_0000+)
   --    Page 3: TTBR1_L1_Linear [0]   -> 0x0000_0000..0x3FFF_FFFF Device-nGnRnE
   --                            [1..4]-> 0x4000_0000..0x1_3FFF_FFFF Normal WB-WA (PXN=1, UXN=1)
   --    Page 4: TTBR1_L1_Kernel [510] -> 0x4000_0000..0x7FFF_FFFF Normal WB-WA (PXN=0, UXN=1)
   procedure Build_Bootstrap_Page_Tables (PT_Phys : Unsigned_64) is
      TTBR0_L0_Phys : constant Unsigned_64 := PT_Phys;
      TTBR0_L1_Phys : constant Unsigned_64 := PT_Phys + 4096;
      TTBR1_L0_Phys : constant Unsigned_64 := PT_Phys + 2 * 4096;
      TTBR1_L1_Lin  : constant Unsigned_64 := PT_Phys + 3 * 4096;
      TTBR1_L1_Kern : constant Unsigned_64 := PT_Phys + 4 * 4096;

      P0 : constant System.Address := To_Address (Integer_Address (TTBR0_L0_Phys));
      P1 : constant System.Address := To_Address (Integer_Address (TTBR0_L1_Phys));
      P2 : constant System.Address := To_Address (Integer_Address (TTBR1_L0_Phys));
      P3 : constant System.Address := To_Address (Integer_Address (TTBR1_L1_Lin));
      P4 : constant System.Address := To_Address (Integer_Address (TTBR1_L1_Kern));
   begin
      for I in 0 .. 511 loop
         declare
            Off : constant Storage_Offset := Storage_Offset (I * 8);
         begin
            Write_U64_Raw (P0 + Off, 0);
            Write_U64_Raw (P1 + Off, 0);
            Write_U64_Raw (P2 + Off, 0);
            Write_U64_Raw (P3 + Off, 0);
            Write_U64_Raw (P4 + Off, 0);
         end;
      end loop;

      --  TTBR0_EL1: identity map [0x0000_0000..0x3FFF_FFFF] Device,
      --  [0x4000_0000..0x1_3FFF_FFFF] Normal WB-WA executable
      Write_U64_Raw (P0 + Storage_Offset (0 * 8), TTBR0_L1_Phys or Table_Bits);
      Write_U64_Raw (P1 + Storage_Offset (0 * 8), 0 or Block_Device_Bits);
      for G in 1 .. 4 loop
         Write_U64_Raw
           (P1 + Storage_Offset (G * 8),
            (Unsigned_64 (G) * GiB) or Block_Normal_Exec_Bits);
      end loop;

      --  TTBR1_EL1: LINEAR_BASE (0xFFFF_8000_0000_0000) -> L0[256]
      Write_U64_Raw (P2 + Storage_Offset (256 * 8), TTBR1_L1_Lin or Table_Bits);
      Write_U64_Raw (P3 + Storage_Offset (0 * 8), 0 or Block_Device_Bits);
      for G in 1 .. 4 loop
         Write_U64_Raw
           (P3 + Storage_Offset (G * 8),
            (Unsigned_64 (G) * GiB) or Block_Normal_NoExec_Bits);
      end loop;

      --  TTBR1_EL1: KERNEL_BASE (0xFFFF_FFFF_8000_0000) -> L0[511] -> L1[510] -> 0x4000_0000
      Write_U64_Raw (P2 + Storage_Offset (511 * 8), TTBR1_L1_Kern or Table_Bits);
      Write_U64_Raw (P4 + Storage_Offset (510 * 8), GiB or Block_Normal_Exec_Bits);
   end Build_Bootstrap_Page_Tables;

   procedure Prepare_Trampoline
     (Tramp_Code      : Unsigned_64;
      Tramp_Code_Size : Unsigned_64;
      Tramp_Data      : Unsigned_64;
      Entry_Virt      : Unsigned_64;
      Boot_Magic      : Unsigned_64;
      Boot_Info_Phys  : Unsigned_64;
      PT_Phys         : Unsigned_64;
      Plan            : ELF_Loader.Load_Plan;
      Kernel_Addr     : Unsigned_64)
   is
      PBase : constant System.Address := To_Address (Integer_Address (Tramp_Data));
   begin
      --  AArch64 Tramp_Data layout (matches boot/src/arch/aarch64/handoff.S):
      --    +0x000 : Entry_Virt
      --    +0x008 : Boot_Magic
      --    +0x010 : Boot_Info_Phys
      --    +0x018 : Boot_Info_Bytes
      --    +0x020 : TTBR0_Phys
      --    +0x028 : TTBR1_Phys
      --    +0x030 : PT_Bytes
      --    +0x038 : MAIR_EL1
      --    +0x040 : TCR_EL1 (base; IPS inserted dynamically in handoff.S)
      --    +0x048 : Segment_Count
      --    +0x050 : Segments[8] (Src_Phys, Dst_Phys, File_Size, Mem_Size)
      Write_U64_Raw (PBase + 16#000#, Entry_Virt);
      Write_U64_Raw (PBase + 16#008#, Boot_Magic);
      Write_U64_Raw (PBase + 16#010#, Boot_Info_Phys);
      Write_U64_Raw (PBase + 16#018#, Unsigned_64 (CuBit_Boot_Info.Raw_Block_Pages) * 4096);
      Write_U64_Raw (PBase + 16#020#, PT_Phys);
      Write_U64_Raw (PBase + 16#028#, PT_Phys + 2 * 4096);
      Write_U64_Raw (PBase + 16#030#, Bootstrap_Page_Table_Pages * 4096);
      Write_U64_Raw (PBase + 16#038#, MAIR_Value);
      Write_U64_Raw (PBase + 16#040#, TCR_Base_Value);
      Write_U64_Raw (PBase + 16#048#, Unsigned_64 (Plan.Count));
      for S in 1 .. Plan.Count loop
         declare
            Slot : constant System.Address := PBase + Storage_Offset (16#050# + (S - 1) * 32);
            Seg  : ELF_Loader.Segment_Plan renames Plan.Segments (S);
         begin
            Write_U64_Raw (Slot + 0, Kernel_Addr + Seg.File_Offset);
            Write_U64_Raw (Slot + 8, Seg.Phys_Addr);
            Write_U64_Raw (Slot + 16, Seg.File_Size);
            Write_U64_Raw (Slot + 24, Seg.Mem_Size);
         end;
      end loop;

      --  Ensure copied trampoline instructions are coherent with I-cache & PoC.
      Flush_ICache_Range (Tramp_Code, Tramp_Code_Size);
   end Prepare_Trampoline;

   procedure Prepare_PreBoot_IOMMU
     (RSDP     : CuBit_Boot_Info.RSDP_Info;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      State    : out PreBoot_IOMMU_State)
   is
      pragma Unreferenced (RSDP, Min_Addr, Max_Addr);
   begin
      --  Intel VT-d DMAR hardware engagement is x86-64 only; skip on AArch64.
      State := (others => <>);
   end Prepare_PreBoot_IOMMU;

   procedure Engage_PreBoot_IOMMU
     (State         : PreBoot_IOMMU_State;
      DMA_Protected : out Boolean)
   is
      pragma Unreferenced (State);
   begin
      DMA_Protected := False;
   end Engage_PreBoot_IOMMU;

end Boot_Arch;
