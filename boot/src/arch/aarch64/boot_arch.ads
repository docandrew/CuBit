------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  Architecture-specific bootstrap hooks (AArch64 implementation).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Boot_Policy;
with CuBit_Boot_Info;
with ELF_Loader;

package Boot_Arch is

   function ELF_Target return ELF_Loader.Target_Arch is (ELF_Loader.Arch_AArch64);
   function EFI_Binary_Name return String is ("BOOTAA64.EFI");
   function Arch_Label return String is ("AArch64");

   --  QEMU virt RAM starts at 0x4000_0000 (1 GiB); kernel loads at 0x4020_0000.
   --  Keep all staging buffers >= 0x4100_0000 (1 GiB + 16 MiB) and within the
   --  4 GiB RAM linear map window (0x4000_0000 .. 0x1_3FFF_FFFF).
   function Min_Staging_Addr return Unsigned_64 is (16#4100_0000#);
   function Max_Staging_Addr return Unsigned_64 is (16#1_3FFF_F000#);

   --  5 pages: TTBR0_L0, TTBR0_L1, TTBR1_L0, TTBR1_L1_Linear, TTBR1_L1_Kernel
   function Bootstrap_Page_Table_Pages return Unsigned_64 is (5);

   procedure Configure_Serial (RSDP : CuBit_Boot_Info.RSDP_Info);

   procedure Build_Bootstrap_Page_Tables
     (PT_Phys   : Unsigned_64;
      Boot_Info : CuBit_Boot_Info.Raw_Block);

   procedure Prepare_Trampoline
     (Tramp_Code      : Unsigned_64;
      Tramp_Code_Size : Unsigned_64;
      Tramp_Data      : Unsigned_64;
      Entry_Virt      : Unsigned_64;
      Boot_Magic      : Unsigned_64;
      Boot_Info_Phys  : Unsigned_64;
      PT_Phys         : Unsigned_64;
      Plan            : ELF_Loader.Load_Plan;
      Kernel_Addr     : Unsigned_64);

   type PreBoot_IOMMU_State is record
      DMAR_Plan : Boot_Policy.PreBoot_DRHD_Plan;
      VTD_Pages : Unsigned_64 := 0;
   end record;

   procedure Prepare_PreBoot_IOMMU
     (RSDP     : CuBit_Boot_Info.RSDP_Info;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      State    : out PreBoot_IOMMU_State);

   procedure Engage_PreBoot_IOMMU
     (State         : PreBoot_IOMMU_State;
      DMA_Protected : out Boolean);

end Boot_Arch;
