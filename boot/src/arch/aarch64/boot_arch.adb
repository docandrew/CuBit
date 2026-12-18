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
with UEFI;

package body Boot_Arch is

   procedure Flush_ICache_Range (Base : Unsigned_64; Len : Unsigned_64)
     with Import, Convention => C, External_Name => "flush_icache_range";

   Boot_PL011_Base : Unsigned_64
     with Import, Volatile, Convention => C,
          External_Name => "cubit_boot_pl011_base";

   Discovered_UART_Phys : Unsigned_64 := 0;

   procedure Configure_Serial (RSDP : CuBit_Boot_Info.RSDP_Info) is
      Phys  : Unsigned_64 := 0;
      Found : Boolean := False;
   begin
      UEFI.Query_SPCR_PL011 (RSDP, Phys, Found);
      if Found and then Phys /= 0 then
         Discovered_UART_Phys := Phys;
         Boot_PL011_Base      := Phys;
      else
         Discovered_UART_Phys := 0;
         Boot_PL011_Base      := 0;
      end if;
   end Configure_Serial;

   procedure Write_U64_Raw (Addr : System.Address; Value : Unsigned_64) is
      Slot : Unsigned_64 with Import, Address => Addr;
   begin
      Slot := Value;
   end Write_U64_Raw;

   --  VMSAv8-64 4 KiB granule constants:
   --    MAIR_EL1: Attr0 = 0x00 (Device-nGnRnE), Attr1 = 0xFF (Normal WB-WA),
   --              Attr2 = 0x44 (Normal NC/WC)
   --    TCR_EL1:  T0SZ=16 (48-bit), T1SZ=16 (48-bit), TG0=4KiB (00),
   --              TG1=4KiB (10), SH0/1=Inner (11), IRGN/ORGN=WB-WA (01).
   --              IPS[34:32] is populated from ID_AA64MMFR0_EL1 in handoff.S.
   MAIR_Value     : constant Unsigned_64 := 16#0000_0000_0044_FF00#;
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
   --    Normal NC/WC NoExec:     AttrIndx=2, AP=00, SH=11 (IS), AF=1, PXN=1, UXN=1, Valid=1
   Block_Normal_NC_NoExec_Bits : constant Unsigned_64 := 16#0060_0000_0000_0709#;

   GiB : constant Unsigned_64 := 16#4000_0000#;

   --  Build 5-page 4 KiB granule 48-bit VA translation hierarchy at PT_Phys
   --  from the finalized UEFI memory map and discovered SPCR/GOP addresses:
   --    Page 0: TTBR0_L0        [0]   -> TTBR0_L1
   --    Page 1: TTBR0_L1        [0]   -> Normal if low DRAM present, else Device
   --                            [1..4]-> 0x4000_0000..0x1_3FFF_FFFF Normal WB-WA (exec)
   --    Page 2: TTBR1_L0        [256] -> TTBR1_L1_Linear (0xFFFF_8000_0000_0000)
   --                            [511] -> TTBR1_L1_Kernel (0xFFFF_FF80_0000_0000+)
   --    Page 3: TTBR1_L1_Linear covers all RAM GiBs (0..511) as Normal WB-WA,
   --                            GiB 0 as Device when no low DRAM exists, plus
   --                            SPCR UART GiB (Device) and GOP FB GiB (NC) if above RAM.
   --    Page 4: TTBR1_L1_Kernel [510] -> 0x4000_0000..0x7FFF_FFFF Normal WB-WA (PXN=0)
   procedure Build_Bootstrap_Page_Tables
     (PT_Phys   : Unsigned_64;
      Boot_Info : CuBit_Boot_Info.Raw_Block)
   is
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

      RAM_GiB     : array (0 .. 511) of Boolean := [others => False];
      Has_Low_RAM : Boolean := False;
      Reg_Count   : constant Natural :=
        Natural'Min (Natural (Boot_Info.Head.Region_Count), CuBit_Boot_Info.Max_Regions);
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

      for R in 1 .. Reg_Count loop
         declare
            Reg : CuBit_Boot_Info.Region_Record renames Boot_Info.Regions (R);
         begin
            if Reg.Length > 0 and then Reg.Kind /= CuBit_Boot_Info.Wire_Kind_Defective then
               if Reg.Kind in CuBit_Boot_Info.Wire_Kind_Usable
                            | CuBit_Boot_Info.Wire_Kind_ACPI_Reclaim
                            | CuBit_Boot_Info.Wire_Kind_ACPI_NVS
                 and then Reg.Base < GiB
               then
                  Has_Low_RAM := True;
               end if;
               declare
                  First_G : constant Unsigned_64 := Reg.Base / GiB;
                  End_A   : constant Unsigned_64 :=
                    (if Reg.Length - 1 <= Unsigned_64'Last - Reg.Base
                     then Reg.Base + (Reg.Length - 1)
                     else Unsigned_64'Last);
                  Last_G  : constant Unsigned_64 := Unsigned_64'Min (End_A / GiB, 511);
               begin
                  if First_G <= 511 then
                     for G in Natural (First_G) .. Natural (Last_G) loop
                        RAM_GiB (G) := True;
                     end loop;
                  end if;
               end;
            end if;
         end;
      end loop;

      --  Ensure the kernel/staging window (1..4 GiB) is always mapped as Normal RAM.
      for G in 1 .. 4 loop
         RAM_GiB (G) := True;
      end loop;

      --  TTBR0_EL1: identity map [0..5 GiB]
      Write_U64_Raw (P0 + Storage_Offset (0 * 8), TTBR0_L1_Phys or Table_Bits);
      if Has_Low_RAM then
         Write_U64_Raw (P1 + Storage_Offset (0 * 8), 0 or Block_Normal_Exec_Bits);
      else
         Write_U64_Raw (P1 + Storage_Offset (0 * 8), 0 or Block_Device_Bits);
      end if;
      for G in 1 .. 4 loop
         Write_U64_Raw
           (P1 + Storage_Offset (G * 8),
            (Unsigned_64 (G) * GiB) or Block_Normal_Exec_Bits);
      end loop;

      --  TTBR1_EL1: LINEAR_BASE (0xFFFF_8000_0000_0000) -> L0[256]
      Write_U64_Raw (P2 + Storage_Offset (256 * 8), TTBR1_L1_Lin or Table_Bits);
      if Has_Low_RAM then
         Write_U64_Raw (P3 + Storage_Offset (0 * 8), 0 or Block_Normal_NoExec_Bits);
      else
         Write_U64_Raw (P3 + Storage_Offset (0 * 8), 0 or Block_Device_Bits);
      end if;
      for G in 1 .. 511 loop
         if RAM_GiB (G) then
            Write_U64_Raw
              (P3 + Storage_Offset (G * 8),
               (Unsigned_64 (G) * GiB) or Block_Normal_NoExec_Bits);
         end if;
      end loop;

      --  Map SPCR UART GiB (e.g. Raspberry Pi 5 0x10_7D00_1000 -> GiB 65) as
      --  Device-nGnRnE in TTBR1 linear map when it lies outside RAM.
      if Discovered_UART_Phys /= 0 then
         declare
            G_UART : constant Unsigned_64 := Discovered_UART_Phys / GiB;
         begin
            if G_UART > 0 and then G_UART <= 511 and then not RAM_GiB (Natural (G_UART)) then
               Write_U64_Raw
                 (P3 + Storage_Offset (Natural (G_UART) * 8),
                  (G_UART * GiB) or Block_Device_Bits);
            end if;
         end;
      end if;

      --  Map GOP framebuffer GiB as Normal NC/WC if outside RAM and UART GiB.
      if (Boot_Info.Head.Flags and CuBit_Boot_Info.Flag_Has_Framebuffer) /= 0
        and then Boot_Info.Framebuffer.Base /= 0
      then
         declare
            G_FB   : constant Unsigned_64 := Boot_Info.Framebuffer.Base / GiB;
            G_UART : constant Unsigned_64 :=
              (if Discovered_UART_Phys /= 0 then Discovered_UART_Phys / GiB else 512);
         begin
            if G_FB > 0 and then G_FB <= 511
              and then not RAM_GiB (Natural (G_FB))
              and then G_FB /= G_UART
            then
               Write_U64_Raw
                 (P3 + Storage_Offset (Natural (G_FB) * 8),
                  (G_FB * GiB) or Block_Normal_NC_NoExec_Bits);
            end if;
         end;
      end if;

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
