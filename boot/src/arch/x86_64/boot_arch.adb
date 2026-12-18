------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  x86-64 UEFI bootstrap page tables, trampoline setup, and VT-d pre-boot DMA
--  protection.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with UEFI;

package body Boot_Arch is

   procedure Write_U16_Raw (Addr : System.Address; Value : Unsigned_16) is
      Slot : Unsigned_16 with Import, Address => Addr;
   begin
      Slot := Value;
   end Write_U16_Raw;

   procedure Write_U64_Raw (Addr : System.Address; Value : Unsigned_64) is
      Slot : Unsigned_64 with Import, Address => Addr;
   begin
      Slot := Value;
   end Write_U64_Raw;

   procedure Configure_Serial (RSDP : CuBit_Boot_Info.RSDP_Info) is
      pragma Unreferenced (RSDP);
   begin
      null;
   end Configure_Serial;

   --  Build a 3-page 64-bit bootstrap page table hierarchy at PT_Phys:
   --    Page 0 (PML4): maps [0] identity, [256] linear, [511] kernel higher-half
   --    Page 1 (PDPT): maps [0] and [510] -> Page 2
   --    Page 2 (PD):   512 x 2 MiB huge pages (0..1 GiB, Present|Writable|PS, NX=0)
   procedure Build_Bootstrap_Page_Tables
     (PT_Phys   : Unsigned_64;
      Boot_Info : CuBit_Boot_Info.Raw_Block)
   is
      pragma Unreferenced (Boot_Info);
      P4_Base : constant System.Address := To_Address (Integer_Address (PT_Phys));
      P3_Phys : constant Unsigned_64 := PT_Phys + 4096;
      P2_Phys : constant Unsigned_64 := PT_Phys + 8192;
      P3_Base : constant System.Address := To_Address (Integer_Address (P3_Phys));
      P2_Base : constant System.Address := To_Address (Integer_Address (P2_Phys));
   begin
      for I in 0 .. 511 loop
         Write_U64_Raw (P4_Base + Storage_Offset (I * 8), 0);
         Write_U64_Raw (P3_Base + Storage_Offset (I * 8), 0);
         Write_U64_Raw (P2_Base + Storage_Offset (I * 8), Unsigned_64 (I) * 16#20_0000# + 16#83#);
      end loop;
      Write_U64_Raw (P4_Base + Storage_Offset (0 * 8), P3_Phys + 3);
      Write_U64_Raw (P4_Base + Storage_Offset (256 * 8), P3_Phys + 3);
      Write_U64_Raw (P4_Base + Storage_Offset (511 * 8), P3_Phys + 3);
      Write_U64_Raw (P3_Base + Storage_Offset (0 * 8), P2_Phys + 3);
      Write_U64_Raw (P3_Base + Storage_Offset (510 * 8), P2_Phys + 3);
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
      pragma Unreferenced (Tramp_Code, Tramp_Code_Size);
      PBase : constant System.Address := To_Address (Integer_Address (Tramp_Data));
   begin
      Write_U64_Raw (PBase + 0, Entry_Virt);
      Write_U64_Raw (PBase + 8, Boot_Magic);
      Write_U64_Raw (PBase + 16, Boot_Info_Phys);
      Write_U64_Raw (PBase + 24, PT_Phys);
      Write_U64_Raw (PBase + 32, Unsigned_64 (Plan.Count));
      for S in 1 .. Plan.Count loop
         declare
            Slot : constant System.Address := PBase + Storage_Offset (40 + (S - 1) * 32);
            Seg  : ELF_Loader.Segment_Plan renames Plan.Segments (S);
         begin
            Write_U64_Raw (Slot + 0, Kernel_Addr + Seg.File_Offset);
            Write_U64_Raw (Slot + 8, Seg.Phys_Addr);
            Write_U64_Raw (Slot + 16, Seg.File_Size);
            Write_U64_Raw (Slot + 24, Seg.Mem_Size);
         end;
      end loop;
      --  64-bit flat GDT: null (0x00), code64 (0x08), data64 (0x10)
      Write_U64_Raw (PBase + 16#180#, 16#0000_0000_0000_0000#);
      Write_U64_Raw (PBase + 16#188#, 16#0020_9A00_0000_0000#);
      Write_U64_Raw (PBase + 16#190#, 16#0000_9200_0000_0000#);
      Write_U16_Raw (PBase + 16#1A0#, 23);
      Write_U64_Raw (PBase + 16#1A2#, Tramp_Data + 16#180#);
   end Prepare_Trampoline;

   procedure Prepare_PreBoot_IOMMU
     (RSDP     : CuBit_Boot_Info.RSDP_Info;
      Min_Addr : Unsigned_64;
      Max_Addr : Unsigned_64;
      State    : out PreBoot_IOMMU_State)
   is
      FW_IOMMU_Up : Boolean := False;
      OK          : Boolean := False;
   begin
      State := (others => <>);

      --  BOOT-001.12 Part 2: Discover Intel VT-d DMAR DRHD units before
      --  ExitBootServices and allocate 3 zeroed reserved pages for pre-boot
      --  DMA protection tables (engaged immediately after ExitBootServices).
      UEFI.Discover_DMAR (RSDP, State.DMAR_Plan, FW_IOMMU_Up);
      if State.DMAR_Plan.Valid and then State.DMAR_Plan.Count > 0 then
         UEFI.Put ("cubit-boot: ACPI DMAR found (");
         UEFI.Put_U64 (Unsigned_64 (State.DMAR_Plan.Count));
         UEFI.Put (" DRHD unit(s), opt_in=");
         UEFI.Put (if State.DMAR_Plan.Opt_In then "true" else "false");
         UEFI.Put (", fw_iommu=");
         UEFI.Put (if FW_IOMMU_Up then "true" else "false");
         UEFI.Put_Line (")");
         UEFI.Allocate_Low_Reserved_Pages (3, Max_Addr, State.VTD_Pages, OK);
         if OK and then State.VTD_Pages >= Min_Addr then
            declare
               ZBase : constant System.Address :=
                 To_Address (Integer_Address (State.VTD_Pages));
            begin
               for I in 0 .. (3 * 512) - 1 loop
                  Write_U64_Raw (ZBase + Storage_Offset (I * 8), 0);
               end loop;
            end;
         else
            State.VTD_Pages := 0;
            UEFI.Put_Line ("cubit-boot: WARNING could not allocate pre-boot VT-d pages");
         end if;
      end if;
   end Prepare_PreBoot_IOMMU;

   procedure Engage_PreBoot_IOMMU
     (State         : PreBoot_IOMMU_State;
      DMA_Protected : out Boolean)
   is
      VTD_Protected : Natural := 0;
   begin
      DMA_Protected := False;
      if State.DMAR_Plan.Valid and then State.DMAR_Plan.Count > 0
        and then State.VTD_Pages /= 0
      then
         UEFI.Engage_PreBoot_VTD
           (Plan            => State.DMAR_Plan,
            Deny_Root_Page  => State.VTD_Pages,
            IGD_Root_Page   => State.VTD_Pages + 4096,
            IGD_Bus0_Page   => State.VTD_Pages + 8192,
            Protected_Units => VTD_Protected);
         DMA_Protected := VTD_Protected > 0;
      end if;
   end Engage_PreBoot_IOMMU;

end Boot_Arch;
