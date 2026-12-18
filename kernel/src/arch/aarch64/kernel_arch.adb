-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- AArch64 implementation of Kernel_Arch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with acpi;
with ACPI_IORT;
with Acpi_Its;
with Acpi_Gtdt;
with GICv3;
with GICv3_ITS;
with PL011;
with Virtmem;

package body Kernel_Arch with SPARK_Mode => Off is

    function Expected_ELF_Machine return ELF.MachineType is (ELF.EM_AARCH64);

    function Arch_Display_Name return String is ("AArch64");

    function Overlaps_Retained_Kernel
      (Base, Length : Integer_Address) return Boolean
    is
        Size_Bytes   : constant Integer_Address :=
          To_Integer (Virtmem.KERNEL_END_VIRT'Address) -
          To_Integer (Virtmem.KERNEL_START_VIRT'Address);
        Cold_Start   : constant Integer_Address := Integer_Address (Virtmem.KERNEL_PHYS);
        Cold_End     : constant Integer_Address := Cold_Start + Size_Bytes;
        Cold_Overlap : constant Boolean :=
          Base < Cold_End and then Base + Length > Cold_Start;
        Reloc_Start  : constant Integer_Address :=
          Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address));
        Reloc_End    : constant Integer_Address :=
          Virtmem.K2P (To_Integer (Virtmem.KERNEL_END_VIRT'Address));
        Reloc_Overlap : constant Boolean :=
          Virtmem.Kernel_Phys_Delta /= 0 and then
          Base < Reloc_End and then Base + Length > Reloc_Start;
    begin
        return Cold_Overlap or else Reloc_Overlap;
    end Overlaps_Retained_Kernel;

    function Boot_Info_Address (Physical : Unsigned_64) return System.Address is
    begin
        return Virtmem.P2Va (Virtmem.PhysAddress (Physical));
    end Boot_Info_Address;

    procedure Retained_Kernel_Bounds
      (First                   : out Integer_Address;
       Last                    : out Integer_Address;
       Clamp_Usable_Below_Last : out Boolean)
    is
        Size_Bytes : constant Integer_Address :=
          To_Integer (Virtmem.KERNEL_END_VIRT'Address) -
          To_Integer (Virtmem.KERNEL_START_VIRT'Address);
    begin
        First := Integer_Address (Virtmem.KERNEL_PHYS);
        Last  := First + Size_Bytes;
        Clamp_Usable_Below_Last := False;
    end Retained_Kernel_Bounds;

    function Framebuffer_Overlaps_Retained
      (Item         : Boot_Framebuffer.Description;
       Kernel_First : Integer_Address;
       Kernel_Last  : Integer_Address) return Boolean
    is
    begin
        return Boot_Framebuffer.Overlaps
          (Item,
           Boot_Framebuffer.Address (Kernel_First),
           Boot_Framebuffer.Address (Kernel_Last));
    end Framebuffer_Overlaps_Retained;

    procedure Register_Arch_MMIO (Map : in out Physical_Ranges.Map) is
        use type ACPI_IORT.IORT_Status;
        use type GICv3.GIC_Mode;
        GICD_Phys  : constant Unsigned_64 := GICv3.GICD_Phys_Base;
        GICR_Phys  : constant Unsigned_64 := GICv3.GICR_Phys_Base;
        GICC_Phys  : constant Unsigned_64 := GICv3.GICC_Phys_Base;
        MSI_Phys   : constant Unsigned_64 := GICv3.MSI_Frame_Base;
        UART_Phys  : constant Unsigned_64 := PL011.Phys_Base;
        WDT_Desc   : constant Acpi_Gtdt.Watchdog_Descriptor := Acpi_Gtdt.Watchdog;
        Redist_Cnt : constant Unsigned_64 := Unsigned_64 (Natural'Max (acpi.numCPUs, 1));
    begin
        if GICv3.Active_Mode = GICv3.Mode_GICv2 then
            if GICD_Phys /= 0 then
                Physical_Ranges.Add
                  (Map, GICD_Phys, GICD_Phys + 16#0FFF#, Physical_Ranges.Kernel_MMIO);
            end if;
            if GICC_Phys /= 0 then
                Physical_Ranges.Add
                  (Map, GICC_Phys, GICC_Phys + 16#1FFF#, Physical_Ranges.Kernel_MMIO);
            end if;
        else
            if GICD_Phys /= 0 then
                Physical_Ranges.Add
                  (Map, GICD_Phys, GICD_Phys + 16#FFFF#, Physical_Ranges.Kernel_MMIO);
            end if;
            if GICR_Phys /= 0 then
                Physical_Ranges.Add
                  (Map, GICR_Phys, GICR_Phys + Redist_Cnt * 16#0002_0000# - 1,
                   Physical_Ranges.Kernel_MMIO);
            end if;
            if MSI_Phys /= 0 then
                Physical_Ranges.Add
                  (Map, MSI_Phys, MSI_Phys + 16#0FFF#, Physical_Ranges.Kernel_MMIO);
            end if;
        end if;
        if UART_Phys /= 0 then
            declare
                UART_Page : constant Unsigned_64 := UART_Phys and not Unsigned_64'(16#FFF#);
            begin
                Physical_Ranges.Add
                  (Map, UART_Page, UART_Page + 16#0FFF#, Physical_Ranges.Kernel_MMIO);
            end;
        end if;
        if ACPI_IORT.Status = ACPI_IORT.IORT_Accepted then
            for U in 1 .. ACPI_IORT.Unit_Count loop
                declare
                    Info : constant ACPI_IORT.SMMU_Unit :=
                      ACPI_IORT.Get_Unit (ACPI_IORT.Unit_Index (U));
                begin
                    if Info.Present and then Info.MMIO_Base /= 0 then
                        Physical_Ranges.Add
                          (Map,
                           Info.MMIO_Base,
                           Info.MMIO_Base + ACPI_IORT.SMMU_MMIO_Bytes - 1,
                           Physical_Ranges.Kernel_MMIO);
                    end if;
                end;
            end loop;
        end if;
        for I in 0 .. Acpi_Its.ITS_Count - 1 loop
            declare
                ITS_Phys : constant Unsigned_64 := Acpi_Its.ITS_Phys_Base (I);
            begin
                if ITS_Phys /= 0 then
                    Physical_Ranges.Add
                      (Map, ITS_Phys, ITS_Phys + Acpi_Its.ITS_MMIO_Bytes - 1,
                       Physical_Ranges.Kernel_MMIO);
                end if;
            end;
        end loop;
        if WDT_Desc.Valid then
            Physical_Ranges.Add
              (Map, WDT_Desc.Refresh_Base, WDT_Desc.Refresh_Base + 16#0FFF#,
               Physical_Ranges.Kernel_MMIO);
            Physical_Ranges.Add
              (Map, WDT_Desc.Control_Base, WDT_Desc.Control_Base + 16#0FFF#,
               Physical_Ranges.Kernel_MMIO);
        end if;
    end Register_Arch_MMIO;

    procedure Enable_Device_Vector
      (Vector     : Device_Vector_ABI.Device_Vector;
       Target_CPU : Natural)
    is
        SPI   : Unsigned_32;
        Valid : Boolean;
    begin
        if GICv3_ITS.Is_Enabled then
            return;
        end if;
        GICv3.Device_Vector_To_SPI (Vector, SPI, Valid);
        if Valid then
            GICv3.Enable_IRQ (SPI, Target_CPU, Level_Triggered => False);
        end if;
    end Enable_Device_Vector;

    procedure Disable_Device_Vector
      (Vector : Device_Vector_ABI.Device_Vector)
    is
        SPI   : Unsigned_32;
        Valid : Boolean;
    begin
        if GICv3_ITS.Is_Enabled then
            GICv3_ITS.Disable_Vector (Vector);
            return;
        end if;
        GICv3.Device_Vector_To_SPI (Vector, SPI, Valid);
        if Valid then
            GICv3.Disable_IRQ (SPI);
        end if;
    end Disable_Device_Vector;

    procedure Bind_Device_MSI
      (Head          : Device_Vector_ABI.Device_Vector;
       Count         : Device_Vector_ABI.Block_Size;
       Requester_ID  : Unsigned_16;
       Target_CPU    : Natural;
       Doorbell_Phys : out Unsigned_64;
       Event_Base    : out Unsigned_32;
       Needs_Custom  : out Boolean;
       Success       : out Boolean)
    is
    begin
        if GICv3_ITS.Is_Enabled then
            Needs_Custom := True;
            GICv3_ITS.Bind_Device_Vectors
              (Head          => Head,
               Count         => Count,
               Requester_ID  => Requester_ID,
               Target_CPU    => Target_CPU,
               Doorbell_Phys => Doorbell_Phys,
               Event_Base    => Event_Base,
               Success       => Success);
        else
            Doorbell_Phys := 0;
            Event_Base := 0;
            Needs_Custom := False;
            Success := True;
        end if;
    end Bind_Device_MSI;

end Kernel_Arch;
