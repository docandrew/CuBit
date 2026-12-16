-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- AArch64 implementation of Kernel_Arch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with acpi;
with ACPI_IORT;
with GICv3;
with Virtmem;

package body Kernel_Arch with SPARK_Mode => Off is

    function Expected_ELF_Machine return ELF.MachineType is (ELF.EM_AARCH64);

    function Arch_Display_Name return String is ("AArch64");

    function Overlaps_Retained_Kernel
      (Base, Length : Integer_Address) return Boolean
    is
        Kernel_Start : constant Integer_Address :=
          Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address));
        Kernel_End   : constant Integer_Address :=
          Virtmem.K2P (To_Integer (Virtmem.KERNEL_END_VIRT'Address));
    begin
        return Base < Kernel_End and then Base + Length > Kernel_Start;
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
    begin
        First := Virtmem.K2P (To_Integer (Virtmem.KERNEL_START_VIRT'Address));
        Last  := Virtmem.K2P (To_Integer (Virtmem.KERNEL_END_VIRT'Address));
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
        GICD_Phys  : constant Unsigned_64 := GICv3.GICD_Phys_Base;
        GICR_Phys  : constant Unsigned_64 := GICv3.GICR_Phys_Base;
        MSI_Phys   : constant Unsigned_64 := GICv3.MSI_Frame_Base;
        Redist_Cnt : constant Unsigned_64 := Unsigned_64 (Natural'Max (acpi.numCPUs, 1));
    begin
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
    end Register_Arch_MMIO;

    procedure Enable_Device_Vector
      (Vector     : Device_Vector_ABI.Device_Vector;
       Target_CPU : Natural)
    is
        SPI   : Unsigned_32;
        Valid : Boolean;
    begin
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
        GICv3.Device_Vector_To_SPI (Vector, SPI, Valid);
        if Valid then
            GICv3.Disable_IRQ (SPI);
        end if;
    end Disable_Device_Vector;

end Kernel_Arch;
