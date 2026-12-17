-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- x86-64 implementation of Kernel_Arch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Config;
with Virtmem;

package body Kernel_Arch with SPARK_Mode => Off is
    use type Boot_Framebuffer.Address;

    function Expected_ELF_Machine return ELF.MachineType is (ELF.EM_X86_64);

    function Arch_Display_Name return String is ("X86-64");

    function Overlaps_Retained_Kernel
      (Base, Length : Integer_Address) return Boolean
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
    end Overlaps_Retained_Kernel;

    function Boot_Info_Address (Physical : Unsigned_64) return System.Address is
    begin
        return To_Address (Integer_Address (Physical));
    end Boot_Info_Address;

    procedure Retained_Kernel_Bounds
      (First                   : out Integer_Address;
       Last                    : out Integer_Address;
       Clamp_Usable_Below_Last : out Boolean)
    is
    begin
        First := Config.MIN_PHYS_ALLOC;
        Last  := Virtmem.V2P (To_Address (Virtmem.STACK_TOP));
        Clamp_Usable_Below_Last := True;
    end Retained_Kernel_Bounds;

    function Framebuffer_Overlaps_Retained
      (Item         : Boot_Framebuffer.Description;
       Kernel_First : Integer_Address;
       Kernel_Last  : Integer_Address) return Boolean
    is
        pragma Unreferenced (Kernel_First);
    begin
        return Item.Map_First < Boot_Framebuffer.Address (Kernel_Last);
    end Framebuffer_Overlaps_Retained;

    --  The x86 interrupt-message window: local APIC registers and every
    --  MSI/MSI-X write target (architectural, independent of firmware tables).
    Interrupt_Window_First : constant := 16#FEE0_0000#;
    Interrupt_Window_Last  : constant := 16#FEEF_FFFF#;

    procedure Register_Arch_MMIO (Map : in out Physical_Ranges.Map) is
    begin
        Physical_Ranges.Add
          (Map, Interrupt_Window_First, Interrupt_Window_Last,
           Physical_Ranges.Kernel_MMIO);
    end Register_Arch_MMIO;

    procedure Enable_Device_Vector
      (Vector     : Device_Vector_ABI.Device_Vector;
       Target_CPU : Natural)
    is
        pragma Unreferenced (Vector, Target_CPU);
    begin
        null;
    end Enable_Device_Vector;

    procedure Disable_Device_Vector
      (Vector : Device_Vector_ABI.Device_Vector)
    is
        pragma Unreferenced (Vector);
    begin
        null;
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
        pragma Unreferenced (Head, Count, Requester_ID, Target_CPU);
    begin
        Doorbell_Phys := 0;
        Event_Base := 0;
        Needs_Custom := False;
        Success := True;
    end Bind_Device_MSI;

end Kernel_Arch;
