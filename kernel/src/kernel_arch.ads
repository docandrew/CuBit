-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Architecture-specific boot, ELF, and memory layout helpers shared across
-- arch-independent kernel units (Boot_Info, Process.Loader).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with Boot_Framebuffer;
with Device_Vector_ABI;
with ELF;
with Physical_Ranges;

package Kernel_Arch with SPARK_Mode => On is

    function Expected_ELF_Machine return ELF.MachineType;
    function Arch_Display_Name return String;

    function Overlaps_Retained_Kernel
      (Base, Length : Integer_Address) return Boolean;

    function Boot_Info_Address (Physical : Unsigned_64) return System.Address;

    procedure Retained_Kernel_Bounds
      (First                   : out Integer_Address;
       Last                    : out Integer_Address;
       Clamp_Usable_Below_Last : out Boolean);

    function Framebuffer_Overlaps_Retained
      (Item         : Boot_Framebuffer.Description;
       Kernel_First : Integer_Address;
       Kernel_Last  : Integer_Address) return Boolean;

    procedure Register_Arch_MMIO (Map : in out Physical_Ranges.Map);

    procedure Enable_Device_Vector
      (Vector     : Device_Vector_ABI.Device_Vector;
       Target_CPU : Natural);

    procedure Disable_Device_Vector
      (Vector : Device_Vector_ABI.Device_Vector);

    procedure Bind_Device_MSI
      (Head          : Device_Vector_ABI.Device_Vector;
       Count         : Device_Vector_ABI.Block_Size;
       Requester_ID  : Unsigned_16;
       Target_CPU    : Natural;
       Doorbell_Phys : out Unsigned_64;
       Event_Base    : out Unsigned_32;
       Needs_Custom  : out Boolean;
       Success       : out Boolean);

end Kernel_Arch;
