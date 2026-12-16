------------------------------------------------------------------------------
--  CuBitOS — AArch64 ACPI GTDT (Generic Timer Description Table) Parser
--
--  Parses ACPI GTDT Platform Timer Structures (Type 1: ARM SBSA Generic
--  Watchdog) and retains the discovered Refresh and Control frame physical
--  addresses for Hotswap_Watchdog and Kernel_Arch.Register_Arch_MMIO.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package Acpi_Gtdt with SPARK_Mode => Off is

   type Watchdog_Descriptor is record
      Valid        : Boolean     := False;
      Refresh_Base : Unsigned_64 := 0;
      Control_Base : Unsigned_64 := 0;
      GSIV         : Unsigned_32 := 0;
      Flags        : Unsigned_32 := 0;
   end record;

   procedure Reset;

   procedure Parse
     (Table_Addr   : System.Address;
      Table_Length : Unsigned_32);

   function Watchdog return Watchdog_Descriptor;

   procedure Adopt (Desc : Watchdog_Descriptor);

end Acpi_Gtdt;
