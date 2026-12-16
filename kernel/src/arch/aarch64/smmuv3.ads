-------------------------------------------------------------------------------
-- CuBitOS — AArch64 ARM SMMUv3 Driver
-- Copyright (C) 2026 Jon Andrew
--
-- Drives ARM SMMUv3 translation hardware discovered via ACPI IORT, using the
-- proved IOMMU_Domains ledger and Device_Memory_Diagnostics.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with DMA_Remapping;

package SMMUv3 with SPARK_Mode => Off is

   procedure Setup;

   function Translating return Boolean;

   procedure Map_Grant
     (Requester : Unsigned_16;
      Owner     : Unsigned_64;
      Physical  : Unsigned_64;
      Pages     : Unsigned_64;
      Writable  : Boolean;
      Domain    : out Unsigned_64;
      Result    : out DMA_Remapping.Grant_Result);

   procedure Unmap_Grant
     (Domain   : Unsigned_64;
      Physical : Unsigned_64;
      Pages    : Unsigned_64;
      Released : out Boolean);

   procedure Release_Owner (Owner : Unsigned_64);

   function Is_Fault_IRQ (IntID : Unsigned_32) return Boolean;
   procedure Service_Faults;

   function Hot_Swap_State_Bytes return Unsigned_64;
   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64);
   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean);

end SMMUv3;
