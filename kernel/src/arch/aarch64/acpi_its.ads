------------------------------------------------------------------------------
--  CuBitOS — AArch64 ACPI MADT Type 15 (GIC ITS) & IORT DeviceID Discovery
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package Acpi_Its with SPARK_Mode => Off is

   Max_ITS_Controllers : constant := 8;
   ITS_MMIO_Bytes      : constant Unsigned_64 := 16#0002_0000#;  --  128 KiB

   procedure Reset;

   --  Record a MADT Type 15 (GIC ITS) structure after length/bounds checks.
   procedure Record_MADT_ITS
     (ITS_ID    : Unsigned_32;
      Phys_Base : Unsigned_64);

   --  Parse an admitted ACPI IORT ("IORT") table (ITS Group Type 0, Root
   --  Complex Type 2, and intermediate ID-mapping nodes such as SMMUv3 Type 5).
   procedure Parse_IORT
     (Table_Addr   : System.Address;
      Table_Length : Unsigned_32);

   function Present return Boolean;
   function IORT_Present return Boolean;
   function ITS_Count return Natural;
   function ITS_Phys_Base (Index : Natural := 0) return Unsigned_64;
   function ITS_ID (Index : Natural := 0) return Unsigned_32;
   function RC_Mapping_Count return Natural;

   --  Translate a PCIe (Segment, Requester_ID) through IORT ID mappings to
   --  the target (ITS_ID, ITS DeviceID). When no IORT table was supplied by
   --  firmware, falls back to identity DeviceID on ITS 0 when Present.
   procedure Map_PCI_Requester
     (Segment       : Unsigned_16;
      Requester_ID  : Unsigned_16;
      Out_ITS_ID    : out Unsigned_32;
      Out_Device_ID : out Unsigned_32;
      Mapped        : out Boolean);

   --  Resolve an ITS_ID to its index in 0 .. ITS_Count - 1.
   function Find_ITS_Index (Target_ITS_ID : Unsigned_32) return Integer;

end Acpi_Its;
