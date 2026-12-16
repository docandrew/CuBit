-------------------------------------------------------------------------------
-- CuBitOS — AArch64 ACPI IORT (I/O Remapping Table) Discovery
-- Copyright (C) 2026 Jon Andrew
--
-- Parses ACPI "IORT" (ARM DEN 0049) with strict bounds checking to discover
-- SMMUv3 nodes (Type 4) and PCI Root Complex -> SMMUv3 StreamID mappings
-- (Type 2).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;

package ACPI_IORT with SPARK_Mode => Off is

   Maximum_SMMU_Units  : constant := 8;
   Maximum_RC_Mappings : constant := 64;
   SMMU_MMIO_Bytes     : constant Unsigned_64 := 16#0002_0000#; -- 128 KiB (Page 0 + Page 1)

   type IORT_Status is (IORT_Absent, IORT_Rejected, IORT_Accepted);

   type SMMU_Unit is record
      Present      : Boolean     := False;
      Table_Offset : Unsigned_32 := 0;
      MMIO_Base    : Unsigned_64 := 0;
      Flags        : Unsigned_32 := 0;
      Coherent     : Boolean     := False;
      Model        : Unsigned_32 := 0;
      Event_GSIV   : Unsigned_32 := 0;
      PRI_GSIV     : Unsigned_32 := 0;
      GError_GSIV  : Unsigned_32 := 0;
      Sync_GSIV    : Unsigned_32 := 0;
      Segment      : Unsigned_16 := 0;
   end record;

   subtype Unit_Index is Positive range 1 .. Maximum_SMMU_Units;
   type SMMU_Unit_Array is array (Unit_Index) of SMMU_Unit;

   type RC_Mapping is record
      Present        : Boolean     := False;
      Segment        : Unsigned_32 := 0;
      Input_Base     : Unsigned_32 := 0;
      Num_IDs        : Unsigned_32 := 0; -- inclusive count - 1 per DEN 0049
      Output_Base    : Unsigned_32 := 0;
      Single_Mapping : Boolean     := False;
      Unit           : Unit_Index  := 1;
   end record;

   subtype Mapping_Index is Positive range 1 .. Maximum_RC_Mappings;
   type RC_Mapping_Array is array (Mapping_Index) of RC_Mapping;

   type IORT_Facts is record
      Status        : IORT_Status := IORT_Absent;
      Unit_Count    : Natural range 0 .. Maximum_SMMU_Units  := 0;
      Units         : SMMU_Unit_Array;
      Mapping_Count : Natural range 0 .. Maximum_RC_Mappings := 0;
      Mappings      : RC_Mapping_Array;
   end record;

   procedure Reset;

   procedure Parse
     (Table_Addr   : System.Address;
      Table_Length : Unsigned_32);

   function Status return IORT_Status;
   function Unit_Count return Natural;
   function Get_Unit (U : Unit_Index) return SMMU_Unit;
   function Mapping_Count return Natural;

   -- Resolve a PCI (Segment, Requester_ID) to (SMMU Unit, StreamID).
   procedure Resolve_Stream_ID
     (Segment   : Unsigned_16;
      Requester : Unsigned_16;
      Unit      : out Natural;
      Stream_ID : out Unsigned_32;
      Found     : out Boolean);

   -- Snapshot / restore for live kernel hot-swap.
   procedure Export_Facts (Dest : out IORT_Facts);
   procedure Adopt_Facts (Saved : IORT_Facts);

end ACPI_IORT;
