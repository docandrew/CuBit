------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK ACPI IVRS (AMD I/O Virtualization Reporting Structure, Spec
--  rev 3.09 Section 5.2) parser and bounded facts extractor.
--  Untrusted copied metadata only; no address confers authority.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Firmware_Tables.IVRS with SPARK_Mode, Pure is
   Fixed_Header_Size : constant := Table_Header_Size + 12; -- 48 bytes
   Block_Header_Size : constant := 4;
   IVHD_Legacy_Min   : constant := 24;
   IVHD_Ext_Min      : constant := 40;
   IVMD_Size         : constant := 32;

   --  IVRS block types (AMD IOMMU Spec 3.09, Table 92).
   Block_IVHD_Legacy : constant Byte := 16#10#;
   Block_IVHD_Ext11  : constant Byte := 16#11#;
   Block_IVHD_Ext40  : constant Byte := 16#40#;
   Block_IVMD_All    : constant Byte := 16#20#;
   Block_IVMD_Single : constant Byte := 16#21#;
   Block_IVMD_Range  : constant Byte := 16#22#;

   Max_IVHD_Units    : constant := 8;
   Max_IVMD_Regions  : constant := 16;

   subtype Unit_Index   is Positive range 1 .. Max_IVHD_Units;
   subtype Region_Index is Positive range 1 .. Max_IVMD_Regions;

   type IVHD_Unit is record
      Block_Type   : Byte        := 0;
      Flags        : Byte        := 0;
      Device_ID    : Unsigned_16 := 0;
      Cap_Offset   : Unsigned_16 := 0;
      Segment      : Unsigned_16 := 0;
      IOMMU_Info   : Unsigned_16 := 0;
      MMIO_Base    : Unsigned_64 := 0;
      MMIO_Bytes   : Unsigned_64 := 16#4000#; -- 16 KiB standard AMD-Vi aperture
      Extended_EFR : Boolean     := False;
   end record;

   type IVMD_Kind is (IVMD_All_Devices, IVMD_Single_Device, IVMD_Device_Range);

   type IVMD_Region is record
      Kind         : IVMD_Kind   := IVMD_All_Devices;
      Flags        : Byte        := 0;
      Device_ID    : Unsigned_16 := 0;
      End_Device   : Unsigned_16 := 0;
      Start_Addr   : Unsigned_64 := 0;
      Length_Bytes : Unsigned_64 := 0;
      Unity_Mapped : Boolean     := False;
      Readable     : Boolean     := False;
      Writable     : Boolean     := False;
      Exclusion    : Boolean     := False;
   end record;

   type Unit_Array   is array (Unit_Index) of IVHD_Unit;
   type Region_Array is array (Region_Index) of IVMD_Region;

   type Parse_Status is
     (Accepted,
      Invalid_Header,
      Truncated_Block,
      Malformed_Block,
      No_IVHD_Units);

   type IVRS_Facts is record
      Status       : Parse_Status := Invalid_Header;
      IVinfo       : Unsigned_32  := 0;
      VA_Bits      : Natural range 0 .. 64 := 0;
      PA_Bits      : Natural range 0 .. 64 := 0;
      EFR_Sup      : Boolean      := False;
      Unit_Total   : Natural range 0 .. Max_IVHD_Units   := 0;
      Region_Total : Natural range 0 .. Max_IVMD_Regions := 0;
      Units        : Unit_Array   := [others => <>];
      Regions      : Region_Array := [others => <>];
   end record;

   --  Validate checksum, header, and every IVHD/IVMD block in Data.
   --  Prefers extended IVHD blocks (0x11/0x40) over legacy 0x10 duplicates
   --  sharing the same MMIO_Base, per AMD IOMMU Spec Section 5.2.2.
   function Parse (Data : Bytes) return IVRS_Facts
     with Post =>
       (if Parse'Result.Status = Accepted then
          Parse'Result.Unit_Total >= 1
          and then (for all I in 1 .. Parse'Result.Unit_Total =>
                      Parse'Result.Units (I).MMIO_Base /= 0
                      and then Parse'Result.Units (I).MMIO_Base mod 16#4000# = 0));
end Firmware_Tables.IVRS;
