------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The I/O-port ranges AML declares statically: each SystemIO
--  OperationRegion whose offset and length are integer constants (ACPI 6.5,
--  19.6.100), as the launcher reads them from the DSDT and SSDTs to grant
--  acpi.svc at launch (user decision 2026-12-01: static grants, no runtime
--  asks).
--
--  @description
--  Scan walks a table's AML bytes for DefOpRegion (ExtOpPrefix 5Bh,
--  OpRegionOp 80h), then a NameString (a root or parent prefix, a NameSeg,
--  a dual or multi name path), the RegionSpace byte, and two TermArgs. A
--  region is taken only when its space is SystemIO (01h) and both TermArgs
--  are constants (ZeroOp, OneOp, BytePrefix, WordPrefix, DWordPrefix,
--  QWordPrefix), the length is 1 .. Maximum_Region_Ports and the range ends
--  inside the port space. Everything else is skipped: a region whose
--  address AML computes is not granted, and acpi.svc refuses (and logs)
--  its accesses.
--
--  The walk does not parse AML's structure: it matches the encoding at
--  every byte. A false match can only name ports the table's own bytes
--  spell out, and the grant's policy still applies: the PCI configuration
--  mechanism's ports (CF8h .. CFFh, which would bypass devmgr's PCI broker)
--  are never taken, and devmgr refuses any range a driver or devmgr holds.
--
--  Table bytes are untrusted: every read is inside Data.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.ACPI_IO_Regions with Pure, SPARK_Mode is

   type Byte_Array is array (Positive range <>) of Unsigned_8;

   Port_Space : constant := 65_536;
   --  The most ports one region (and one window) spans
   --  (CuBit.ACPI_Window_Exchange.Maximum_Window_Ports).
   Maximum_Region_Ports : constant := 255;

   --  The PCI configuration mechanism #1 ports (address CF8h, data CFCh).
   PCI_Config_First : constant := 16#CF8#;
   PCI_Config_Last  : constant := 16#CFF#;

   subtype Port_Number is Unsigned_32 range 0 .. Port_Space - 1;
   subtype Port_Count is Unsigned_32 range 1 .. Maximum_Region_Ports;

   type Port_Range is record
      First : Port_Number := 0;
      Count : Port_Count := 1;
   end record;

   function Fits (Item : Port_Range) return Boolean is
     (Item.First + Item.Count <= Port_Space);

   function Touches_PCI_Config (Item : Port_Range) return Boolean is
     (Item.First <= PCI_Config_Last and then Item.First + Item.Count > PCI_Config_First);

   --  The ranges found, in the order found (duplicates kept; the caller
   --  merges).
   Maximum_Regions : constant := 64;
   subtype Region_Count is Natural range 0 .. Maximum_Regions;
   type Range_Array is array (1 .. Maximum_Regions) of Port_Range;

   type Region_List is record
      Count   : Region_Count := 0;
      Items   : Range_Array := [others => (others => <>)];
      Dropped : Natural := 0;   --  SystemIO regions found past Maximum_Regions
      Refused : Natural := 0;   --  constant SystemIO regions the policy refused
   end record;

   function Valid (Item : Region_List) return Boolean is
     (for all K in 1 .. Item.Count => Fits (Item.Items (K)) and then not Touches_PCI_Config (Item.Items (K)));

   --  Adds the SystemIO regions of the AML matches that start at or before
   --  Data'First + Start_Limit - 1 (so a caller reading a table in
   --  overlapping chunks takes each match once).
   procedure Scan (Data : Byte_Array; Start_Limit : Natural; Into : in out Region_List)
   with Global => null,
        Pre    => Valid (Into) and then Data'Last < Positive'Last - 32,
        Post   => Valid (Into);

   --  The longest DefOpRegion encoding Scan reads from its start: a chunked
   --  reader overlaps its chunks by this much.
   Longest_Match : constant := 2 + 1 + 1 + 255 * 4 + 1 + 9 + 9;

end CuBit.ACPI_IO_Regions;
