------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK parser for AMD GPU on-chip IP Discovery TMR binary tables
--  (Linux reference: drivers/gpu/drm/amd/include/discovery.h).
--  Treats the VRAM TMR blob as untrusted input: verifies binary signature,
--  16-bit byte-sum checksums, table offsets, die counts, and IP bounds.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Radeon_GPU_IP_Discovery with SPARK_Mode, Pure is
   --  Hardware IP discovery TMR placement relative to top of VRAM:
   --    tmr_offset = (RCC_CONFIG_MEMSIZE_MiB << 20) - TMR_From_Top_Bytes
   TMR_From_Top_Bytes : constant Unsigned_64 := 65_536; -- 64 KiB
   Max_Blob_Bytes     : constant := 10_240;             -- DISCOVERY_TMR_SIZE (10 KiB)

   Binary_Signature          : constant Unsigned_32 := 16#2821_1407#;
   Discovery_Table_Signature : constant Unsigned_32 := 16#5344_5049#; -- "IPDS"

   --  Key AMD IP Hardware IDs (HWIDs from discovery.h & Chungus live probe).
   HWID_MP1     : constant Unsigned_16 := 1;   -- SMU
   HWID_MP0     : constant Unsigned_16 := 2;   -- PSP
   HWID_GC      : constant Unsigned_16 := 11;  -- GFX/Compute
   HWID_UVD     : constant Unsigned_16 := 12;  -- VCN
   HWID_MMHUB   : constant Unsigned_16 := 34;  -- MMHUB
   HWID_ATHUB   : constant Unsigned_16 := 35;  -- ATHUB
   HWID_OSSSYS  : constant Unsigned_16 := 40;  -- IH
   HWID_HDP     : constant Unsigned_16 := 41;  -- HDP
   HWID_SDMA0   : constant Unsigned_16 := 42;  -- SDMA0
   HWID_NBIF    : constant Unsigned_16 := 108; -- NBIO
   HWID_DMU     : constant Unsigned_16 := 271; -- DCN Display

   subtype Blob_Index is Natural range 0 .. Max_Blob_Bytes - 1;
   type Blob_Bytes is array (Blob_Index range <>) of Unsigned_8;

   Max_Segments : constant := 6;
   subtype Segment_Count is Natural range 0 .. Max_Segments;
   subtype Segment_Index is Natural range 0 .. Max_Segments - 1;
   type Segment_Array is array (Segment_Index) of Unsigned_32;

   Max_Entries : constant := 64;
   subtype Entry_Count is Natural range 0 .. Max_Entries;
   subtype Entry_Index is Positive range 1 .. Max_Entries;

   type IP_Record is record
      HW_ID        : Unsigned_16   := 0;
      Instance     : Unsigned_8    := 0;
      Major        : Unsigned_8    := 0;
      Minor        : Unsigned_8    := 0;
      Revision     : Unsigned_8    := 0;
      Num_Bases    : Segment_Count := 0;
      Base_Address : Segment_Array := [others => 0];
   end record;

   type IP_Array is array (Entry_Index) of IP_Record;

   type Parse_Status is
     (Parsed,
      Too_Short,
      Bad_Signature,
      Bad_Binary_Size,
      Bad_Binary_Checksum,
      Bad_Table_Bounds,
      Bad_Table_Checksum,
      Bad_IP_Table_Signature,
      Bad_Die_Bounds);

   type Discovery_Table is record
      Status          : Parse_Status := Too_Short;
      Version_Major   : Unsigned_16  := 0;
      Version_Minor   : Unsigned_16  := 0;
      Binary_Size     : Unsigned_16  := 0;
      IP_Table_Ver    : Unsigned_16  := 0;
      Num_Dies        : Unsigned_16  := 0;
      Expected_Csum   : Unsigned_16  := 0;
      Computed_Csum   : Unsigned_16  := 0;
      Count           : Entry_Count  := 0;
      Dropped         : Natural      := 0;
      Entries         : IP_Array     := [others => <>];
   end record;

   --  16-bit unsigned byte sum used by binary_header and table_info.
   function Byte_Checksum (Data : Blob_Bytes; First, Length : Natural) return Unsigned_16
     with Pre => Data'First = 0 and then
                 First <= Data'Length and then
                 Length <= Data'Length - First;

   function Parse (Data : Blob_Bytes) return Discovery_Table
     with Pre => Data'First = 0 and then Data'Length <= Max_Blob_Bytes;

   type Lookup_Result (Found : Boolean := False) is record
      case Found is
         when True  => Item : IP_Record;
         when False => null;
      end case;
   end record;

   function Find
     (Table : Discovery_Table; HW_ID : Unsigned_16; Instance : Unsigned_8 := 0)
      return Lookup_Result;

   function HW_ID_Name (HW_ID : Unsigned_16) return String;

   --  Hardware-verified fallback table for Chungus (Granite Ridge 1002:13C0:
   --  DCN 3.1.5, OSSSYS 5.2.1, NBIF 7.3.0, GC 10.3.6, MMHUB 2.4.1, MP0/MP1 13.0.5).
   function Default_Granite_Ridge_Table return Discovery_Table
     with Post => Default_Granite_Ridge_Table'Result.Status = Parsed and then
                  Default_Granite_Ridge_Table'Result.Count > 0;
end Radeon_GPU_IP_Discovery;
