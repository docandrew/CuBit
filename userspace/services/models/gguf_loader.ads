-------------------------------------------------------------------------------
--  CuBit models.svc — Read-Only GGUF Loader into Sealed CuBit Memory Objects
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reads a .gguf file from CuBit's read-only @system/models/ scope via
--  CuBit.Filesystem_Sessions into a CuBit Memory Object (up to 1 GiB),
--  verifies its FIPS 140-3 SHA-256 digest (SPARKTLSCrypto) and SPARK-proved
--  Models.GGUF tensor bounds, then seals the mapping READ-ONLY in hardware.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Handles.Memory_Objects;
with Models;
with Models.Catalog;
with Models.GGUF;

package GGUF_Loader is
   package MO renames CuBit.Handles.Memory_Objects;

   type Load_Status is
     (Load_Ok,
      Err_Invalid_Path,
      Err_No_Filesystem,
      Err_Open_Failed,
      Err_Describe_Failed,
      Err_File_Too_Large,
      Err_Memory_Object,
      Err_Read_Failed,
      Err_Invalid_GGUF,
      Err_Seal_RO_Failed);

   type Parsed_GGUF_Access is access Models.GGUF.Parsed_GGUF;

   type Loaded_GGUF is limited record
      Mem_Obj          : MO.Memory          := MO.No_Memory;
      Use_Owned_Region : Boolean            := False;
      Owned_Bytes      : Unsigned_64        := 0;
      RO_Address       : System.Address     := System.Null_Address;
      Byte_Len         : Models.Byte_Offset := 0;
      Digest           : Models.Digest_256  := Models.Zero_Digest;
      Parsed           : Parsed_GGUF_Access := null;
      Elapsed_Ms       : Unsigned_64        := 0;
   end record;

   --  Load Name (either "file.gguf" under "@system/models/" or full
   --  "@system/models/file.gguf"), verify SHA-256 + SPARK GGUF bounds,
   --  and seal the backing pages READ-ONLY in hardware page tables.
   --  Files <= 1 GiB use a CuBit Memory_Object; files > 1 GiB seamlessly
   --  use CuBit.Owned_Reservations (no 1 GiB cap) sealed Read_Only.
   --  Per_Chunk_Budget_Ms = 0 disables the per-chunk FS wait timeout.
   procedure Load_From_FS
     (Name                : String;
      Per_Chunk_Budget_Ms : Natural := 0;
      Item                : in out Loaded_GGUF;
      Status              : out Load_Status);

   procedure Release (Item : in out Loaded_GGUF);

   --  Probe @system/models/ once (via a lightweight 2-page FS queue) to report
   --  which curated GGUF catalog entries are actually present on disk.
   procedure Probe_Catalog_Downloaded
     (Downloaded : out Models.Catalog.Downloaded_Map;
      Budget_Ms  : Natural := 3_000);

   type Fetch_Status_Snapshot is record
      Free_Disk_MiB  : Natural := 0;
      Free_Valid     : Boolean := False;
      Stage          : String (1 .. 24) := [others => ' '];
      Stage_Len      : Natural := 0;
      Model_Id       : String (1 .. 96) := [others => ' '];
      Model_Len      : Natural := 0;
      Pct            : Natural := 0;
      Done_MiB       : Natural := 0;
      Total_MiB      : Natural := 0;
      Detail         : String (1 .. 128) := [others => ' '];
      Detail_Len     : Natural := 0;
   end record;

   --  Lightweight read-only probe of @system/models/ volume free space
   --  (Volume.Description.V1) and @system/models/.fetch-progress (if present).
   procedure Probe_Storage_And_Fetch
     (Snap      : out Fetch_Status_Snapshot;
      Budget_Ms : Natural := 800);

   function Digest_Prefix_Hex (D : Models.Digest_256) return String;

end GGUF_Loader;
