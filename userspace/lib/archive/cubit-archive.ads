------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Unified hardened pure-Ada Archive Library (APP-010.8):
--  TAR, TAR.GZ (GZIP + DEFLATE), ZIP (Store + DEFLATE), and Zstandard
--  (.zst / .tar.zst, RFC 8878) inspection, verification, safe extraction,
--  and creation.
--
--  @description
--  Reuses CuBit's SPARK-proved Tar_Archives (path confinement, ustar/pax/GNU
--  long names, entry/byte ceilings) and SPARK-proved Inflate_Streams (RFC 1951
--  raw DEFLATE) to protect against zip-slip path traversal, symlink escapes,
--  malformed headers, and zip-bomb resource exhaustion.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package CuBit.Archive is
   subtype Byte is Interfaces.Unsigned_8;
   type Byte_Array is array (Positive range <>) of Byte;

   MAX_ENTRIES      : constant := 256;
   MAX_PATH_LEN     : constant := 256;
   MAX_PREVIEW_LEN  : constant := 512;

   type Archive_Format is
     (Fmt_Unknown,
      Fmt_TAR,
      Fmt_TAR_GZ,
      Fmt_ZIP,
      Fmt_ZST,
      Fmt_TAR_ZST);

   type Compression_Method is
     (Method_Store,
      Method_Deflate,
      Method_Zstd_Raw,
      Method_Zstd_RLE,
      Method_Zstd_Compressed,
      Method_Unknown);

   type Entry_Safety is
     (Safe_OK,
      Blocked_Traversal,
      Skipped_Special,
      Blocked_Zip_Bomb,
      Bad_Checksum);

   type Entry_Kind is (Kind_File, Kind_Directory, Kind_Special);

   type Safety_Policy is record
      Block_Traversal  : Boolean := True;
      Skip_Specials    : Boolean := True;
      Verify_Checksums : Boolean := True;
      Max_Entries      : Positive := CuBit.Archive.MAX_ENTRIES;
      Max_Total_Bytes  : Interfaces.Unsigned_64 := 134_217_728;
   end record;

   type Archive_Entry is record
      Active            : Boolean := False;
      Path              : String (1 .. MAX_PATH_LEN) := [others => ' '];
      Path_Len          : Natural := 0;
      Kind              : Entry_Kind := Kind_File;
      Method            : Compression_Method := Method_Store;
      Safety            : Entry_Safety := Safe_OK;
      Uncompressed_Size : Interfaces.Unsigned_64 := 0;
      Compressed_Size   : Interfaces.Unsigned_64 := 0;
      CRC32             : Interfaces.Unsigned_32 := 0;
      CRC_Verified      : Boolean := False;
      Mode_Octal        : Interfaces.Unsigned_32 := 8#644#;
      Data_Offset       : Natural := 0; -- offset in source/unwrapped buffer
      Preview           : String (1 .. MAX_PREVIEW_LEN) := [others => ' '];
      Preview_Len       : Natural := 0;
      Is_Text_Preview   : Boolean := False;
   end record;

   type Entry_Array is array (1 .. MAX_ENTRIES) of Archive_Entry;

   type Archive_Index is record
      Format            : Archive_Format := Fmt_Unknown;
      Entry_Count       : Natural := 0;
      File_Count        : Natural := 0;
      Dir_Count         : Natural := 0;
      Blocked_Count     : Natural := 0;
      Skipped_Count     : Natural := 0;
      Verified_Count    : Natural := 0;
      Total_Uncompressed : Interfaces.Unsigned_64 := 0;
      Total_Compressed   : Interfaces.Unsigned_64 := 0;
      Zip_Bomb_Tripped  : Boolean := False;
      Entries           : Entry_Array;
   end record;

   type Input_File is record
      Path     : String (1 .. MAX_PATH_LEN) := [others => ' '];
      Path_Len : Natural := 0;
      Is_Dir   : Boolean := False;
      Mode     : Interfaces.Unsigned_32 := 8#644#;
      Offset   : Positive := 1;
      Length   : Natural := 0;
   end record;

   type Input_File_Array is array (Positive range <>) of Input_File;

   --  IEEE 802.3 CRC-32 (used by ZIP and GZIP)
   function Compute_CRC32 (Data : Byte_Array) return Interfaces.Unsigned_32;

   --  Validate path using SPARK-proved Tar_Archives.Confined
   function Is_Path_Safe (Path : String) return Boolean;

   --  Magic-byte format detection
   function Detect_Format (Data : Byte_Array) return Archive_Format;

   --  Human-readable labels
   function Format_Name (F : Archive_Format) return String;
   function Method_Name (M : Compression_Method) return String;
   function Safety_Label (S : Entry_Safety) return String;
   function Entry_Path (E : Archive_Entry) return String;
   function Entry_Preview (E : Archive_Entry) return String;

   --  Inspect an archive buffer into an Archive_Index without writing to disk.
   --  Safe entries get CRC verification & small text quick previews populated;
   --  unsafe paths (../, /abs, \, control bytes) are recorded as Blocked_Traversal.
   procedure Inspect_Archive
     (Data   : Byte_Array;
      Policy : Safety_Policy;
      Index  : out Archive_Index;
      Ok     : out Boolean);

   --  Safely extract a single entry by index (1 .. Index.Entry_Count) into Out_Buf.
   --  Refuses any entry whose Safety /= Safe_OK or whose path is not Confined.
   procedure Extract_Entry
     (Data        : Byte_Array;
      Policy      : Safety_Policy;
      Entry_Index : Positive;
      Out_Buf     : out Byte_Array;
      Out_Len     : out Natural;
      Status      : out Entry_Safety;
      Ok          : out Boolean);

   --  Create standard archives from an array of input descriptors + flat payload blob.
   procedure Create_TAR
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   procedure Create_TAR_GZ
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   procedure Create_ZIP
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   procedure Create_TAR_ZST
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   --  Decompress a GZIP stream (RFC 1952) using SPARK-proved Inflate_Streams
   procedure Decompress_GZIP
     (Data       : Byte_Array;
      Max_Out    : Interfaces.Unsigned_64;
      Verify_CRC : Boolean;
      Out_Buf    : out Byte_Array;
      Out_Len    : out Natural;
      CRC_Ok     : out Boolean;
      Ok         : out Boolean);

   --  Decompress an RFC 8878 Zstandard frame (Raw / RLE blocks)
   procedure Decompress_ZST
     (Data    : Byte_Array;
      Max_Out : Interfaces.Unsigned_64;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Method  : out Compression_Method;
      Ok      : out Boolean);
end CuBit.Archive;
