------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Versioned, pointer-free stateful service handoff capsule ABI and
--  quiesce/adopt/rollback state machine (HOTSWAP-001.3 .. HOTSWAP-001.6).
--
--  @description
--  Pure SPARK wire contract shared by stateful userspace services
--  (filesystem.svc, nvme.svc, desktop.svc, netmgr.svc, secrets.svc,
--  procmgr.svc) when transferring live state across a hot-swap through a
--  sealed Memory_Object capability mediated by procmgr.
--
--  Every capsule is authenticated with FIPS 180-4 SHA-384 (Digest_Alg_SHA384)
--  computed over the canonical header (with the 48-byte digest slot zeroed),
--  the section directory, and all section payloads. Zero virtual addresses
--  cross this boundary.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Service_Handoff_ABI with SPARK_Mode, Pure is

   ---------------------------------------------------------------------------
   --  Magic, Versioning, Bounds & Crypto Agility Constants
   ---------------------------------------------------------------------------
   --  "CBSHND01" in big-endian ASCII
   Capsule_Magic : constant Unsigned_64 := 16#4342_5348_4E44_3031#;

   ABI_Major : constant Unsigned_16 := 1;
   ABI_Minor : constant Unsigned_16 := 0;

   Header_Bytes        : constant := 128;
   Section_Entry_Bytes : constant := 24;
   Digest_Bytes_Length : constant := 48; --  FIPS 180-4 SHA-384

   Max_Sections      : constant := 32;
   Max_Capsule_Bytes : constant := 16 * 1024 * 1024; --  16 MiB ceiling

   subtype Byte_Index is Natural range 0 .. Max_Capsule_Bytes - 1;
   subtype Byte_Count is Natural range 0 .. Max_Capsule_Bytes;
   type Byte_Buffer is array (Byte_Index range <>) of Unsigned_8;

   subtype Digest_Index is Natural range 0 .. Digest_Bytes_Length - 1;
   type Digest_Bytes is array (Digest_Index) of Unsigned_8;
   Zero_Digest : constant Digest_Bytes := [others => 0];

   --  Digest slot spans header bytes [64 .. 111].
   Digest_Field_Offset : constant := 64;
   Digest_Field_End    : constant := 111;

   --  Crypto-agile digest algorithm identifiers (FIPS 140-3 approved defaults).
   Digest_Alg_SHA384 : constant Unsigned_32 := 2;

   --  Service kind identifiers carried in Capsule_Header.Service_Kind.
   subtype Service_Kind_Code is Unsigned_32;
   Service_Filesystem    : constant Service_Kind_Code := 1;
   Service_NVMe          : constant Service_Kind_Code := 2;
   Service_Desktop       : constant Service_Kind_Code := 3;
   Service_Netmgr        : constant Service_Kind_Code := 4;
   Service_Secrets       : constant Service_Kind_Code := 5;
   Service_Procmgr       : constant Service_Kind_Code := 6;
   Service_TLS           : constant Service_Kind_Code := 7;
   Service_Devmgr        : constant Service_Kind_Code := 8;
   Service_Block_Generic : constant Service_Kind_Code := 9;
   Service_Display       : constant Service_Kind_Code := 10;
   Service_Wifi          : constant Service_Kind_Code := 11;

   function Is_Known_Service (Kind : Service_Kind_Code) return Boolean is
     (Kind in Service_Filesystem .. Service_Wifi);

   --  Section_Entry.Flags bits
   Section_Flag_Mandatory : constant Unsigned_16 := 16#0001#;

   ---------------------------------------------------------------------------
   --  Shared Service Handoff IPC Labels (System-domain / procmgr gated)
   ---------------------------------------------------------------------------
   --  Predecessor: quiesce, flush durable state, serialize into a sealed
   --  Memory_Object, enter Quiesced_Standby, and reply with the read-only
   --  capsule handle. words (0) = handoff generation; reply words (0) = total
   --  bytes, words (1) = external endpoint count to export.
   Op_Handoff_Export           : constant Unsigned_32 := 16#0F50#;
   --  Predecessor: export external device/peer endpoints in batches of up to 4.
   --  words (0) = starting endpoint index; reply words (0) = count transferred.
   Op_Handoff_Export_Endpoints : constant Unsigned_32 := 16#0F51#;
   --  Successor: adopt external device/peer endpoints before Op_Handoff_Adopt.
   --  words (0) = starting endpoint index, words (1) = count offered.
   Op_Handoff_Adopt_Endpoints  : constant Unsigned_32 := 16#0F52#;
   --  Successor: receive read-only sealed Memory_Object capsule, verify SHA-384
   --  and section schemas, restore state, and reply REPLY_OK (or REPLY_ERR).
   --  words (0) = total capsule bytes, words (1) = expected generation.
   Op_Handoff_Adopt            : constant Unsigned_32 := 16#0F53#;
   --  Predecessor rollback: leave Quiesced_Standby and resume normal service.
   Op_Handoff_Resume           : constant Unsigned_32 := 16#0F54#;
   --  Predecessor commit: cutover succeeded; release standby state and exit.
   Op_Handoff_Commit           : constant Unsigned_32 := 16#0F55#;

   ---------------------------------------------------------------------------
   --  Capsule Header & Section Directory
   ---------------------------------------------------------------------------
   type Capsule_Header is record
      Magic         : Unsigned_64 := Capsule_Magic;
      ABI_Major_Ver : Unsigned_16 := ABI_Major;
      ABI_Minor_Ver : Unsigned_16 := ABI_Minor;
      Service_Kind  : Service_Kind_Code := Service_Filesystem;
      Digest_Alg    : Unsigned_32 := Digest_Alg_SHA384;
      Flags         : Unsigned_32 := 0;
      Generation    : Unsigned_64 := 0;
      Total_Bytes   : Unsigned_64 := Header_Bytes;
      Section_Count : Unsigned_32 := 0;
      Dir_Offset    : Unsigned_32 := Header_Bytes;
      Source_PID    : Unsigned_64 := 0;
      Timestamp_Ms  : Unsigned_64 := 0;
      Digest        : Digest_Bytes := Zero_Digest;
   end record;

   type Section_Entry is record
      Kind    : Unsigned_32 := 0;
      Version : Unsigned_16 := 1;
      Flags   : Unsigned_16 := 0;
      Offset  : Unsigned_64 := 0;
      Length  : Unsigned_64 := 0;
   end record;

   subtype Section_Slot is Natural range 0 .. Max_Sections - 1;
   type Section_Directory is array (Section_Slot) of Section_Entry;

   type Decode_Status is
     (Status_OK,
      Status_Too_Short,
      Status_Bad_Magic,
      Status_Bad_Version,
      Status_Unknown_Service,
      Status_Unsupported_Digest,
      Status_Nonzero_Reserved,
      Status_Bad_Total_Size,
      Status_Too_Many_Sections,
      Status_Bad_Directory,
      Status_Section_Out_Of_Bounds,
      Status_Section_Unaligned,
      Status_Section_Overlap,
      Status_Digest_Mismatch);

   ---------------------------------------------------------------------------
   --  Little-Endian Wire Helpers
   ---------------------------------------------------------------------------
   function Read_LE16 (Buf : Byte_Buffer; Off : Byte_Index) return Unsigned_16
     with Pre => Off in Buf'Range and then Buf'Last - Off >= 1;

   function Read_LE32 (Buf : Byte_Buffer; Off : Byte_Index) return Unsigned_32
     with Pre => Off in Buf'Range and then Buf'Last - Off >= 3;

   function Read_LE64 (Buf : Byte_Buffer; Off : Byte_Index) return Unsigned_64
     with Pre => Off in Buf'Range and then Buf'Last - Off >= 7;

   procedure Write_LE16 (Buf : in out Byte_Buffer; Off : Byte_Index; Val : Unsigned_16)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= 1;

   procedure Write_LE32 (Buf : in out Byte_Buffer; Off : Byte_Index; Val : Unsigned_32)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= 3;

   procedure Write_LE64 (Buf : in out Byte_Buffer; Off : Byte_Index; Val : Unsigned_64)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= 7;

   --  Constant-time 48-byte digest equality check (no early-exit timing leak).
   function Digests_Equal (A, B : Digest_Bytes) return Boolean
     with Post => Digests_Equal'Result = (for all I in Digest_Index => A (I) = B (I));

   ---------------------------------------------------------------------------
   --  Header & Directory Codecs and Validation
   ---------------------------------------------------------------------------
   function Directory_End (Section_Count : Unsigned_32) return Unsigned_64 is
     (Unsigned_64 (Header_Bytes) + Unsigned_64 (Section_Count) * Unsigned_64 (Section_Entry_Bytes))
     with Pre => Section_Count <= Max_Sections;

   function Header_Valid (H : Capsule_Header; Buffer_Bytes : Byte_Count) return Boolean is
     (H.Magic = Capsule_Magic
      and then H.ABI_Major_Ver = ABI_Major
      and then Is_Known_Service (H.Service_Kind)
      and then H.Digest_Alg = Digest_Alg_SHA384
      and then H.Dir_Offset = Header_Bytes
      and then H.Section_Count <= Max_Sections
      and then Buffer_Bytes >= Header_Bytes + Natural (H.Section_Count) * Section_Entry_Bytes
      and then H.Total_Bytes >= Directory_End (H.Section_Count)
      and then H.Total_Bytes <= Unsigned_64 (Buffer_Bytes));

   procedure Encode_Header
     (Buf    : in out Byte_Buffer;
      Header : Capsule_Header)
     with Pre => Buf'First = 0 and then Buf'Length >= Header_Bytes;

   procedure Decode_Header
     (Buf    : Byte_Buffer;
      Header : out Capsule_Header;
      Status : out Decode_Status)
     with Pre  => Buf'First = 0,
          Post => (if Status = Status_OK then
                     Buf'Length >= Header_Bytes
                     and then Header_Valid (Header, Buf'Length));

   procedure Encode_Section_Entry
     (Buf   : in out Byte_Buffer;
      Index : Section_Slot;
      Item  : Section_Entry)
     with Pre => Buf'First = 0
                 and then Header_Bytes + (Index + 1) * Section_Entry_Bytes <= Buf'Length;

   procedure Decode_And_Validate_Directory
     (Buf    : Byte_Buffer;
      Header : Capsule_Header;
      Dir    : out Section_Directory;
      Status : out Decode_Status)
     with Pre  => Buf'First = 0 and then Header_Valid (Header, Buf'Length),
          Post => (if Status = Status_OK then
                     (for all I in 0 .. Natural (Header.Section_Count) - 1 =>
                        Dir (I).Offset >= Directory_End (Header.Section_Count)
                        and then Dir (I).Offset <= Header.Total_Bytes
                        and then Dir (I).Length <= Header.Total_Bytes
                        and then Dir (I).Offset + Dir (I).Length <= Header.Total_Bytes
                        and then (Dir (I).Offset mod 8) = 0));

   ---------------------------------------------------------------------------
   --  Stateful Service Handoff Lifecycle FSM (Predecessor & Successor)
   ---------------------------------------------------------------------------
   --  Proves that:
   --    1. Mutating client requests are never admitted once Quiesced_Standby.
   --    2. Rollback (Resume) always returns Quiesced_Standby -> Running.
   --    3. Committed is terminal (no accidental resumption after cutover).
   type Handoff_Phase is
     (Phase_Running,
      Phase_Quiesced_Standby,
      Phase_Committed);

   function Admits_Mutations (Phase : Handoff_Phase) return Boolean is
     (Phase = Phase_Running);

   procedure Enter_Quiesced_Standby
     (Phase : in out Handoff_Phase;
      OK    : out Boolean)
     with Post =>
       (if Phase'Old = Phase_Running then
          OK and then Phase = Phase_Quiesced_Standby
          and then not Admits_Mutations (Phase)
        else
          not OK and then Phase = Phase'Old);

   procedure Resume_From_Standby
     (Phase : in out Handoff_Phase;
      OK    : out Boolean)
     with Post =>
       (if Phase'Old = Phase_Quiesced_Standby then
          OK and then Phase = Phase_Running
          and then Admits_Mutations (Phase)
        else
          not OK and then Phase = Phase'Old);

   procedure Commit_Cutover
     (Phase : in out Handoff_Phase;
      OK    : out Boolean)
     with Post =>
       (if Phase'Old = Phase_Quiesced_Standby then
          OK and then Phase = Phase_Committed
          and then not Admits_Mutations (Phase)
        else
          not OK and then Phase = Phase'Old);

end Service_Handoff_ABI;
