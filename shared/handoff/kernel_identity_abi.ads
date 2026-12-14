------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  First-class versioned identity & ELF note contract for com.cubit-os.kernel
--  (Kernel_Identity_ABI, docs/hot-swap-kernel.md).
--
--  @description
--  Pure SPARK contract defining:
--    * Canonical package identity ("com.cubit-os.kernel") and semantic version
--    * Fixed 128-byte binary payload carried in ELF section .note.cubit.hotswap
--    * Pure bounded ELF64 note locator (Parse_From_ELF) for offline tools,
--      snapshots.svc, cubit-boot, and in-kernel Stage_Raw_ELF admission
--    * Proved upgrade compatibility gate (Compatible_For_Upgrade)
--    * 64-bit packed word helpers shared with System_Publications.Facts_Page
--      and CAP_KERNEL_UPGRADE replies.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Kernel_Identity_ABI with SPARK_Mode, Pure is

   Canonical_Package_ID : constant String := "com.cubit-os.kernel";

   --  "CBKRNL01" little-endian note payload magic
   Note_Magic : constant Unsigned_64 := 16#4342_4B52_4E4C_3031#;
   --  ELF64 Nhdr n_type = "CBK1"
   Note_Type  : constant Unsigned_32 := 16#4342_4B31#;
   --  ELF64 Nhdr n_name = "CUBIT\0" (6 bytes, 8-byte aligned in ELF note)
   Note_Name_Len     : constant := 6;
   Note_Name_Aligned : constant := 8;
   Note_Header_Bytes : constant := 12 + Note_Name_Aligned; -- 20 bytes
   Note_Payload_Bytes : constant := 128;
   Note_Total_Bytes   : constant := Note_Header_Bytes + Note_Payload_Bytes; -- 148 B

   Format_Version_V1 : constant Unsigned_16 := 1;

   Max_Package_ID_Len : constant := 31;
   Commit_Hex_Len     : constant := 16;
   Source_Hash_Len    : constant := 32;

   subtype Byte_Index is Natural range 0 .. Natural'Last - 1;
   type Byte_Array is array (Byte_Index range <>) of Unsigned_8;
   subtype Payload_Bytes is Byte_Array (0 .. Note_Payload_Bytes - 1);
   subtype Note_Bytes is Byte_Array (0 .. Note_Total_Bytes - 1);

   type Kernel_Version is record
      Major : Unsigned_16 := 0;
      Minor : Unsigned_16 := 0;
      Patch : Unsigned_16 := 0;
   end record;

   type Kernel_Identity is record
      Format_Version     : Unsigned_16 := Format_Version_V1;
      Version            : Kernel_Version := (0, 0, 0);
      Handoff_ABI_Major  : Unsigned_16 := 1;
      Handoff_ABI_Minor  : Unsigned_16 := 0;
      Min_From_ABI_Major : Unsigned_16 := 1;
      Flags              : Unsigned_16 := 0;
      Security_Version   : Unsigned_32 := 0;
      Package_ID_Len     : Natural range 0 .. Max_Package_ID_Len := 0;
      Package_ID_Text    : String (1 .. Max_Package_ID_Len) := [others => ' '];
      Commit_Hex         : String (1 .. Commit_Hex_Len) := [others => '0'];
      Source_Hash_Hex    : String (1 .. Source_Hash_Len) := [others => '0'];
   end record;

   Empty_Identity : constant Kernel_Identity := (others => <>);

   --  Pack/unpack semantic version into one 64-bit word:
   --    bits 47..32 = Major, bits 31..16 = Minor, bits 15..0 = Patch
   function Pack_Version (V : Kernel_Version) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (V.Major), 32)
      or Shift_Left (Unsigned_64 (V.Minor), 16)
      or Unsigned_64 (V.Patch));

   function Unpack_Version (Word : Unsigned_64) return Kernel_Version is
     ((Major => Unsigned_16 (Shift_Right (Word, 32) and 16#FFFF#),
       Minor => Unsigned_16 (Shift_Right (Word, 16) and 16#FFFF#),
       Patch => Unsigned_16 (Word and 16#FFFF#)));

   function Pack_ABI (Major, Minor : Unsigned_16) return Unsigned_64 is
     (Shift_Left (Unsigned_64 (Major), 16) or Unsigned_64 (Minor));

   --  Pack 8 ASCII characters (1-indexed slice) into one little-endian U64.
   function Pack_ASCII_8 (Text : String; First : Positive) return Unsigned_64
     with Pre => First >= Text'First;

   function Make_Identity
     (Major, Minor, Patch : Unsigned_16;
      ABI_Major, ABI_Minor : Unsigned_16;
      Min_From_ABI_Major   : Unsigned_16;
      Commit_Str           : String;
      Source_Hash_Str      : String;
      Package_ID           : String := Canonical_Package_ID;
      Flags                : Unsigned_16 := 0;
      Security_Version     : Unsigned_32 := 0) return Kernel_Identity;

   function Is_Canonical_Kernel (Id : Kernel_Identity) return Boolean is
     (Id.Format_Version = Format_Version_V1
      and then Id.Package_ID_Len = Canonical_Package_ID'Length
      and then Id.Package_ID_Text (1 .. Canonical_Package_ID'Length) = Canonical_Package_ID);

   --  BOOT-001.9: Hardware anti-rollback Security Version Number check.
   function SVN_Satisfied
     (Candidate : Kernel_Identity;
      Min_SVN   : Unsigned_32) return Boolean
   is (Candidate.Security_Version >= Min_SVN);

   --  Upgrade compatibility rule: candidate must identify as
   --  "com.cubit-os.kernel", accept the running kernel's handoff ABI major,
   --  and satisfy the active monotonic Security Version Number floor Min_SVN.
   function Compatible_For_Upgrade
     (Running   : Kernel_Identity;
      Candidate : Kernel_Identity;
      Min_SVN   : Unsigned_32 := 0) return Boolean
   is
     (Is_Canonical_Kernel (Candidate)
      and then Candidate.Handoff_ABI_Major = Running.Handoff_ABI_Major
      and then Candidate.Min_From_ABI_Major <= Running.Handoff_ABI_Major
      and then SVN_Satisfied (Candidate, Min_SVN));

   --  Pure fixed-layout 128-byte payload codec.
   procedure Encode_Payload
     (Id  : Kernel_Identity;
      Buf : out Payload_Bytes);

   procedure Decode_Payload
     (Buf : Payload_Bytes;
      Id  : out Kernel_Identity;
      OK  : out Boolean);

   --  Encode complete 148-byte ELF64 note (Nhdr + "CUBIT\0\0\0" + Payload).
   procedure Encode_ELF_Note
     (Id   : Kernel_Identity;
      Note : out Note_Bytes);

   --  Pure bounded scan of a raw ELF64 image buffer for .note.cubit.hotswap.
   --  Walks PT_LOAD / PT_NOTE program headers without heap or unchecked access.
   procedure Find_In_ELF
     (ELF   : Byte_Array;
      Id    : out Kernel_Identity;
      Found : out Boolean)
     with Pre => ELF'First = 0;

end Kernel_Identity_ABI;
