-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- @summary
-- Binary codec for the image's trust list ("CBTRUST1", SIGN-001).
--
-- Format (all integers little-endian):
--   magic[8]             = "CBTRUST1"
--   version              : u32 = 1
--   anchor_count         : u16 (0 .. Max_Trust_Anchors)
--   reserved             : u16 = 0
--   repeat anchor_count:
--     kind               : u8  (0=Release, 1=Organisation, 2=Device_Local,
--                               3=Host_Development, 4=Test)
--     ceiling            : u8  (0=Applications_Only, 1=Services,
--                               2=Hardware_And_System)
--     prefix_count       : u16 (0 .. Max_Prefixes_Per_Anchor)
--     der_len            : u32 (1 .. Max_Certificate_Length)
--     der[der_len]       : X.509 DER certificate bytes
--     repeat prefix_count:
--       len              : u16 (1 .. Max_Identity_Length)
--       text[len]        : ASCII identity prefix ("*" or reverse-DNS prefix)
--   revoked_keys_count   : u16 (0 .. Max_Revocations)
--   revoked_keys[count]  : sorted 48-byte SHA-384 SPKI digests
--   revoked_certs_count  : u16 (0 .. Max_Revocations)
--   revoked_certs[count] : sorted 48-byte SHA-384 DER digests
--   revoked_progs_count  : u16 (0 .. Max_Revocations)
--   revoked_progs[count] : sorted 48-byte SHA-384 payload digests
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with X509;

package CuBit.Signed_Admission.Trust_Lists with SPARK_Mode => On is
   use type Interfaces.Unsigned_8;
   use type Interfaces.Unsigned_16;

   Trust_List_Magic : constant Magic :=
     [Character'Pos ('C'), Character'Pos ('B'), Character'Pos ('T'), Character'Pos ('R'),
      Character'Pos ('U'), Character'Pos ('S'), Character'Pos ('T'), Character'Pos ('1')];

   Trust_List_Version : constant := 1;

   Max_Trust_Anchors : constant := 16;
   Max_Trust_Prefixes : constant := 64;
   Max_Trust_Revocations : constant := 64;
   Max_Trust_List_Bytes : constant := 65_536;

   subtype Trust_Anchor_Count is Natural range 0 .. Max_Trust_Anchors;
   subtype Trust_Prefix_Count is Natural range 0 .. Max_Trust_Prefixes;
   subtype Trust_Revocation_Count is Natural range 0 .. Max_Trust_Revocations;

   type Trust_Store is record
      Anchor_Count        : Trust_Anchor_Count := 0;
      Anchors             : Anchor_Array (1 .. Max_Trust_Anchors);
      Prefix_Count        : Trust_Prefix_Count := 0;
      Prefixes            : Prefix_Array (1 .. Max_Trust_Prefixes);
      Revoked_Key_Count   : Trust_Revocation_Count := 0;
      Revoked_Keys        : Digest_Array (1 .. Max_Trust_Revocations) := [others => [others => 0]];
      Revoked_Cert_Count  : Trust_Revocation_Count := 0;
      Revoked_Certs       : Digest_Array (1 .. Max_Trust_Revocations) := [others => [others => 0]];
      Revoked_Prog_Count  : Trust_Revocation_Count := 0;
      Revoked_Progs       : Digest_Array (1 .. Max_Trust_Revocations) := [others => [others => 0]];
   end record;

   type Decode_Status is
     (Decoded,
      Bad_Magic,
      Bad_Version,
      Truncated,
      Too_Many_Items,
      Invalid_Field,
      Trailing_Bytes);

   --  Decode a CBTRUST1 blob into Store (clearing previous contents).
   procedure Decode
     (Blob   : Bytes;
      Store  : out Trust_Store;
      Status : out Decode_Status)
   with Pre => Blob'First = 0 and then Blob'Length <= Max_Trust_List_Bytes;

   --  Append a single trusted anchor (e.g., an enrolled Device_Local CA) to Store.
   procedure Add_Anchor
     (Store    : in out Trust_Store;
      Kind     : Builder_Kind;
      Ceiling  : Authority_Ceiling;
      DER      : X509.Byte_Seq;
      Prefix   : Identity_Text;
      Added    : out Boolean)
   with Pre => DER'First = 0 and then DER'Length in Certificate_Length;

   --  Encode Store into CBTRUST1 format for persistence.
   procedure Encode
     (Store  : Trust_Store;
      Output : out Bytes;
      Length : out File_Index;
      OK     : out Boolean)
   with Pre => Output'First = 0 and then Output'Length <= Max_Trust_List_Bytes;

end CuBit.Signed_Admission.Trust_Lists;
