------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  FIPS 140-3 bare-metal cryptographic services for hot-swap kernel cutover
--  built on SPARKTLSCrypto (SHA-384, Ed25519, ECDSA P-384).
--
--  @description
--  Provides:
--    1. Streaming FIPS 180-4 SHA-384 capsule digest sealing & Phase-A
--       verification (zeroing the 48-byte Header.Digest slot in-stream).
--    2. Domain-separated FIPS 180-4 SHA-384 candidate kernel ELF hashing.
--    3. Crypto-agile FIPS 186-5 Ed25519 and ECDSA P-384 signature envelope
--       verification against enrolled trust anchor(s), ready for future
--       FIPS 204 ML-DSA / hybrid algorithm IDs.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit_Kernel_State_ABI;
with Kernel_Signature_ABI;
with SPARKNaCl;

package Kernel_Crypto with SPARK_Mode => Off is

   package KSA renames CuBit_Kernel_State_ABI;
   package KSG renames Kernel_Signature_ABI;

   type Trust_Anchor is record
      Enrolled   : Boolean            := False;
      Algorithm  : Unsigned_16        := KSG.Alg_None;
      Key_ID     : Unsigned_64        := 0;
      Ed25519_PK : SPARKNaCl.Bytes_32 := [others => 0];
   end record;

   Empty_Anchor : constant Trust_Anchor := (others => <>);

   --  Compute Key_ID = little-endian first 8 bytes of SHA-384(Pubkey_Bytes).
   function Compute_Key_ID (Pubkey : SPARKNaCl.Byte_Seq) return Unsigned_64;

   --  Stream FIPS 180-4 SHA-384 over [Capsule_Addr .. Capsule_Addr + Total_Bytes - 1]
   --  with Header.Digest (offsets 152 .. 199) treated as zero bytes.
   function Compute_Capsule_SHA384
     (Capsule_Addr : System.Address;
      Total_Bytes  : Unsigned_64) return KSA.Digest_Bytes;

   --  Compute FIPS 180-4 SHA-384(Domain_Separator || SHA-384(ELF_Bytes)).
   function Compute_ELF_SHA384
     (ELF_Addr  : System.Address;
      ELF_Bytes : Unsigned_64) return KSG.SHA384_Digest;

   --  Verify a Kernel_Signature_ABI envelope over (ELF_Addr, ELF_Bytes)
   --  against Anchor using SPARKTLSCrypto.Ed25519 (FIPS 186-5, stack-safe
   --  for the 16 KiB kernel stack; crypto-agile envelope also defines P-384
   --  and FIPS 204 ML-DSA slots for future/userspace verification).
   function Verify_ELF_Signature
     (ELF_Addr     : System.Address;
      ELF_Bytes    : Unsigned_64;
      Env_Addr     : System.Address;
      Env_Bytes    : Unsigned_64;
      Anchor       : Trust_Anchor;
      Verified_Alg : out Unsigned_16) return Boolean;

   --  Global enrolled kernel upgrade trust anchor (populated from build-time
   --  policy or bootloader handoff; when Enrolled = True, Stage_Raw_ELF
   --  fails closed on missing or invalid signatures).
   function Has_Trust_Anchor return Boolean;
   function Current_Anchor return Trust_Anchor;

   procedure Enroll_Ed25519_Anchor (PK : SPARKNaCl.Bytes_32);
   procedure Clear_Trust_Anchor;

end Kernel_Crypto;
