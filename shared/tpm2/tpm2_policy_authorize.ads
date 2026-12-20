------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK upgrade-safe TPM 2.0 PolicyAuthorize PCR-11 FDE sealing policy
--  and signed Policy_Approval_Record codec/verifier (BOOT-001.10).
--
--  @description
--  Allows @system FDE / vault root keys sealed to a single Authority public
--  key (Slot_TPM_Boot) to unseal seamlessly across signed OS generation and
--  kernel hot-swap upgrades (each with a new PCR 11 digest) without ever
--  re-sealing the FDE key, while refusing fail-closed on any tampered ESP,
--  unapproved PCR 11 value, forged signature, or SVN downgrade.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl;
with TPM2_Protocol;

package TPM2_Policy_Authorize with SPARK_Mode => On is

   Approval_Magic   : constant Unsigned_64 := 16#4342_5450_4D50_3031#; --  "CBTPMP01"
   Approval_Version : constant Unsigned_16 := 1;
   --  FIPS 186-5 approved signature algorithms (crypto-agile, SEC-029.4).
   Alg_Ed25519      : constant Unsigned_16 := 1; --  FIPS 186-5 Ed25519
   Alg_ECDSA_P256   : constant Unsigned_16 := 2; --  FIPS 186-5 ECDSA P-256 (TPM2 native)
   Alg_ECDSA_P384   : constant Unsigned_16 := 3; --  FIPS 186-5 ECDSA P-384 (CNSA preferred)
   Record_Bytes     : constant := 128;           --  Ed25519 / ECDSA P-256 (64B sig)
   Record_V2_Bytes  : constant := 160;           --  ECDSA P-384 (96B sig = R48 || S48)

   Domain_Prefix : constant String (1 .. 30) :=
     "CuBit-TPM2-PolicyAuthorize-v1" & ASCII.NUL;

   subtype Record_Buffer    is TPM2_Protocol.Byte_Array (0 .. Record_Bytes - 1);
   subtype Record_V2_Buffer is TPM2_Protocol.Byte_Array (0 .. Record_V2_Bytes - 1);
   subtype Bytes_96         is SPARKNaCl.Byte_Seq (0 .. 95);

   type Policy_Approval_Record is record
      Valid                 : Boolean                := False;
      Algorithm             : Unsigned_16            := Alg_Ed25519;
      PCR                   : TPM2_Protocol.PCR_Index := 11;
      Min_SVN               : Unsigned_32            := 0;
      Authority_Key_ID      : Unsigned_64            := 0;
      Approved_PCR11_SHA256 : TPM2_Protocol.Bytes_32 := [others => 0];
      Signature             : SPARKNaCl.Bytes_64     := [others => 0];
      Signature_P384        : Bytes_96               := [others => 0];
   end record;

   type Unseal_Verdict is
     (Allow_Unseal,
      Refuse_No_TPM,
      Refuse_Invalid_Approval,
      Refuse_PCR_Mismatch,
      Refuse_SVN_Rollback);

   --  Constant-time 32-byte SHA-256 equality check.
   function Digests_Equal (A, B : TPM2_Protocol.Bytes_32) return Boolean
   with Post => Digests_Equal'Result = (for all I in 0 .. 31 => A (I) = B (I));

   --  Encode/Decode fixed 128-byte (Ed25519 / ECDSA P-256) and 160-byte
   --  (ECDSA P-384) CBTPMP01 wire records.
   procedure Encode_Approval
     (Rec : Policy_Approval_Record;
      Buf : out Record_Buffer);

   procedure Decode_Approval
     (Buf : Record_Buffer;
      Rec : out Policy_Approval_Record);

   procedure Encode_Approval_P384
     (Rec : Policy_Approval_Record;
      Buf : out Record_V2_Buffer);

   procedure Decode_Approval_P384
     (Buf : Record_V2_Buffer;
      Rec : out Policy_Approval_Record);

   --  Build the 70-byte domain-separated message signed by the Authority key:
   --    "CuBit-TPM2-PolicyAuthorize-v1\0" || LE32(PCR) || LE32(Min_SVN) || Approved_PCR11_SHA256
   subtype Signed_Message_Bytes is SPARKNaCl.Byte_Seq (0 .. 69);

   procedure Build_Signing_Message
     (PCR                   : TPM2_Protocol.PCR_Index;
      Min_SVN               : Unsigned_32;
      Approved_PCR11_SHA256 : TPM2_Protocol.Bytes_32;
      Msg                   : out Signed_Message_Bytes);

   --  Verify FIPS 186-5 Ed25519 signature over Policy_Approval_Record.
   function Verify_Approval_Ed25519
     (Rec              : Policy_Approval_Record;
      Authority_PK     : SPARKNaCl.Bytes_32;
      Authority_Key_ID : Unsigned_64) return Boolean;

   --  SPARK-proved fail-closed PolicyAuthorize FDE unseal gate.
   function Evaluate_Policy_Unseal
     (TPM_Present    : Boolean;
      Approval_Valid : Boolean;
      Live_PCR11     : TPM2_Protocol.Bytes_32;
      Approved_PCR11 : TPM2_Protocol.Bytes_32;
      Live_Min_SVN   : Unsigned_32;
      Approved_SVN   : Unsigned_32) return Unseal_Verdict
   with Post =>
     (Evaluate_Policy_Unseal'Result = Allow_Unseal) =
       (TPM_Present
        and then Approval_Valid
        and then (for all I in 0 .. 31 => Live_PCR11 (I) = Approved_PCR11 (I))
        and then Approved_SVN >= Live_Min_SVN);

end TPM2_Policy_Authorize;
