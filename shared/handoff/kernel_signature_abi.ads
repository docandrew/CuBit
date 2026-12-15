------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Crypto-agile FIPS 140-3 kernel hot-swap signature envelope contract
--  (Kernel_Signature_ABI, docs/hot-swap-kernel.md Slice 5).
--
--  @description
--  Pure SPARK fixed-header binary envelope for authenticating candidate
--  com.cubit-os.kernel ELF images during Stage_Raw_ELF / CAP_KERNEL_UPGRADE.
--  Supports FIPS 186-5 Ed25519 and ECDSA P-384 over domain-separated
--  FIPS 180-4 SHA-384 digests today, with reserved algorithm slots and
--  envelope capacity (up to 5 KiB) for FIPS 204 ML-DSA-65/87 and hybrid
--  classical+PQC signatures without changing the wire format.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Kernel_Signature_ABI with SPARK_Mode, Pure is

   --  "CBSIG001" little-endian envelope magic
   Signature_Magic   : constant Unsigned_64 := 16#4342_5349_4730_3031#;
   Format_Version_V1 : constant Unsigned_16 := 1;

   --  Domain separation prefix hashed ahead of the raw ELF SHA-384 digest:
   --    H = SHA-384 (Domain_Separator || SHA-384 (ELF_Bytes))
   --  For Ed25519, the signed message is (Domain_Separator || H) (72 bytes).
   --  For ECDSA P-384, the signed 48-byte hash is H directly.
   Domain_Separator : constant String (1 .. 24) :=
     "CuBit-Kernel-HotSwap-v1" & ASCII.NUL;

   Digest_Bytes          : constant := 48;    --  FIPS 180-4 SHA-384
   Header_Bytes          : constant := 128;
   Max_Signature_Bytes   : constant := 4992;  --  Fits ML-DSA-87 (4627 B) + hybrid
   Max_Envelope_Bytes    : constant := Header_Bytes + Max_Signature_Bytes;
   Ed25519_Pubkey_Bytes  : constant := 32;
   Ed25519_Sig_Bytes     : constant := 64;
   P384_Pubkey_Bytes        : constant := 96;    --  Uncompressed Qx (48) || Qy (48)
   P384_Sig_Bytes           : constant := 96;    --  Raw R (48) || S (48)
   ML_DSA_65_Pubkey_Bytes   : constant := 1952;  --  FIPS 204 ML-DSA-65
   ML_DSA_65_Sig_Bytes      : constant := 3309;  --  FIPS 204 ML-DSA-65
   ML_DSA_87_Pubkey_Bytes   : constant := 2592;  --  FIPS 204 ML-DSA-87
   ML_DSA_87_Sig_Bytes      : constant := 4627;  --  FIPS 204 ML-DSA-87
   Hybrid_P384_ML65_PK      : constant := P384_Pubkey_Bytes + ML_DSA_65_Pubkey_Bytes;
   Hybrid_P384_ML65_Sig     : constant := P384_Sig_Bytes + ML_DSA_65_Sig_Bytes;
   Hybrid_Ed25519_ML65_PK   : constant := Ed25519_Pubkey_Bytes + ML_DSA_65_Pubkey_Bytes;
   Hybrid_Ed25519_ML65_Sig  : constant := Ed25519_Sig_Bytes + ML_DSA_65_Sig_Bytes;

   --  Crypto-agile algorithm registry
   Alg_None                     : constant Unsigned_16 := 0;
   Alg_Ed25519                  : constant Unsigned_16 := 1;  --  FIPS 186-5
   Alg_ECDSA_P384_SHA384        : constant Unsigned_16 := 2;  --  FIPS 186-5 / CNSA
   Alg_ML_DSA_65                : constant Unsigned_16 := 3;  --  Reserved FIPS 204
   Alg_ML_DSA_87                : constant Unsigned_16 := 4;  --  Reserved FIPS 204
   Alg_Hybrid_P384_ML_DSA_65    : constant Unsigned_16 := 5;  --  Reserved PQC hybrid
   Alg_Hybrid_Ed25519_ML_DSA_65 : constant Unsigned_16 := 6;  --  Reserved PQC hybrid

   subtype Byte_Index is Natural range 0 .. Natural'Last - 1;
   type Byte_Array is array (Byte_Index range <>) of Unsigned_8;
   subtype SHA384_Digest is Byte_Array (0 .. Digest_Bytes - 1);
   subtype Sig_Buffer is Byte_Array (0 .. Max_Signature_Bytes - 1);

   type Envelope_Verdict is
     (Env_Valid,
      Env_Truncated,
      Env_Bad_Magic,
      Env_Bad_Version,
      Env_Unsupported_Alg,
      Env_Bad_Lengths,
      Env_Reserved_Nonzero);

   type Envelope_Header is record
      Format_Version   : Unsigned_16 := Format_Version_V1;
      Algorithm        : Unsigned_16 := Alg_None;
      Pubkey_Len       : Unsigned_16 := 0;
      Sig_Len          : Unsigned_16 := 0;
      Signed_ELF_Bytes : Unsigned_64 := 0;
      Key_ID           : Unsigned_64 := 0;
      ELF_SHA384       : SHA384_Digest := [others => 0];
      Signed_At_Unix   : Unsigned_64 := 0;  --  UTC Unix seconds (0 = unset)
   end record;

   function Is_Implemented_Algorithm (Alg : Unsigned_16) return Boolean is
     (Alg = Alg_Ed25519 or else Alg = Alg_ECDSA_P384_SHA384);

   function Is_PQC_Or_Hybrid (Alg : Unsigned_16) return Boolean is
     (Alg in Alg_ML_DSA_65 | Alg_ML_DSA_87 | Alg_Hybrid_P384_ML_DSA_65 | Alg_Hybrid_Ed25519_ML_DSA_65);

   function Expected_Pubkey_Len (Alg : Unsigned_16) return Unsigned_16 is
     (case Alg is
        when Alg_Ed25519                  => Ed25519_Pubkey_Bytes,
        when Alg_ECDSA_P384_SHA384        => P384_Pubkey_Bytes,
        when Alg_ML_DSA_65                => ML_DSA_65_Pubkey_Bytes,
        when Alg_ML_DSA_87                => ML_DSA_87_Pubkey_Bytes,
        when Alg_Hybrid_P384_ML_DSA_65    => Hybrid_P384_ML65_PK,
        when Alg_Hybrid_Ed25519_ML_DSA_65 => Hybrid_Ed25519_ML65_PK,
        when others                       => 0);

   function Expected_Sig_Len (Alg : Unsigned_16) return Unsigned_16 is
     (case Alg is
        when Alg_Ed25519                  => Ed25519_Sig_Bytes,
        when Alg_ECDSA_P384_SHA384        => P384_Sig_Bytes,
        when Alg_ML_DSA_65                => ML_DSA_65_Sig_Bytes,
        when Alg_ML_DSA_87                => ML_DSA_87_Sig_Bytes,
        when Alg_Hybrid_P384_ML_DSA_65    => Hybrid_P384_ML65_Sig,
        when Alg_Hybrid_Ed25519_ML_DSA_65 => Hybrid_Ed25519_ML65_Sig,
        when others                       => 0)
   with Post => Expected_Sig_Len'Result <= Max_Signature_Bytes;

   --  Constant-time 48-byte SHA-384 digest equality
   function Digests_Equal (A, B : SHA384_Digest) return Boolean;

   procedure Encode_Envelope
     (Hdr     : Envelope_Header;
      Sig     : Byte_Array;
      Out_Buf : out Byte_Array;
      Total   : out Natural;
      OK      : out Boolean)
   with Pre => Out_Buf'First = 0
               and then Out_Buf'Length >= Header_Bytes
               and then Sig'First = 0;

   procedure Decode_Envelope
     (Buf       : Byte_Array;
      Hdr       : out Envelope_Header;
      Sig_Start : out Natural;
      Sig_Len   : out Natural;
      Verdict   : out Envelope_Verdict)
   with Pre  => Buf'First = 0,
        Post => (if Verdict = Env_Valid then
                   Is_Implemented_Algorithm (Hdr.Algorithm)
                   and then Sig_Start = Header_Bytes
                   and then Sig_Len = Natural (Hdr.Sig_Len)
                   and then Sig_Len <= Max_Signature_Bytes
                   and then Header_Bytes + Sig_Len <= Buf'Length);

end Kernel_Signature_ABI;
