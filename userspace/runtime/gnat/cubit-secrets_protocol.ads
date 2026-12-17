------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  secrets.svc (SEC-022 + CTX-002.2): 3-tier encrypted Safe Deposit Box and
--  capability-scoped secret store using FIPS 140-3 AES-256-GCM + SHA-384 KDFs.
--
--  @description
--  Named secrets (including hierarchical paths like `wifi/home`, `api/openai`,
--  `zone-keys/work`, `auth/totp/alice`) are partitioned into 3 cryptographically
--  isolated tiers per Trust Domain:
--    - Tier_System (0): System TCB & local builder signing secrets (System only)
--    - Tier_Domain (1): Per-Trust-Domain workspace secrets
--    - Tier_Vault  (2): High-assurance Safe Deposit Box secrets (rate-limited
--                       unlock, multi-keyslot KEK wrap, zeroized immediately on
--                       Lock_Vault, Op_Freeze_Domain, or Op_Revoke_Domain)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Secrets_Protocol with Pure, SPARK_Mode is

   --  Registered service identity and catalog service number.
   Service_Role : constant Unsigned_64 := 38;

   Store_Operation        : constant Unsigned_32 := 16#0D21#;
   Forget_Operation       : constant Unsigned_32 := 16#0D22#;
   Status_Operation       : constant Unsigned_32 := 16#0D23#;
   Use_Operation          : constant Unsigned_32 := 16#0D24#;
   Revoke_Use_Operation   : constant Unsigned_32 := 16#0D25#;

   --  FIPS 140-3 3-tier Safe Deposit Box & multi-keyslot operations (CTX-002.2):
   --  Unlock_Vault:
   --    words = [tier (0=System, 1=Domain, 2=Vault), slot_kind (0=auto, 1..4),
   --             key_material_len, kdf_mode (1..4; 0=default PBKDF2-SHA384)];
   --    page holds passphrase or 16..256-byte hardware/recovery IKM (wiped).
   --  Lock_Vault:
   --    words = [tier (0..2, or 16#FF# = all tiers for this domain), 0, 0, 0];
   --    zeroizes in-memory secrets, wrapping key, and builder key material.
   --  Vault_Info:
   --    words = [tier (0..2), 0, 0, 0];
   --    Reply OK: [flags (bit0=persistence, bit1=locked, bit2=hw_only),
   --               slot_mask, generation, failure_count].
   --  Enroll_Slot:
   --    words = [tier (0..2), slot_kind (1..4), key_material_len, kdf_mode (1..4)];
   --    page holds new factor material (wiped); wraps active Master Key into a
   --    new KEK slot and persists atomically.
   --  Revoke_Slot:
   --    words = [tier (0..2), slot_kind (1..4), 0, 0];
   --    removes matching KEK slot unless it is the last active slot (anti-lockout).
   Unlock_Vault_Operation : constant Unsigned_32 := 16#0D26#;
   Lock_Vault_Operation   : constant Unsigned_32 := 16#0D27#;

   --  SIGN-001 slice 5 (FIPS 140-3 crypto-agile local builder signing):
   Init_Builder_Key_Operation  : constant Unsigned_32 := 16#0D28#;
   Get_Builder_Certs_Operation : constant Unsigned_32 := 16#0D29#;
   Sign_Program_Operation      : constant Unsigned_32 := 16#0D2A#;
   --  Kernel-badged authority tag for the builder administration endpoint.
   --  procmgr badges only the trusted local signing callers (desktop.svc and
   --  ccl-build) with this tag; an ordinary secrets endpoint cannot invoke
   --  Init/Get/Sign/Enroll builder operations.
   Builder_Authority_Tag       : constant Unsigned_64 := 16#5343_4252#;

   --  CTX-002.2 3-tier Safe Deposit Box inspection & multi-keyslot management:
   Vault_Info_Operation    : constant Unsigned_32 := 16#0D2B#;
   Enroll_Slot_Operation   : constant Unsigned_32 := 16#0D2C#;
   Revoke_Slot_Operation   : constant Unsigned_32 := 16#0D2D#;
   --  Write-only secret metadata listing (CTX-002.3 secrets.app):
   --    words = [tier (0..2), 0, 0, 0]; writable 4 KiB loan page receives:
   --    [count: u16 LE] { [name_len: u8][holder: u64 LE][flags: u8][name] }
   --    NEVER returns secret values (strict write-only Safe Deposit Box).
   --    Reply OK: [entry_count, bytes_written].
   List_Metadata_Operation : constant Unsigned_32 := 16#0D2E#;
   --  TRUST-001.4 scoped third-party signer enrollment (System Trust Domain ONLY):
   --    words = [prefix_len (1..64), ca_der_len (Min..Max_Certificate_Length), 0, 0]
   --    read-only 4 KiB memory loan: [prefix ASCII][ca_der X.509 DER].
   --    Validated by CuBit_Gatekeeper_Policy + SIGN-001 Anchor_Role profile;
   --    always persisted strictly with Applications_Only ceiling into
   --    @system/trust/local-builders (preserving existing anchors).
   --    Reply OK: [total_anchors, 0, 0, 0].
   Enroll_Scoped_Signer_Operation : constant Unsigned_32 := 16#0D2F#;

   --  BOOT-001.10: Upgrade-safe TPM2 PolicyAuthorize PCR-11 @system FDE unlock.
   --    Request words: [tier (Tier_System), ikm_bytes (16..256), total_len, 0]
   --    Loaned buffer: Policy_Approval_Record (128 B) || Authority_PK (32 B) || TPM_IKM
   --    Verifies signed CBTPMP01 approval against live Facts_Page PCR 11 + SVN
   --    + boot trust anchor Key_ID, then unwraps Slot_TPM_Boot (HKDF-SHA384).
   Unlock_TPM_Policy_Operation : constant Unsigned_32 := 16#0D30#;

   --  3-tier wire codes (passed in word 0 of Unlock/Lock/Info/Enroll/Revoke,
   --  and optionally word 0 of Store/Forget/Status/Use/Revoke_Use where 0
   --  defaults to Tier_System for System callers and Tier_Domain for non-System).
   Tier_Default : constant Unsigned_64 := 0;
   Tier_System  : constant Unsigned_64 := 0;
   Tier_Domain  : constant Unsigned_64 := 1;
   Tier_Vault   : constant Unsigned_64 := 2;
   Tier_All     : constant Unsigned_64 := 16#FF#;

   --  Vault_Info flags bitmask (word 0 of Vault_Info Reply_OK).
   Info_Flag_Persistence   : constant Unsigned_64 := 1;
   Info_Flag_Locked        : constant Unsigned_64 := 2;
   Info_Flag_Hardware_Only : constant Unsigned_64 := 4;

   --  Slot kind wire codes (matching Secrets_Vault.Slot_Kind).
   Slot_Kind_Auto         : constant Unsigned_64 := 0;
   Slot_Kind_Passphrase   : constant Unsigned_64 := 1;
   Slot_Kind_Hardware_Key : constant Unsigned_64 := 2;
   Slot_Kind_Recovery_Key : constant Unsigned_64 := 3;
   Slot_Kind_TPM_Boot     : constant Unsigned_64 := 4;

   --  FIPS 140-3 KDF mode wire codes (matching Secrets_Vault.KDF_Algorithm).
   KDF_Mode_Default       : constant Unsigned_64 := 0;
   KDF_Mode_PBKDF2        : constant Unsigned_64 := 1;
   KDF_Mode_HKDF          : constant Unsigned_64 := 2;
   KDF_Mode_PBKDF2_SHA384 : constant Unsigned_64 := 3;
   KDF_Mode_HKDF_SHA384   : constant Unsigned_64 := 4;

   --  Wire codes match CuBit.Signed_Admission.Suite (SIGN-001).
   type Signature_Suite is
     (Suite_Default,                  --  request only: pick service's preferred FIPS suite
      ECDSA_P384_SHA384,              --  FIPS 186-5 ECDSA P-384 + SHA-384 (SIGN-001 v1)
      ML_DSA_65_SHA384,               --  reserved: FIPS 204 ML-DSA-65 + SHA-384
      ML_DSA_87_SHA384,               --  reserved: FIPS 204 ML-DSA-87 + SHA-384
      Hybrid_ECDSA_P384_ML_DSA_87);   --  reserved: composite P-384 + ML-DSA-87 (future RFC)
   for Signature_Suite use
     (Suite_Default               => 0,
      ECDSA_P384_SHA384           => 1,
      ML_DSA_65_SHA384            => 2,
      ML_DSA_87_SHA384            => 3,
      Hybrid_ECDSA_P384_ML_DSA_87 => 4);

   type Digest_Algorithm is (Digest_Default, SHA_384, SHA_512);
   for Digest_Algorithm use (Digest_Default => 0, SHA_384 => 1, SHA_512 => 2);

   Default_Builder_Suite : constant Signature_Suite := ECDSA_P384_SHA384;

   function Suite_Name (S : Signature_Suite) return String is
     (case S is
         when Suite_Default               => "default",
         when ECDSA_P384_SHA384           => "ecdsa-p384-sha384",
         when ML_DSA_65_SHA384            => "ml-dsa-65-sha384",
         when ML_DSA_87_SHA384            => "ml-dsa-87-sha384",
         when Hybrid_ECDSA_P384_ML_DSA_87 => "hybrid-ecdsa-p384-ml-dsa-87");

   function Digest_Length_Of (D : Digest_Algorithm) return Natural is
     (case D is
         when Digest_Default | SHA_384 => 48,
         when SHA_512                  => 64);

   Maximum_Builder_Name_Bytes : constant := 32;
   Builder_Page_Bytes         : constant := 4_096;
   Digest_Bytes               : constant := 48;
   Sign_Timestamp_Offset      : constant := 64;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   type Refusal is
     (Malformed_Request, Bad_Name, Bad_Value, Not_Stored, Not_Granted, Full,
      Vault_Locked, Auth_Failed, Storage_Failed, Signing_Failed, Unsupported_Suite,
      Rate_Limited, Tier_Denied, Anti_Lockout_Denied, Slot_Full);
   for Refusal use
     (Malformed_Request   => 1,
      Bad_Name            => 2,
      Bad_Value           => 3,
      Not_Stored          => 4,
      Not_Granted         => 5,
      Full                => 6,
      Vault_Locked        => 7,
      Auth_Failed         => 8,
      Storage_Failed      => 9,
      Signing_Failed      => 10,
      Unsupported_Suite   => 11,
      Rate_Limited        => 12,
      Tier_Denied         => 13,
      Anti_Lockout_Denied => 14,
      Slot_Full           => 15);

   function Name (Value : Refusal) return String is
     (case Value is
         when Malformed_Request => "malformed request",
         when Bad_Name => "a secret name is 1 .. 64 of a-z, 0-9, '-' and single '/' separators",
         when Bad_Value => "a value is 1 .. 256 printable ASCII characters",
         when Not_Stored => "no value is stored under that name",
         when Not_Granted => "this program holds no use grant for that secret",
         when Full => "the store holds as many secrets as it can",
         when Vault_Locked => "the secret vault is locked",
         when Auth_Failed => "vault passphrase or hardware key authentication failed",
         when Storage_Failed => "vault persistence storage I/O failed",
         when Signing_Failed => "program signing failed",
         when Unsupported_Suite => "requested signature suite or digest algorithm is not supported",
         when Rate_Limited => "vault unlock is temporarily rate-limited after failed attempts",
         when Tier_Denied => "this Trust Domain cannot access the requested secret tier",
         when Anti_Lockout_Denied => "cannot remove the final unlock factor or arm hardware-only without a backup slot",
         when Slot_Full => "all 4 vault KEK slots are already enrolled");

   Maximum_Name_Bytes : constant := 64;
   Maximum_Value_Bytes : constant := 256;

   function Valid_Name_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | '0' .. '9' | '-' | '/');

   function Valid_Name (Name : String) return Boolean is
     (Name'Length in 1 .. Maximum_Name_Bytes
      and then Name (Name'First) /= '/'
      and then Name (Name'Last) /= '/'
      and then (for all C of Name => Valid_Name_Char (C))
      and then (for all I in Name'First .. Name'Last - 1 =>
                  not (Name (I) = '/' and then Name (I + 1) = '/')));

   function Valid_Value (Value : String) return Boolean is
     (Value'Length in 1 .. Maximum_Value_Bytes and then
      (for all C of Value => C in ' ' .. '~'));
end CuBit.Secrets_Protocol;
