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
   --  Kernel-badged authority tags minted exclusively by procmgr:
   --  - Builder_Authority_Tag: trusted local signing callers (desktop / ccl-build)
   --  - Policy_Tag: procmgr process identity & secret-scope installation/revocation
   --  - Secrets_Admin_Tag: trusted secrets.app & installer.svc vault administration
   Builder_Authority_Tag       : constant Unsigned_64 := 16#5343_4252#;
   Policy_Tag                  : constant Unsigned_64 := 16#5343_504F#;
   Secrets_Admin_Tag           : constant Unsigned_64 := 16#5343_4144#;

   --  SEC-029.1: procmgr process identity & manifest secret-scope policy ops
   --  (Policy_Tag only):
   --  Set_Process_Identity:
   --    words = [client_pid, domain_word, pkg_id_len (1..64), scope_count (0..16)]
   --    read-only 4 KiB loan:
   --      bytes 0..63: pkg_id (UTF-8/ASCII, zero-padded)
   --      bytes 64 + i*72: [rights: u8][pattern_len: u8][reserved: 6B][pattern: 64B]
   --  Revoke_Process:
   --    words = [client_pid, 0, 0, 0]
   Set_Process_Identity_Operation : constant Unsigned_32 := 16#0D31#;
   Revoke_Process_Operation       : constant Unsigned_32 := 16#0D32#;

   --  SEC-029.2: Transport-agnostic push-only secret egress operations:
   --  Delegate_Egress_Operation:
   --    words = [tier (0=System, 1=Domain, 2=Vault), transport_role,
   --             channel_id, Delegate_Request_Bytes (536)]
   --    read-only 4 KiB loan holds fixed-offset Delegate_Request layout:
   --      [0..1]     port             (u16 LE, 1..65535)
   --      [2]        framing_mode     (u8, 0=Raw, 1=Quoted, 2=Base64)
   --      [3]        name_len         (u8, 1..64)
   --      [4]        peer_len         (u8, 1..64)
   --      [5]        suffix_len       (u8, 0..8)
   --      [6..7]     prefix_len       (u16 LE, 0..256)
   --      [8..9]     inner_prefix_len (u16 LE, 0..128)
   --      [10..15]   reserved         (must be 0)
   --      [16..79]   secret_name      (64 bytes)
   --      [80..143]  peer             (64 bytes, lowercase ASCII)
   --      [144..399] prefix           (256 bytes)
   --      [400..527] inner_prefix     (128 bytes)
   --      [528..535] suffix           (8 bytes)
   --    Reply OK: [bytes_written, 0, 0, 0]. Zero secret bytes ever return.
   --  Set_Egress_Targets_Operation:
   --    words = [tier (0..2), name_len (1..64), target_count (0..4), 0]
   --    read-only 4 KiB loan:
   --      [0..63] secret_name
   --      [64 + i*72] = [transport_role: u32 LE][port: u16 LE][peer_len: u8]
   --                    [reserved: u8][peer: 64B]
   --    Requires Right_Admin (+ Secrets_Admin_Tag) or Right_Write_Only on own
   --    secret; Delegate_Egress-only callers are strictly refused!
   Delegate_Egress_Operation    : constant Unsigned_32 := 16#0D33#;
   --  SEC-029.3: Server-side 30 s step-up escape hatches, backup/restore,
   --  Live-ISO install vault seeding, and trusted Enrollment Sheet storage:
   Step_Up_Authenticate_Operation : constant Unsigned_32 := 16#0D34#;
   Reveal_Once_Operation          : constant Unsigned_32 := 16#0D35#;
   Export_Backup_Operation        : constant Unsigned_32 := 16#0D36#;
   Import_Backup_Operation        : constant Unsigned_32 := 16#0D37#;
   Export_Install_Seed_Operation  : constant Unsigned_32 := 16#0D38#;
   Set_Egress_Targets_Operation   : constant Unsigned_32 := 16#0D39#;
   Store_For_App_Operation        : constant Unsigned_32 := 16#0D3A#;
   --  Identify_Process_Operation (Secrets_Admin_Tag ONLY):
   --    words (0) = target_pid; writable 4 KiB loan receives procmgr-attested
   --    signed package identity string. Reply OK: [id_len, domain_word, 0, 0].
   Identify_Process_Operation     : constant Unsigned_32 := 16#0D3B#;
   --  SEC-029.4: Direct secrets.svc -> hwkey.svc / tpm.drv hardware factor
   --  enrollment & unlock (raw FIDO2 hmac-secret / PIV 9D ECDH / TPM2 sealed
   --  KEK IKM never crosses secrets.app!).
   Enroll_HW_Factor_Operation     : constant Unsigned_32 := 16#0D3C#;
   Unlock_HW_Factor_Operation     : constant Unsigned_32 := 16#0D3D#;

   --  Hardware factor kind codes (word 1 of Enroll_HW_Factor / Unlock_HW_Factor)
   HW_Factor_FIDO2_HMAC : constant Unsigned_64 := 1;
   HW_Factor_PIV_ECDH   : constant Unsigned_64 := 2;
   HW_Factor_TPM2_Seal  : constant Unsigned_64 := 3;

   --  Store_For_App_Operation fixed loan layout:
   --    [0..63]      holder_id (ASCII, 1..64)
   --    [64]         holder_len (1..64)
   --    [65..71]     reserved (0)
   --    [72..135]    secret_name (64 bytes)
   --    [136..391]   secret_value (256 bytes)
   --    [392 + i*72] 0..4 pinned Egress_Targets (Target_Wire_Entry_Bytes each)
   Store_App_Off_Holder  : constant := 0;
   Store_App_Off_HLen    : constant := 64;
   Store_App_Off_Name    : constant := 72;
   Store_App_Off_Value   : constant := 136;
   Store_App_Off_Targets : constant := 392;

   --  List_Metadata_Operation v2 magic (LE: 16#02#, 16#CB#) so secrets.app
   --  decodes full package Holder_ID and pinned Egress_Targets cleanly.
   Metadata_V2_Magic_Lo : constant Unsigned_8 := 16#02#;
   Metadata_V2_Magic_Hi : constant Unsigned_8 := 16#CB#;

   --  Backup loan size (64 KiB = 16 pages, fits Maximum_Blob_Bytes + passphrase).
   Backup_Loan_Pages : constant := 16;
   Backup_Loan_Bytes : constant := Backup_Loan_Pages * 4_096;

   Del_Off_Header         : constant := 0;
   Del_Off_Name           : constant := 16;
   Del_Off_Peer           : constant := 80;
   Del_Off_Prefix         : constant := 144;
   Del_Off_Inner_Prefix   : constant := 400;
   Del_Off_Suffix         : constant := 528;
   Delegate_Request_Bytes : constant := 536;

   Target_List_Name_Bytes  : constant := 64;
   Target_Wire_Entry_Bytes : constant := 72;

   --  SEC-029.1 manifest secret rights bitmask (aligned with .cubit.access
   --  Access_Right bits 0..3 for Access_Domain.Secrets_Domain => 4).
   Right_Read            : constant Unsigned_8 := 1;
   Right_Write_Only      : constant Unsigned_8 := 2;
   Right_Delegate_Egress : constant Unsigned_8 := 4;
   Right_Admin           : constant Unsigned_8 := 8;
   Valid_Rights_Mask     : constant Unsigned_8 := 16#0F#;

   Policy_Identity_Bytes   : constant := 64;
   Policy_Scope_Entry_Bytes : constant := 72;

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
   Info_Flag_Persistence       : constant Unsigned_64 := 1;
   Info_Flag_Locked            : constant Unsigned_64 := 2;
   Info_Flag_Hardware_Only     : constant Unsigned_64 := 4;
   Info_Flag_TPM_Anti_Rollback : constant Unsigned_64 := 8;
   Info_Flag_TPM_Sealed           : constant Unsigned_64 := 16;
   Info_Flag_FIDO2_Enrolled       : constant Unsigned_64 := 32;
   Info_Flag_PIV_ECDH_Enrolled    : constant Unsigned_64 := 64;
   Info_Flag_PCR_Policy_Bound     : constant Unsigned_64 := 128;
   Info_Flag_Vault_Missing_Tamper : constant Unsigned_64 := 256;
   Info_Flag_IOMMU_Active         : constant Unsigned_64 := 512;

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
      Rate_Limited, Tier_Denied, Anti_Lockout_Denied, Slot_Full, Egress_Failed);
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
      Slot_Full           => 15,
      Egress_Failed       => 16);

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
         when Slot_Full => "all 4 vault KEK slots are already enrolled",
         when Egress_Failed => "egress transport refused or failed delegated secret splice");

   Maximum_Name_Bytes         : constant := 64;
   Maximum_Value_Bytes        : constant := 256;
   Maximum_Identity_Bytes     : constant := 64;
   Maximum_Peer_Bytes         : constant := 64;
   Maximum_Scopes_Per_Process : constant := 16;
   Maximum_Targets_Per_Secret : constant := 4;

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

   function Valid_Identity_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_' | ':');

   function Valid_Identity (Id : String) return Boolean is
     (Id'Length in 1 .. Maximum_Identity_Bytes
      and then (for all C of Id => Valid_Identity_Char (C)));

   function Valid_Scope_Pattern (Pattern : String) return Boolean is
     (Pattern'Length in 1 .. Maximum_Name_Bytes
      and then
        (if Pattern'Length = 1 and then Pattern (Pattern'First) = '*' then
            True
         elsif Pattern (Pattern'Last) = '*' then
            Pattern'Length >= 2
            and then Pattern (Pattern'First) /= '/'
            and then (for all I in Pattern'First .. Pattern'Last - 1 =>
                        Valid_Name_Char (Pattern (I)))
            and then (for all I in Pattern'First .. Pattern'Last - 2 =>
                        not (Pattern (I) = '/' and then Pattern (I + 1) = '/'))
         else
            Valid_Name (Pattern)));

   function Valid_Peer_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | '0' .. '9' | '.' | '-' | ':');

   function Valid_Peer (Peer : String) return Boolean is
     (Peer'Length in 1 .. Maximum_Peer_Bytes
      and then (for all C of Peer => Valid_Peer_Char (C)));
end CuBit.Secrets_Protocol;
