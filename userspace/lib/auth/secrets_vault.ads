------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  FIPS 140-3 3-tier Safe Deposit Box vault sealing, multi-keyslot wrapping,
--  anti-lockout policy, and unlock rate-limiting for secrets.svc (CTX-002.2).
--
--  @description
--  Encrypts and authenticates a Trust Domain's secrets in one of three
--  cryptographically separated tiers (System, Domain, Safe Deposit Box Vault)
--  into a versioned "CBVT" v2 binary envelope using strictly FIPS 140-3
--  approved primitives from SPARKTLSCrypto:
--    - AEAD: AES-256-GCM (NIST SP 800-38D, AES-NI / GHASH-NI accelerated)
--    - Master Key wrapping: AES-256-GCM per-slot KEK wrap (up to 4 slots:
--      Passphrase, Hardware Key, Recovery Key, TPM Boot)
--    - Passphrase KDF: PBKDF2-HMAC-SHA-384 (default) & PBKDF2-HMAC-SHA-256
--      (NIST SP 800-132)
--    - High-entropy KDF: HKDF-SHA-384 (default) & HKDF-SHA-256 (NIST SP 800-56C)
--
--  The 64-byte header (magic, version=2, tier, slot count, flags, Trust Domain
--  binding, monotonic anti-rollback generation, 12-byte GCM nonce, plaintext
--  length) PLUS the entire serialized keyslot table are passed verbatim as
--  AES-256-GCM AAD. Swapping blobs across Trust Domains or tiers, rolling back
--  generations, or stripping/modifying keyslots fails authentication.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;

package Secrets_Vault with SPARK_Mode => On is

   --  3-tier user metadata & secret isolation (CTX-002.2).
   type Vault_Tier is (Tier_System, Tier_Domain, Tier_Vault);
   for Vault_Tier use (Tier_System => 0, Tier_Domain => 1, Tier_Vault => 2);

   --  Independent KEK wrapping slots protecting a vault's 256-bit Master Key.
   type Slot_Kind is
     (Slot_Unused,
      Slot_Passphrase,
      Slot_Hardware_Key,
      Slot_Recovery_Key,
      Slot_TPM_Boot);
   for Slot_Kind use
     (Slot_Unused       => 0,
      Slot_Passphrase   => 1,
      Slot_Hardware_Key => 2,
      Slot_Recovery_Key => 3,
      Slot_TPM_Boot     => 4);

   Max_Key_Slots : constant := 4;
   subtype Slot_Count is Natural range 0 .. Max_Key_Slots;
   subtype Slot_Index is Positive range 1 .. Max_Key_Slots;

   Header_Bytes : constant N32 := 64;
   Slot_Bytes   : constant N32 := 96;
   Tag_Bytes    : constant N32 := 16;
   Salt_Bytes   : constant N32 := 16;
   Nonce_Bytes  : constant N32 := 12;

   --  Minimum valid v2 blob: 64-byte header + 1 slot (96) + >=2 payload + 16 tag.
   Minimum_Blob_Bytes : constant N32 := Header_Bytes + Slot_Bytes + 2 + Tag_Bytes;

   --  Maximum payload / blob bounds (fits comfortably inside 64 KiB for 128 entries).
   Maximum_Payload_Bytes : constant N32 := 48_000;
   Maximum_AAD_Bytes     : constant N32 := Header_Bytes + N32 (Max_Key_Slots) * Slot_Bytes;
   Maximum_Blob_Bytes    : constant N32 := Maximum_AAD_Bytes + Maximum_Payload_Bytes + Tag_Bytes;

   Maximum_Secret_Name_Bytes  : constant := 64;
   Maximum_Secret_Value_Bytes : constant := 256;
   Maximum_Passphrase_Bytes   : constant N32 := 256;
   Maximum_IKM_Bytes          : constant N32 := 256;

   --  Default PBKDF2 work factor for interactive passphrases (NIST SP 800-132).
   Default_PBKDF2_Iterations        : constant Unsigned_32 := 600_000;
   Production_Min_PBKDF2_Iterations : constant Unsigned_32 := 100_000;
   Minimum_PBKDF2_Iterations        : constant Unsigned_32 := 1;
   Maximum_PBKDF2_Iterations        : constant Unsigned_32 := 2_000_000;

   --  Payload discriminator bound into CBVT v2 header flags & AAD so a sealed
   --  builder-key blob or backup archive can never be replayed as a live vault
   --  table or vice versa (SEC-029.3).
   type Payload_Kind is (Payload_Vault_Table, Payload_Builder_Key, Payload_Backup_Archive);

   type KDF_Algorithm is
     (PBKDF2_HMAC_SHA256,
      HKDF_SHA256,
      PBKDF2_HMAC_SHA384,
      HKDF_SHA384);
   for KDF_Algorithm use
     (PBKDF2_HMAC_SHA256 => 1,
      HKDF_SHA256        => 2,
      PBKDF2_HMAC_SHA384 => 3,
      HKDF_SHA384        => 4);

   type Seal_Status is
     (OK,
      Buffer_Too_Small,
      Invalid_Parameters,
      Malformed_Blob,
      Unsupported_Version,
      Unsupported_Algorithm,
      Domain_Mismatch,
      Tier_Mismatch,
      Payload_Mismatch,
      Rollback_Detected,
      Authentication_Failed);

   subtype Salt_Array  is Bytes_16;
   subtype Nonce_Array is Bytes_12;
   subtype Vault_Key   is Bytes_32;

   type Wrapped_Slot is record
      Active     : Boolean       := False;
      Kind       : Slot_Kind     := Slot_Unused;
      Algo       : KDF_Algorithm := PBKDF2_HMAC_SHA384;
      Iterations : Unsigned_32   := 0;
      Salt       : Salt_Array    := [others => 0];
      Wrap_Nonce : Nonce_Array   := [others => 0];
      Wrapped_MK : Vault_Key     := [others => 0];
      Wrap_Tag   : Bytes_16      := [others => 0];
   end record;

   type Key_Slot_Array is array (Slot_Index) of Wrapped_Slot;

   type Envelope_Header is record
      Tier                  : Vault_Tier   := Tier_Domain;
      Kind                  : Payload_Kind := Payload_Vault_Table;
      Domain_Word           : Unsigned_64  := 0;
      Generation            : Unsigned_64  := 0;
      Require_Hardware_Only : Boolean      := False;
      Data_Nonce            : Nonce_Array  := [others => 0];
      Plain_Len             : N32          := 0;
      Slot_Total            : Slot_Count   := 0;
      Slots                 : Key_Slot_Array;
   end record;

   --  Non-saturating anti-rollback generation counter (SEC-027.3): fails
   --  closed at Unsigned_64'Last rather than reusing a prior generation.
   procedure Next_Generation
     (Current : in  Unsigned_64;
      Next    : out Unsigned_64;
      OK      : out Boolean)
   with Global => null,
        Post   => (if OK then Next > Current else Next = Current);

   ---------------------------------------------------------------------------
   --  1. FIPS 140-3 Key Derivation (PBKDF2-HMAC-SHA384/256 & HKDF-SHA384/256)
   ---------------------------------------------------------------------------
   procedure Derive_Key_PBKDF2_SHA384
     (Passphrase : in  Byte_Seq;
      Salt       : in  Salt_Array;
      Iterations : in  Unsigned_32;
      Key        : out Vault_Key)
   with Pre => Passphrase'First = 0
               and then Passphrase'Length in 1 .. Maximum_Passphrase_Bytes
               and then Iterations in Minimum_PBKDF2_Iterations .. Maximum_PBKDF2_Iterations;

   procedure Derive_Key_PBKDF2
     (Passphrase : in  Byte_Seq;
      Salt       : in  Salt_Array;
      Iterations : in  Unsigned_32;
      Key        : out Vault_Key)
   with Pre => Passphrase'First = 0
               and then Passphrase'Length in 1 .. Maximum_Passphrase_Bytes
               and then Iterations in Minimum_PBKDF2_Iterations .. Maximum_PBKDF2_Iterations;

   procedure Derive_Key_HKDF_SHA384
     (IKM         : in  Byte_Seq;
      Salt        : in  Salt_Array;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Key         : out Vault_Key)
   with Pre => IKM'First = 0
               and then IKM'Length in 16 .. Maximum_IKM_Bytes;

   procedure Derive_Key_HKDF
     (IKM         : in  Byte_Seq;
      Salt        : in  Salt_Array;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Key         : out Vault_Key)
   with Pre => IKM'First = 0
               and then IKM'Length in 16 .. Maximum_IKM_Bytes;

   ---------------------------------------------------------------------------
   --  2. Multi-Keyslot Master Key Wrapping (AES-256-GCM per-slot KEK wrap)
   ---------------------------------------------------------------------------
   function Active_Slot_Count (Slots : Key_Slot_Array) return Slot_Count
   with Global => null;

   function Slot_Mask (Slots : Key_Slot_Array) return Unsigned_32
   with Global => null;

   --  Anti-lockout invariant (coordination/trust-domains-ux.md):
   --  Hardware-only lock rules may only be armed once at least 2 independent
   --  active KEK slots exist (e.g., Hardware Key + Recovery Key or Backup Key).
   function Can_Arm_Hardware_Only (Slots : Key_Slot_Array) return Boolean is
     (Active_Slot_Count (Slots) >= 2)
   with Global => null;

   --  Never allow revoking the final remaining active KEK slot.
   function Can_Revoke_Slot
     (Slots : Key_Slot_Array;
      Idx   : Slot_Index) return Boolean is
     (Slots (Idx).Active and then Active_Slot_Count (Slots) >= 2)
   with Global => null;

   procedure Wrap_Master_Key
     (Master_Key  : in  Vault_Key;
      KEK         : in  Vault_Key;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Kind        : in  Slot_Kind;
      Algo        : in  KDF_Algorithm;
      Iterations  : in  Unsigned_32;
      Salt        : in  Salt_Array;
      Wrap_Nonce  : in  Nonce_Array;
      Slot        : out Wrapped_Slot;
      Status      : out Seal_Status)
   with Pre => Kind /= Slot_Unused;

   procedure Unwrap_Master_Key
     (Slot        : in  Wrapped_Slot;
      KEK         : in  Vault_Key;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Master_Key  : out Vault_Key;
      Status      : out Seal_Status)
   with Post => (if Status /= OK then
                   (for all I in Master_Key'Range => Master_Key (I) = 0));

   ---------------------------------------------------------------------------
   --  3. CBVT v2 3-Tier Envelope Seal / Inspect / Unseal
   ---------------------------------------------------------------------------
   procedure Seal_V2
     (Plaintext             : in  Byte_Seq;
      Domain_Word           : in  Unsigned_64;
      Tier                  : in  Vault_Tier;
      Generation            : in  Unsigned_64;
      Require_Hardware_Only : in  Boolean;
      Slots                 : in  Key_Slot_Array;
      Data_Nonce            : in  Nonce_Array;
      Master_Key            : in  Vault_Key;
      Blob                  : out Byte_Seq;
      Blob_Len              : out N32;
      Status                : out Seal_Status;
      Kind                  : in  Payload_Kind := Payload_Vault_Table)
   with Pre => Plaintext'First = 0
               and then Plaintext'Last in 1 .. Maximum_Payload_Bytes - 1
               and then Blob'First = 0
               and then Blob'Last < Maximum_Blob_Bytes;

   procedure Inspect_Header_V2
     (Blob   : in  Byte_Seq;
      Header : out Envelope_Header;
      Status : out Seal_Status)
   with Pre  => Blob'First = 0
                and then Blob'Last < Maximum_Blob_Bytes,
        Post => (if Status = OK then
                   Header.Slot_Total in 1 .. Max_Key_Slots
                   and then Header.Plain_Len in 2 .. Maximum_Payload_Bytes
                   and then Blob'Length =
                     Header_Bytes + N32 (Header.Slot_Total) * Slot_Bytes
                     + Header.Plain_Len + Tag_Bytes
                 else Header.Plain_Len = 0 and then Header.Slot_Total = 0);

   --  Authenticate and decrypt Blob bound to Expected_Domain, Expected_Tier,
   --  Expected_Kind, and anti-rollback floor Min_Generation using Master_Key.
   --  On any failure, Plaintext is zeroized and Plain_Len = 0.
   procedure Unseal_V2
     (Blob            : in  Byte_Seq;
      Expected_Domain : in  Unsigned_64;
      Expected_Tier   : in  Vault_Tier;
      Min_Generation  : in  Unsigned_64;
      Master_Key      : in  Vault_Key;
      Plaintext       : out Byte_Seq;
      Plain_Len       : out N32;
      Header          : out Envelope_Header;
      Status          : out Seal_Status;
      Expected_Kind   : in  Payload_Kind := Payload_Vault_Table)
   with Pre  => Blob'First = 0
                and then Blob'Last < Maximum_Blob_Bytes
                and then Plaintext'First = 0
                and then Plaintext'Last < Maximum_Payload_Bytes,
        Post => (if Status /= OK then
                   Plain_Len = 0 and then
                   (for all I in Plaintext'Range => Plaintext (I) = 0));

   ---------------------------------------------------------------------------
   --  4. Pure SPARK Unlock Rate-Limiting & Audit Backoff (CTX-002.2)
   ---------------------------------------------------------------------------
   type Unlock_Throttle is record
      Consecutive_Failures : Natural     := 0;
      Total_Failures       : Unsigned_64 := 0;
      Total_Successes      : Unsigned_64 := 0;
      Locked_Until_Ms      : Unsigned_64 := 0;
   end record;

   function Backoff_Delay_Ms (Failures : Natural) return Unsigned_64 is
     (case Failures is
         when 0 | 1 | 2 => 0,
         when 3         => 2_000,
         when 4         => 5_000,
         when 5         => 15_000,
         when 6         => 60_000,
         when others    => 300_000)
   with Global => null;

   ---------------------------------------------------------------------------
   --  4b. Missing-File Tamper Detection Against TPM NV Anti-Rollback Floor
   ---------------------------------------------------------------------------
   --  If a tier's .cbvt and .cbvt.bak are BOTH absent from disk while the
   --  hardware TPM NV counter floor is > 0, an offline attacker deleted the
   --  vault files to force a silent downgrade to an unlocked ephemeral RAM
   --  vault or fresh generation-0 creation. SPARK proves we ALWAYS refuse.
   type Startup_Lock_Decision is
     (Startup_Ephemeral_Unlocked,
      Startup_Persisted_Locked,
      Startup_Missing_Blob_Tamper);

   function Evaluate_Persistence_Startup
     (Blob_Present : Boolean;
      TPM_NV_Floor : Unsigned_64) return Startup_Lock_Decision
   is
     (if Blob_Present then Startup_Persisted_Locked
      elsif TPM_NV_Floor > 0 then Startup_Missing_Blob_Tamper
      else Startup_Ephemeral_Unlocked)
   with Global => null,
        Post   =>
          (if not Blob_Present and then TPM_NV_Floor > 0 then
             Evaluate_Persistence_Startup'Result = Startup_Missing_Blob_Tamper)
          and then
          (if Evaluate_Persistence_Startup'Result = Startup_Ephemeral_Unlocked then
             not Blob_Present and then TPM_NV_Floor = 0);

   function Allow_Fresh_Vault_Creation
     (Any_Blob_Present : Boolean;
      TPM_NV_Floor     : Unsigned_64) return Boolean
   is (not Any_Blob_Present and then TPM_NV_Floor = 0)
   with Global => null,
        Post   =>
          (if TPM_NV_Floor > 0 then not Allow_Fresh_Vault_Creation'Result);

   ---------------------------------------------------------------------------
   --  4c. Pure SPARK Passphrase Strength Evaluation (SEC-029.6 Wave 5)
   ---------------------------------------------------------------------------
   --  Mitigates offline GPU brute-force against FIPS PBKDF2-HMAC-SHA384 (600k)
   --  by guiding users toward >= 12-char multi-class passphrases or HW factors.
   type Passphrase_Strength is
     (Pass_Too_Short,
      Pass_Weak,
      Pass_Fair,
      Pass_Strong);

   function Evaluate_Passphrase_Strength (Pass : Byte_Seq) return Passphrase_Strength
   with Global => null,
        Pre    => Pass'Last < N32'Last
                  and then Pass'Length <= Maximum_Passphrase_Bytes,
        Post   =>
          (if Pass'Length < 8 then
             Evaluate_Passphrase_Strength'Result = Pass_Too_Short)
          and then
          (if Evaluate_Passphrase_Strength'Result = Pass_Strong then
             Pass'Length >= 12);

   function Is_Rate_Limited
     (T      : Unlock_Throttle;
      Now_Ms : Unsigned_64) return Boolean is
     (T.Locked_Until_Ms > 0 and then Now_Ms < T.Locked_Until_Ms)
   with Global => null;

   procedure Record_Unlock_Failure
     (T      : in out Unlock_Throttle;
      Now_Ms : in     Unsigned_64)
   with Global => null,
        Post   => T.Consecutive_Failures >= 1
                  and then T.Total_Failures >= T'Old.Total_Failures;

   procedure Record_Unlock_Success (T : in out Unlock_Throttle)
   with Global => null,
        Post   => T.Consecutive_Failures = 0
                  and then T.Locked_Until_Ms = 0;

   ---------------------------------------------------------------------------
   --  5. Explicit Cryptographic Zeroization (Compiler-Proof Volatile Scrub)
   ---------------------------------------------------------------------------
   procedure Zeroize (Buf : out Byte_Seq)
   with Global => null,
        No_Inline,
        Post   => (for all I in Buf'Range => Buf (I) = 0);

   procedure Clear_Slot (Slot : out Wrapped_Slot)
   with Global => null,
        Post   => not Slot.Active
                  and then (for all I in Slot.Wrapped_MK'Range => Slot.Wrapped_MK (I) = 0)
                  and then (for all I in Slot.Salt'Range => Slot.Salt (I) = 0);

   procedure Clear_Slots (Slots : out Key_Slot_Array)
   with Global => null,
        Post   => (for all S in Slot_Index =>
                     not Slots (S).Active
                     and then (for all I in Slots (S).Wrapped_MK'Range =>
                                 Slots (S).Wrapped_MK (I) = 0));

   ---------------------------------------------------------------------------
   --  6. Strong-Typed Admission Permits (SEC-027.3)
   --  Unforgeable private witnesses that guarantee builder-CA, vault-manage,
   --  and secret-use handlers cannot execute without satisfying SPARK-proved
   --  policy gates (System-only builder CA, step-up & HW-only enforcement,
   --  holder verification, and lock state).
   ---------------------------------------------------------------------------
   type Caller_Claims is record
      Is_System          : Boolean    := False;
      Domain_Permitted   : Boolean    := False;
      Require_Local      : Boolean    := False;
      Require_Step_Up    : Boolean    := False;
      Min_Auth           : Unsigned_8 := 0;
      Current_Auth       : Unsigned_8 := 0;
      Local_Present      : Boolean    := False;
      Confirmed_Recently : Boolean    := False;
   end record;

   function Claims_Satisfied (C : Caller_Claims) return Boolean is
     (C.Is_System
      or else
        (C.Domain_Permitted
         and then (not C.Require_Local or else C.Local_Present)
         and then (not C.Require_Step_Up or else C.Confirmed_Recently)
         and then C.Current_Auth >= C.Min_Auth))
   with Global => null;

   --  During an explicit vault unlock by an authorized Secrets_Admin_Tag UI
   --  holding Right_Admin (secrets.app), the cryptographic factor being
   --  verified supplies Presented_Auth (1 for passphrase/recovery, 2 for
   --  hardware key) toward Min_Auth, while strictly preserving Domain_Permitted,
   --  Require_Local => Local_Present, and Require_Step_Up => Confirmed_Recently.
   --  Non-admin callers NEVER receive Presented_Auth elevation.
   function Effective_Unlock_Claims
     (Base             : Caller_Claims;
      Admin_Authorized : Boolean;
      Presented_Auth   : Unsigned_8) return Caller_Claims
   is
     ((Is_System          => Base.Is_System,
       Domain_Permitted   => Base.Domain_Permitted,
       Require_Local      => Base.Require_Local,
       Require_Step_Up    => Base.Require_Step_Up,
       Min_Auth           => Base.Min_Auth,
       Current_Auth       =>
         (if Admin_Authorized and then Presented_Auth > Base.Current_Auth
          then Presented_Auth else Base.Current_Auth),
       Local_Present      => Base.Local_Present,
       Confirmed_Recently => Base.Confirmed_Recently))
   with Global => null,
        Post   =>
          (if not Admin_Authorized then
             Effective_Unlock_Claims'Result = Base)
          and then
          (if Base.Require_Local and then not Base.Local_Present
              and then not Base.Is_System
           then not Claims_Satisfied (Effective_Unlock_Claims'Result))
          and then
          (if Base.Require_Step_Up and then not Base.Confirmed_Recently
              and then not Base.Is_System
           then not Claims_Satisfied (Effective_Unlock_Claims'Result))
          and then
          (if not Base.Is_System and then Base.Current_Auth < Base.Min_Auth
              and then Presented_Auth < Base.Min_Auth
           then not Claims_Satisfied (Effective_Unlock_Claims'Result));

   type Builder_Permit is private;

   function Is_Granted (P : Builder_Permit) return Boolean
   with Global => null;

   procedure Request_Builder_Permit
     (Caller : in  Caller_Claims;
      Tier   : in  Vault_Tier;
      Locked : in  Boolean;
      Permit : out Builder_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (Caller.Is_System and then Tier = Tier_System and then not Locked);

   type Vault_Manage_Permit is private;

   function Is_Granted (P : Vault_Manage_Permit) return Boolean
   with Global => null;

   procedure Request_Mutation_Permit
     (Caller : in  Caller_Claims;
      Locked : in  Boolean;
      Permit : out Vault_Manage_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) = (not Locked and then Claims_Satisfied (Caller));

   procedure Request_Unlock_Slot_Permit
     (Caller         : in  Caller_Claims;
      Header_HW_Only : in  Boolean;
      Slot_Kind_Used : in  Slot_Kind;
      Permit         : out Vault_Manage_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (Claims_Satisfied (Caller)
                     and then Slot_Kind_Used /= Slot_Unused
                     and then (if Header_HW_Only then Slot_Kind_Used /= Slot_Passphrase));

   type Secret_Use_Permit is private;

   function Is_Granted (P : Secret_Use_Permit) return Boolean
   with Global => null;

   procedure Request_Use_Permit
     (Caller                : in  Caller_Claims;
      Locked                : in  Boolean;
      Stored                : in  Boolean;
      Use_Revoked           : in  Boolean;
      Holder_Role           : in  Unsigned_64;
      Caller_Matches_Holder : in  Boolean;
      Permit                : out Secret_Use_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (not Locked
                     and then Stored
                     and then not Use_Revoked
                     and then Claims_Satisfied (Caller)
                     and then Holder_Role /= 0
                     and then Caller_Matches_Holder);

private

   type Builder_Permit is record
      Granted : Boolean := False;
   end record;

   function Is_Granted (P : Builder_Permit) return Boolean is (P.Granted);

   type Vault_Manage_Permit is record
      Granted : Boolean := False;
   end record;

   function Is_Granted (P : Vault_Manage_Permit) return Boolean is (P.Granted);

   type Secret_Use_Permit is record
      Granted : Boolean := False;
   end record;

   function Is_Granted (P : Secret_Use_Permit) return Boolean is (P.Granted);

end Secrets_Vault;
