------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codecs and encrypted-at-rest-only security invariants for
--  secrets.svc live replacement (HOTSWAP-001.5).
--
--  @description
--  SECURITY INVARIANT (Zero Secret / Key Material Across Reloads):
--    No plaintext secret value, no vault Master_Key, no builder private key,
--    and no wrapped key blob EVER enters a secrets.svc handoff capsule or
--    crosses to procmgr. Before retiring, secrets.svc flushes any dirty
--    vault state to encrypted-at-rest CBVT storage on disk (FIPS AES-256-GCM
--    sealed under PBKDF2-HMAC-SHA384 passphrase / TPM2 PolicyAuthorize /
--    hardware key) and zeroizes all in-RAM key material. The successor starts
--    LOCKED and reloads secrets exclusively from encrypted-at-rest storage.
--
--  The Service_Handoff_ABI ("CBSHND01") SHA-384 capsule (Service_Kind =
--  Service_Secrets) carries ONLY non-secret operational metadata:
--    - Sec_Secrets_Vault_Meta : at-rest encryption metadata (FIPS cipher/KDF
--                               IDs, at-rest-only flag, entry/grant counts,
--                               monotonic on-disk vault generation for
--                               anti-rollback). Any capsule with the
--                               unlocked bit set or without At_Rest_Only is
--                               rejected fail-closed.
--    - Sec_Secrets_Grants     : non-secret access-control policy bindings
--                               (holder role, revocation flags, secret name —
--                               NEVER secret values).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;

package Secrets_Handoff_ABI with SPARK_Mode, Pure is

   package SHA renames Service_Handoff_ABI;

   ---------------------------------------------------------------------------
   --  Section Kind Codes & Versioning (NO key-material section exists)
   ---------------------------------------------------------------------------
   Sec_Secrets_Vault_Meta  : constant Unsigned_32 := 16#0401#;
   Sec_Secrets_Grants      : constant Unsigned_32 := 16#0403#;

   Section_Version_V1 : constant Unsigned_16 := 1;

   ---------------------------------------------------------------------------
   --  FIPS 140-3 Algorithm Identifiers
   ---------------------------------------------------------------------------
   Cipher_AES_256_GCM         : constant Unsigned_16 := 1;
   KDF_PBKDF2_HMAC_SHA256     : constant Unsigned_16 := 1;
   KDF_PBKDF2_HMAC_SHA384     : constant Unsigned_16 := 2;
   KDF_HKDF_SHA384            : constant Unsigned_16 := 3;

   --  Bit 0 is permanently forbidden in handoff capsules (unlocked key state
   --  must never be carried across reloads). Bit 4 (At_Rest_Only) is required.
   Vault_Flag_Forbidden_Unlocked : constant Unsigned_32 := 16#0001#;
   Vault_Flag_TPM2_Policy        : constant Unsigned_32 := 16#0002#;
   Vault_Flag_HWKey_Enrolled     : constant Unsigned_32 := 16#0004#;
   Vault_Flag_OS_Seal_Active     : constant Unsigned_32 := 16#0008#;
   Vault_Flag_At_Rest_Only       : constant Unsigned_32 := 16#0010#;

   Max_Grants                 : constant := 64;
   Max_Secret_Name_Bytes      : constant := 64;

   Vault_Meta_Bytes           : constant := 48;
   Grant_Record_Bytes         : constant := 80;  --  4 role + 4 flags + 4 name_len + 4 res + 64 name

   type Vault_Meta is record
      Flags            : Unsigned_32 := Vault_Flag_At_Rest_Only;
      Cipher_Alg       : Unsigned_16 := Cipher_AES_256_GCM;
      KDF_Alg          : Unsigned_16 := KDF_PBKDF2_HMAC_SHA384;
      Entry_Count      : Unsigned_32 := 0;
      Grant_Count      : Unsigned_32 := 0;
      Session_Epoch    : Unsigned_64 := 0;
      Vault_Generation : Unsigned_64 := 0;
      Flush_Time_Ms    : Unsigned_64 := 0;
      Vault_Digest_Lo  : Unsigned_64 := 0;
   end record;

   type Grant_Record is record
      Holder_Role : Unsigned_32 := 0;
      Flags       : Unsigned_32 := 0;
      Name_Length : Natural range 0 .. Max_Secret_Name_Bytes := 0;
      Name        : String (1 .. Max_Secret_Name_Bytes) := [others => ' '];
   end record;

   type Grant_Array is array (Natural range <>) of Grant_Record;

   function Is_Approved_Cipher (Alg : Unsigned_16) return Boolean is
     (Alg = Cipher_AES_256_GCM);

   function Is_Approved_KDF (Alg : Unsigned_16) return Boolean is
     (Alg in KDF_PBKDF2_HMAC_SHA256 .. KDF_HKDF_SHA384);

   function Is_At_Rest_Only (Flags : Unsigned_32) return Boolean is
     ((Flags and Vault_Flag_At_Rest_Only) /= 0
      and then (Flags and Vault_Flag_Forbidden_Unlocked) = 0);

   function Is_Allowed_Section_Kind (Kind : Unsigned_32) return Boolean is
     (Kind = Sec_Secrets_Vault_Meta or else Kind = Sec_Secrets_Grants);

   procedure Encode_Vault_Meta
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : Vault_Meta)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Vault_Meta_Bytes - 1;

   procedure Decode_Vault_Meta
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Meta : out Vault_Meta;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Vault_Meta_Bytes - 1,
          Post => (if OK then
                     Is_At_Rest_Only (Meta.Flags)
                     and then Is_Approved_Cipher (Meta.Cipher_Alg)
                     and then Is_Approved_KDF (Meta.KDF_Alg)
                     and then Meta.Grant_Count <= Max_Grants);

   procedure Encode_Grant_Record
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Grant_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Grant_Record_Bytes - 1;

   procedure Decode_Grant_Record
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Grant_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= Grant_Record_Bytes - 1,
          Post => (if OK then Item.Name_Length in 1 .. Max_Secret_Name_Bytes);

   --  Proved encrypted-at-rest-only security invariant:
   --    1. Vault_Flag_At_Rest_Only MUST be set and Vault_Flag_Forbidden_Unlocked
   --       MUST be clear (no unlocked vault state or key material carried).
   --    2. Cipher and KDF are strictly FIPS 140-3 approved.
   --    3. Grant count matches decoded non-secret policy bindings, every grant
   --       has a valid non-empty secret name.
   function Vault_Handoff_Safe
     (Meta   : Vault_Meta;
      Grants : Grant_Array) return Boolean
     with Pre  => Grants'Length <= Max_Grants,
          Post => Vault_Handoff_Safe'Result =
            (Is_At_Rest_Only (Meta.Flags)
             and then Is_Approved_Cipher (Meta.Cipher_Alg)
             and then Is_Approved_KDF (Meta.KDF_Alg)
             and then Meta.Grant_Count = Unsigned_32 (Grants'Length)
             and then (for all I in Grants'Range =>
                         Grants (I).Name_Length in 1 .. Max_Secret_Name_Bytes));

end Secrets_Handoff_ABI;
