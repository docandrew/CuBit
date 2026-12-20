------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests for Secrets_Vault (CTX-002.2: 3-tier Safe Deposit Box,
--  FIPS 140-3 AES-256-GCM + PBKDF2-HMAC-SHA384 + HKDF-SHA384 multi-keyslot
--  wrapping, anti-rollback, anti-lockout, rate-limiting & zeroization).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Secure_Zero;
with CuBit.Secrets_Protocol;
with CuBit.Secret_Egress_Protocol;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.Hashing.SHA384;
with SPARKTLSCrypto.P256.ECDSA;
with SPARKTLSCrypto.P256.Point;
with SPARKTLSCrypto.P384.ECDSA;
with TPM2_Protocol;
with TPM2_Session_Crypto;
with TPM2_Policy_Authorize;
with TPM2_Policy_Authorize.ECDSA;
with Secrets_Vault; use Secrets_Vault;
with Secrets_Dispatch_Guard;
with Secrets_RAM_Shield;
with Secrets_Identity_Policy;
with Secrets_CBVT_Codec;
with Secrets_Wire_Codec;
with Secret_Egress_Splice;

procedure Main is
   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   function To_Bytes (S : String) return Byte_Seq is
      Result : Byte_Seq (0 .. N32 (S'Length) - 1);
   begin
      for I in S'Range loop
         Result (N32 (I - S'First)) := Byte (Character'Pos (S (I)));
      end loop;
      return Result;
   end To_Bytes;

   procedure Test_KDF_SHA384_And_SHA256 is
      Pass  : constant Byte_Seq := To_Bytes ("password");
      Pass2 : constant Byte_Seq := To_Bytes ("password!");
      Salt  : constant Salt_Array :=
        [Character'Pos ('s'), Character'Pos ('a'), Character'Pos ('l'), Character'Pos ('t'),
         Character'Pos ('1'), Character'Pos ('2'), Character'Pos ('3'), Character'Pos ('4'),
         Character'Pos ('5'), Character'Pos ('6'), Character'Pos ('7'), Character'Pos ('8'),
         Character'Pos ('9'), Character'Pos ('0'), Character'Pos ('1'), Character'Pos ('2')];
      IKM   : constant Byte_Seq (0 .. 31) := [for I in N32 range 0 .. 31 => Byte ((I * 13 + 7) mod 256)];
      K384_1, K384_2, K384_3, K256_1 : Vault_Key;
      H_Sys, H_Dom, H_Vlt, H_Other   : Vault_Key;
      H256_Dom, H256_Vlt             : Vault_Key;
   begin
      Derive_Key_PBKDF2_SHA384 (Pass, Salt, 1, K384_1);
      Derive_Key_PBKDF2_SHA384 (Pass, Salt, 2, K384_2);
      Derive_Key_PBKDF2_SHA384 (Pass2, Salt, 1, K384_3);
      Derive_Key_PBKDF2 (Pass, Salt, 1, K256_1);

      Check (K384_1 /= K384_2, "PBKDF2-SHA384 iteration count changes key");
      Check (K384_1 /= K384_3, "PBKDF2-SHA384 passphrase changes key");
      Check (K384_1 /= K256_1, "PBKDF2-SHA384 distinct from PBKDF2-SHA256");

      Derive_Key_PBKDF2_SHA384 (Pass, Salt, 1, K384_3);
      Check (K384_1 = K384_3, "PBKDF2-SHA384 deterministic");

      --  3-tier HKDF-SHA384 separation (System vs Domain vs Vault vs other Domain).
      Derive_Key_HKDF_SHA384 (IKM, Salt, 16#1000_0005#, Tier_System, H_Sys);
      Derive_Key_HKDF_SHA384 (IKM, Salt, 16#1000_0005#, Tier_Domain, H_Dom);
      Derive_Key_HKDF_SHA384 (IKM, Salt, 16#1000_0005#, Tier_Vault,  H_Vlt);
      Derive_Key_HKDF_SHA384 (IKM, Salt, 16#1000_0006#, Tier_Vault,  H_Other);
      Check (H_Sys /= H_Dom and then H_Dom /= H_Vlt and then H_Sys /= H_Vlt,
             "HKDF-SHA384 separates System, Domain, and Vault tiers");
      Check (H_Vlt /= H_Other, "HKDF-SHA384 separates Trust Domains");

      Derive_Key_HKDF (IKM, Salt, 16#1000_0005#, Tier_Domain, H256_Dom);
      Derive_Key_HKDF (IKM, Salt, 16#1000_0005#, Tier_Vault,  H256_Vlt);
      Check (H256_Dom /= H256_Vlt and then H256_Vlt /= H_Vlt,
             "HKDF-SHA256 separates tiers and differs from HKDF-SHA384");
   end Test_KDF_SHA384_And_SHA256;

   procedure Test_3Tier_MultiSlot_Safe_Deposit_Box is
      Domain_A : constant Unsigned_64 := 16#0001_0000_0000_0005#;
      Domain_B : constant Unsigned_64 := 16#0001_0000_0000_0006#;
      Gen      : constant Unsigned_64 := 7;

      MK       : constant Vault_Key := [for I in N32 range 0 .. 31 => Byte ((I * 29 + 11) mod 256)];
      Pass     : constant Byte_Seq := To_Bytes ("correct-horse-battery-staple-384");
      PIV_IKM  : constant Byte_Seq (0 .. 31) := [for I in N32 range 0 .. 31 => Byte ((I * 17 + 3) mod 256)];
      Rec_IKM  : constant Byte_Seq (0 .. 31) := [for I in N32 range 0 .. 31 => Byte ((I * 41 + 9) mod 256)];

      Salt_1   : constant Salt_Array := [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16];
      Salt_2   : constant Salt_Array := [16, 15, 14, 13, 12, 11, 10, 9, 8, 7, 6, 5, 4, 3, 2, 1];
      Salt_3   : constant Salt_Array := [9, 8, 7, 6, 5, 4, 3, 2, 1, 10, 11, 12, 13, 14, 15, 16];

      WN_1     : constant Nonce_Array := [16#11#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#,
                                          16#77#, 16#88#, 16#99#, 16#AA#, 16#BB#, 16#CC#];
      WN_2     : constant Nonce_Array := [16#21#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#,
                                          16#77#, 16#88#, 16#99#, 16#AA#, 16#BB#, 16#DD#];
      WN_3     : constant Nonce_Array := [16#31#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#,
                                          16#77#, 16#88#, 16#99#, 16#AA#, 16#BB#, 16#EE#];
      Data_N   : constant Nonce_Array := [16#A1#, 16#B2#, 16#C3#, 16#D4#, 16#E5#, 16#F6#,
                                          16#11#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#];

      KEK_1, KEK_2, KEK_3, Wrong_KEK : Vault_Key;
      Slots   : Key_Slot_Array;
      St      : Seal_Status;
      Plain   : constant Byte_Seq := To_Bytes ("auth/totp/alice=BASE32SECRET;zone-keys/work=DEK999");
      Blob    : Byte_Seq (0 .. 1_023) := [others => 0];
      BLen    : N32;
      Hdr     : Envelope_Header;
      Unw_MK  : Vault_Key;
      Out_Buf : Byte_Seq (0 .. 255) := [others => 16#AA#];
      Out_Len : N32;
   begin
      Clear_Slots (Slots);
      Check (Active_Slot_Count (Slots) = 0, "Clear_Slots leaves 0 active slots");
      Check (not Can_Arm_Hardware_Only (Slots), "Cannot arm hardware-only with 0 slots");

      Derive_Key_PBKDF2_SHA384 (Pass, Salt_1, 500, KEK_1);
      Derive_Key_PBKDF2_SHA384 (To_Bytes ("wrong-pass"), Salt_1, 500, Wrong_KEK);
      Derive_Key_HKDF_SHA384 (PIV_IKM, Salt_2, Domain_A, Tier_Vault, KEK_2);
      Derive_Key_HKDF_SHA384 (Rec_IKM, Salt_3, Domain_A, Tier_Vault, KEK_3);

      --  Enroll Slot 1 (Passphrase PBKDF2-SHA384)
      Wrap_Master_Key
        (MK, KEK_1, Domain_A, Tier_Vault,
         Slot_Passphrase, PBKDF2_HMAC_SHA384, 500, Salt_1, WN_1, Slots (1), St);
      Check (St = OK and then Slots (1).Active, "Wrap MK into Passphrase slot");
      Check (Active_Slot_Count (Slots) = 1, "Active_Slot_Count = 1");
      Check (not Can_Arm_Hardware_Only (Slots), "Anti-lockout: cannot arm HW-only with 1 slot");
      Check (not Can_Revoke_Slot (Slots, 1), "Anti-lockout: cannot revoke final slot");

      --  Attempt to Seal with Require_Hardware_Only => True and only 1 slot must fail!
      Seal_V2 (Plain, Domain_A, Tier_Vault, Gen, True, Slots, Data_N, MK, Blob, BLen, St);
      Check (St = Invalid_Parameters, "Seal_V2 enforces anti-lockout when Require_Hardware_Only=True & 1 slot");

      --  Enroll Slot 2 (Hardware Key HKDF-SHA384) and Slot 3 (Recovery Key HKDF-SHA384)
      Wrap_Master_Key
        (MK, KEK_2, Domain_A, Tier_Vault,
         Slot_Hardware_Key, HKDF_SHA384, 0, Salt_2, WN_2, Slots (2), St);
      Check (St = OK, "Wrap MK into Hardware Key slot");
      Wrap_Master_Key
        (MK, KEK_3, Domain_A, Tier_Vault,
         Slot_Recovery_Key, HKDF_SHA384, 0, Salt_3, WN_3, Slots (3), St);
      Check (St = OK, "Wrap MK into Recovery Key slot");

      Check (Active_Slot_Count (Slots) = 3, "Active_Slot_Count = 3");
      Check (Can_Arm_Hardware_Only (Slots), "Can_Arm_Hardware_Only allowed with >= 2 slots");
      Check (Can_Revoke_Slot (Slots, 1), "Can_Revoke_Slot allowed with >= 2 slots");
      Check (Slot_Mask (Slots) = (2 + 4 + 8), "Slot_Mask sets Passphrase + HWKey + Recovery bits");

      --  Seal Tier_Vault envelope with 3 slots and Require_Hardware_Only = True
      Seal_V2 (Plain, Domain_A, Tier_Vault, Gen, True, Slots, Data_N, MK, Blob, BLen, St);
      Check (St = OK, "Seal_V2 Tier_Vault succeeded");
      Check (BLen = Header_Bytes + 3 * Slot_Bytes + Plain'Length + Tag_Bytes,
             "CBVT v2 blob length matches header + 3 slots + payload + tag");

      --  Inspect header and unwrap MK from ALL 3 independent slots!
      Inspect_Header_V2 (Blob (0 .. BLen - 1), Hdr, St);
      Check (St = OK and then Hdr.Tier = Tier_Vault and then Hdr.Domain_Word = Domain_A
             and then Hdr.Generation = Gen and then Hdr.Slot_Total = 3
             and then Hdr.Require_Hardware_Only,
             "Inspect_Header_V2 decoded 3-slot Tier_Vault metadata accurately");

      Unwrap_Master_Key (Hdr.Slots (1), KEK_1, Domain_A, Tier_Vault, Unw_MK, St);
      Check (St = OK and then Unw_MK = MK, "Passphrase slot unwraps exact Master Key");
      Unwrap_Master_Key (Hdr.Slots (2), KEK_2, Domain_A, Tier_Vault, Unw_MK, St);
      Check (St = OK and then Unw_MK = MK, "Hardware Key slot unwraps exact Master Key");
      Unwrap_Master_Key (Hdr.Slots (3), KEK_3, Domain_A, Tier_Vault, Unw_MK, St);
      Check (St = OK and then Unw_MK = MK, "Recovery Key slot unwraps exact Master Key");

      --  Wrong KEK fails unwrap & zeroizes Master_Key!
      Unw_MK := [others => 16#77#];
      Unwrap_Master_Key (Hdr.Slots (1), Wrong_KEK, Domain_A, Tier_Vault, Unw_MK, St);
      Check (St = Authentication_Failed and then (for all B of Unw_MK => B = 0),
             "Wrong KEK fails unwrap and zeroizes output Master_Key");

      --  Cross-tier slot unwrap fails AAD!
      Unwrap_Master_Key (Hdr.Slots (2), KEK_2, Domain_A, Tier_Domain, Unw_MK, St);
      Check (St = Authentication_Failed and then (for all B of Unw_MK => B = 0),
             "Cross-tier slot unwrap rejected by slot AAD");

      --  Advancing Generation (e.g. writing new secrets) keeps existing slots valid!
      Seal_V2 (Plain, Domain_A, Tier_Vault, Gen + 5, True, Slots, Data_N, MK, Blob, BLen, St);
      Check (St = OK, "Seal_V2 succeeds after Generation advances");
      Inspect_Header_V2 (Blob (0 .. BLen - 1), Hdr, St);
      Unwrap_Master_Key (Hdr.Slots (1), KEK_1, Domain_A, Tier_Vault, Unw_MK, St);
      Check (St = OK and then Unw_MK = MK, "Existing slot unwraps MK across Generation bump");
      Unseal_V2 (Blob (0 .. BLen - 1), Domain_A, Tier_Vault, Gen + 5, Unw_MK, Out_Buf, Out_Len, Hdr, St);
      Check (St = OK and then Out_Len = Plain'Length and then Out_Buf (0 .. Out_Len - 1) = Plain,
             "Unseal_V2 recovers plaintext at bumped Generation");

      --  Re-seal at Gen for rollback/tamper checks below.
      Seal_V2 (Plain, Domain_A, Tier_Vault, Gen, True, Slots, Data_N, MK, Blob, BLen, St);

      --  Valid Unseal_V2
      Unseal_V2 (Blob (0 .. BLen - 1), Domain_A, Tier_Vault, Gen, MK, Out_Buf, Out_Len, Hdr, St);
      Check (St = OK and then Out_Len = Plain'Length and then Out_Buf (0 .. Out_Len - 1) = Plain,
             "Unseal_V2 recovers exact plaintext");

      --  Cross-Domain replay fails before decryption & wipes Out_Buf
      Out_Buf := [others => 16#55#];
      Unseal_V2 (Blob (0 .. BLen - 1), Domain_B, Tier_Vault, Gen, MK, Out_Buf, Out_Len, Hdr, St);
      Check (St = Domain_Mismatch and then Out_Len = 0 and then (for all B of Out_Buf => B = 0),
             "Cross-Domain replay rejected with Domain_Mismatch + zeroized buffer");

      --  Cross-Tier replay fails before decryption & wipes Out_Buf
      Out_Buf := [others => 16#55#];
      Unseal_V2 (Blob (0 .. BLen - 1), Domain_A, Tier_Domain, Gen, MK, Out_Buf, Out_Len, Hdr, St);
      Check (St = Tier_Mismatch and then Out_Len = 0 and then (for all B of Out_Buf => B = 0),
             "Cross-Tier replay rejected with Tier_Mismatch + zeroized buffer");

      --  Anti-rollback check fails when disk generation < expected minimum
      Out_Buf := [others => 16#55#];
      Unseal_V2 (Blob (0 .. BLen - 1), Domain_A, Tier_Vault, Gen + 1, MK, Out_Buf, Out_Len, Hdr, St);
      Check (St = Rollback_Detected and then Out_Len = 0 and then (for all B of Out_Buf => B = 0),
             "Anti-rollback rejects stale generation with Rollback_Detected");

      --  Tampering with keyslot AAD byte fails AES-256-GCM payload auth!
      declare
         Tampered : Byte_Seq (0 .. BLen - 1) := Blob (0 .. BLen - 1);
      begin
         Tampered (Header_Bytes + 40) := Tampered (Header_Bytes + 40) xor 16#01#;
         Out_Buf := [others => 16#55#];
         Unseal_V2 (Tampered, Domain_A, Tier_Vault, Gen, MK, Out_Buf, Out_Len, Hdr, St);
         Check (St = Authentication_Failed and then Out_Len = 0 and then (for all B of Out_Buf => B = 0),
                "Keyslot tampering caught by envelope AAD + zeroized output");
      end;

      --  Tampering with ciphertext byte fails AES-256-GCM auth!
      declare
         Tampered : Byte_Seq (0 .. BLen - 1) := Blob (0 .. BLen - 1);
      begin
         Tampered (Header_Bytes + 3 * Slot_Bytes + 3) :=
           Tampered (Header_Bytes + 3 * Slot_Bytes + 3) xor 16#80#;
         Out_Buf := [others => 16#55#];
         Unseal_V2 (Tampered, Domain_A, Tier_Vault, Gen, MK, Out_Buf, Out_Len, Hdr, St);
         Check (St = Authentication_Failed and then Out_Len = 0 and then (for all B of Out_Buf => B = 0),
                "Ciphertext tampering caught by AES-GCM + zeroized output");
      end;
   end Test_3Tier_MultiSlot_Safe_Deposit_Box;

   procedure Test_Unlock_Rate_Limiter is
      T : Unlock_Throttle;
   begin
      Check (not Is_Rate_Limited (T, 1_000), "Fresh throttle not rate-limited");
      --  Failures 1 and 2 allow immediate retry (0 ms delay).
      Record_Unlock_Failure (T, 1_000);
      Check (not Is_Rate_Limited (T, 1_000) and then T.Consecutive_Failures = 1,
             "Failure 1 has 0ms backoff");
      Record_Unlock_Failure (T, 1_500);
      Check (not Is_Rate_Limited (T, 1_500) and then T.Consecutive_Failures = 2,
             "Failure 2 has 0ms backoff");
      --  Failure 3 enforces 2,000 ms backoff.
      Record_Unlock_Failure (T, 2_000);
      Check (Is_Rate_Limited (T, 3_999), "Failure 3 blocks during 2s backoff");
      Check (not Is_Rate_Limited (T, 4_000), "Failure 3 clears after 2s backoff");
      --  Failure 4 -> 5s, 5 -> 15s, 6 -> 60s, 7 -> 300s.
      Record_Unlock_Failure (T, 4_000);
      Check (T.Locked_Until_Ms = 9_000, "Failure 4 = 5s backoff");
      Record_Unlock_Failure (T, 10_000);
      Check (T.Locked_Until_Ms = 25_000, "Failure 5 = 15s backoff");
      Record_Unlock_Failure (T, 30_000);
      Check (T.Locked_Until_Ms = 90_000, "Failure 6 = 60s backoff");
      Record_Unlock_Failure (T, 100_000);
      Check (T.Locked_Until_Ms = 400_000, "Failure 7 = 300s backoff");
      --  Overflow saturation near Unsigned_64'Last.
      Record_Unlock_Failure (T, Unsigned_64'Last - 10);
      Check (T.Locked_Until_Ms = Unsigned_64'Last, "Backoff saturates safely without wraparound");
      --  Success resets consecutive failure counter & lock.
      Record_Unlock_Success (T);
      Check (T.Consecutive_Failures = 0 and then not Is_Rate_Limited (T, 100_000)
             and then T.Total_Successes = 1 and then T.Total_Failures = 8,
             "Unlock success clears throttle while retaining audit totals");
   end Test_Unlock_Rate_Limiter;

   procedure Test_Permits_And_Payload_Separation is
      Sys_C   : constant Caller_Claims := (Is_System => True, others => <>);
      Dom_OK  : constant Caller_Claims :=
        (Is_System => False, Domain_Permitted => True,
         Require_Local => True, Require_Step_Up => True,
         Min_Auth => 2, Current_Auth => 2,
         Local_Present => True, Confirmed_Recently => True);
      Dom_NoStep : constant Caller_Claims :=
        (Is_System => False, Domain_Permitted => True,
         Require_Local => True, Require_Step_Up => True,
         Min_Auth => 2, Current_Auth => 2,
         Local_Present => True, Confirmed_Recently => False);
      BP  : Builder_Permit;
      MP  : Vault_Manage_Permit;
      UP  : Secret_Use_Permit;
      NG  : Unsigned_64;
      GOK : Boolean;
      MK  : constant Vault_Key := [others => 16#33#];
      KEK : constant Vault_Key := [others => 16#44#];
      Slt : constant Salt_Array := [others => 16#55#];
      N1  : constant Nonce_Array := [others => 16#66#];
      Sl  : Key_Slot_Array;
      St  : Seal_Status;
      Pl       : constant Byte_Seq := To_Bytes ("builder-blob");
      Bl       : Byte_Seq (0 .. 511) := [others => 0];
      Blob_Len : N32;
      OutB     : Byte_Seq (0 .. 63);
      OutL     : N32;
      Hdr      : Envelope_Header;
   begin
      Request_Builder_Permit (Sys_C, Tier_System, False, BP);
      Check (Is_Granted (BP), "SEC-027.3: Builder_Permit granted to unlocked System Tier_System");
      Request_Builder_Permit (Dom_OK, Tier_Domain, False, BP);
      Check (not Is_Granted (BP), "SEC-027.3: Builder_Permit denied to non-System caller");
      Request_Builder_Permit (Sys_C, Tier_Vault, False, BP);
      Check (not Is_Granted (BP), "SEC-027.3: Builder_Permit denied on non-System tier");

      Request_Mutation_Permit (Dom_NoStep, False, MP);
      Check (not Is_Granted (MP), "SEC-027.3: Mutation_Permit denies missing Require_Step_Up");
      Request_Mutation_Permit (Dom_OK, False, MP);
      Check (Is_Granted (MP), "SEC-027.3: Mutation_Permit granted when all claims satisfied");

      Request_Unlock_Slot_Permit (Dom_OK, True, Slot_Passphrase, MP);
      Check (not Is_Granted (MP), "SEC-027.3: Require_Hardware_Only blocks Passphrase unlock slot");
      Request_Unlock_Slot_Permit (Dom_OK, True, Slot_Hardware_Key, MP);
      Check (Is_Granted (MP), "SEC-027.3: Require_Hardware_Only permits Hardware_Key slot");

      Request_Use_Permit (Sys_C, False, True, False, 0, False, UP);
      Check (not Is_Granted (UP), "SEC-027.3: System Secret_Use_Permit requires nonzero holder");

      Next_Generation (41, NG, GOK);
      Check (GOK and then NG = 42, "SEC-027.3: Next_Generation increments normally");
      Next_Generation (Unsigned_64'Last, NG, GOK);
      Check (not GOK and then NG = Unsigned_64'Last, "SEC-027.3: Next_Generation fails closed on overflow");

      Clear_Slots (Sl);
      Wrap_Master_Key (MK, KEK, 1, Tier_System, Slot_Hardware_Key, HKDF_SHA384, 0, Slt, N1, Sl (1), St);
      Check (St = OK, "Wrap slot for Payload_Kind check");
      Seal_V2 (Pl, 1, Tier_System, 1, False, Sl, N1, MK, Bl, Blob_Len, St, Kind => Payload_Builder_Key);
      Check (St = OK, "Seal_V2 with Payload_Builder_Key succeeds");
      Unseal_V2 (Bl (0 .. Blob_Len - 1), 1, Tier_System, 1, MK, OutB, OutL, Hdr, St, Expected_Kind => Payload_Vault_Table);
      Check (St = Payload_Mismatch and then OutL = 0,
             "SEC-027.3: Builder blob rejected as Vault_Table (Payload_Mismatch)");
      Unseal_V2 (Bl (0 .. Blob_Len - 1), 1, Tier_System, 1, MK, OutB, OutL, Hdr, St, Expected_Kind => Payload_Builder_Key);
      Check (St = OK and then OutL = Pl'Length,
             "SEC-027.3: Builder blob unseals with matching Payload_Builder_Key");

      --  SEC-029.3: Payload_Backup_Archive 3-way cryptographic domain separation
      Seal_V2 (Pl, 1, Tier_System, 1, False, Sl, N1, MK, Bl, Blob_Len, St, Kind => Payload_Backup_Archive);
      Check (St = OK, "SEC-029.3: Seal_V2 with Payload_Backup_Archive succeeds");
      Unseal_V2 (Bl (0 .. Blob_Len - 1), 1, Tier_System, 1, MK, OutB, OutL, Hdr, St, Expected_Kind => Payload_Vault_Table);
      Check (St = Payload_Mismatch and then OutL = 0,
             "SEC-029.3: Backup archive rejected as live Vault_Table");
      Unseal_V2 (Bl (0 .. Blob_Len - 1), 1, Tier_System, 1, MK, OutB, OutL, Hdr, St, Expected_Kind => Payload_Builder_Key);
      Check (St = Payload_Mismatch and then OutL = 0,
             "SEC-029.3: Backup archive rejected as Builder_Key");
      Unseal_V2 (Bl (0 .. Blob_Len - 1), 1, Tier_System, 1, MK, OutB, OutL, Hdr, St, Expected_Kind => Payload_Backup_Archive);
      Check (St = OK and then OutL = Pl'Length,
             "SEC-029.3: Backup archive unseals strictly with Payload_Backup_Archive");
   end Test_Permits_And_Payload_Separation;

   procedure Test_RAM_Shield_And_Secure_Zero is
      package SRS renames Secrets_RAM_Shield;
      use type SRS.Shield_Status;

      function Contains_Subsequence (Haystack, Needle : Byte_Seq) return Boolean is
      begin
         if Needle'Length = 0 or else Needle'Length > Haystack'Length then
            return False;
         end if;
         for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
            declare
               Match : Boolean := True;
            begin
               for K in N32 range 0 .. Needle'Length - 1 loop
                  if Haystack (Start + K) /= Needle (Needle'First + K) then
                     Match := False;
                     exit;
                  end if;
               end loop;
               if Match then
                  return True;
               end if;
            end;
         end loop;
         return False;
      end Contains_Subsequence;

      Ctx       : SRS.Shield_Context;
      Key       : constant SRS.Shield_Key := [for I in N32 range 0 .. 31 => Byte ((I * 13 + 7) mod 256)];
      Prefix    : constant SRS.Nonce_Prefix := [16#CA#, 16#FE#, 16#BA#, 16#BE#];
      Name_B    : constant Byte_Seq := To_Bytes ("mail/acc-1");
      Other_N   : constant Byte_Seq := To_Bytes ("mail/acc-2");
      Secret_B  : constant Byte_Seq := To_Bytes ("super-secret-imap-pass-98765");
      Ent1, Ent2 : SRS.Shielded_Entry;
      Out_Buf   : SRS.Secret_Buffer;
      Out_Len   : Natural;
      St        : SRS.Shield_Status;
      Scalar_In : SRS.Scalar_Buffer := [for I in N32 range 0 .. 47 => Byte ((I * 19 + 5) mod 256)];
      Sc_Seal   : SRS.Shielded_Scalar;
      Sc_Out    : SRS.Scalar_Buffer;
      Wipe_B    : CuBit.Secure_Zero.Byte_Array (0 .. 31) := [others => 16#A5#];
      Wipe_S    : String (1 .. 16) := "TopSecret123456!";
      Bad_N     : Bytes_12;
   begin
      --  1. CuBit.Secure_Zero checks
      CuBit.Secure_Zero.Wipe_Bytes (Wipe_B);
      Check ((for all I in Wipe_B'Range => Wipe_B (I) = 0),
             "SEC-028.2: CuBit.Secure_Zero.Wipe_Bytes zeroes all bytes");
      CuBit.Secure_Zero.Wipe_String (Wipe_S);
      Check ((for all I in Wipe_S'Range => Wipe_S (I) = ASCII.NUL),
             "SEC-028.2: CuBit.Secure_Zero.Wipe_String zeroes all characters");

      --  2. Inactive shield fails closed
      SRS.Seal_Entry (Ctx, 7, Tier_Domain, 1, Name_B, Secret_B, Ent1, St);
      Check (St = SRS.Shield_Inactive and then SRS.Entry_Is_Cleared (Ent1),
             "SEC-029.5: Inactive Shield_Context refuses Seal_Entry");

      --  3. Seal & dormant RAM scan (zero plaintext substring in heap entry)
      SRS.Init_Context (Ctx, Key, Prefix);
      SRS.Seal_Entry (Ctx, 7, Tier_Domain, 1, Name_B, Secret_B, Ent1, St);
      Check (St = SRS.OK and then Ent1.Active and then Ent1.Plain_Len = Secret_B'Length
             and then Ctx.Counter = 1,
             "SEC-029.5: Seal_Entry encrypts dormant secret and increments counter");
      Check (not Contains_Subsequence (Ent1.Ciphertext, Secret_B),
             "SEC-029.5: Dormant Shielded_Entry holds zero plaintext secret bytes");

      --  4. Unseal round-trip + zeroed tail
      SRS.Unseal_Entry (Ctx, 7, Tier_Domain, 1, Name_B, Ent1, Out_Buf, Out_Len, St);
      Check (St = SRS.OK and then Out_Len = Secret_B'Length
             and then Out_Buf (0 .. Secret_B'Length - 1) = Secret_B
             and then SRS.All_Zero (Out_Buf (Secret_B'Length .. Out_Buf'Last)),
             "SEC-029.5: Unseal_Entry recovers exact secret with zeroed tail");

      --  5. Monotonic non-repeating nonce on re-seal
      SRS.Seal_Entry (Ctx, 7, Tier_Domain, 1, Name_B, Secret_B, Ent2, St);
      Check (St = SRS.OK and then Ctx.Counter = 2 and then Ent2.Nonce /= Ent1.Nonce
             and then Ent2.Ciphertext /= Ent1.Ciphertext,
             "SEC-029.5: Re-seal uses fresh monotonic nonce and distinct ciphertext");

      --  6. Cross-domain / cross-tier / cross-slot / cross-name / tamper AAD failures zeroize output
      SRS.Unseal_Entry (Ctx, 8, Tier_Domain, 1, Name_B, Ent1, Out_Buf, Out_Len, St);
      Check (St = SRS.Authentication_Failed and then Out_Len = 0 and then SRS.All_Zero (Out_Buf),
             "SEC-029.5: Wrong Domain_Word fails auth and zeroes output");
      SRS.Unseal_Entry (Ctx, 7, Tier_Vault, 1, Name_B, Ent1, Out_Buf, Out_Len, St);
      Check (St = SRS.Authentication_Failed and then Out_Len = 0 and then SRS.All_Zero (Out_Buf),
             "SEC-029.5: Wrong Vault_Tier fails auth and zeroes output");
      SRS.Unseal_Entry (Ctx, 7, Tier_Domain, 2, Name_B, Ent1, Out_Buf, Out_Len, St);
      Check (St = SRS.Authentication_Failed and then Out_Len = 0 and then SRS.All_Zero (Out_Buf),
             "SEC-029.5: Wrong Slot_Idx fails auth and zeroes output");
      SRS.Unseal_Entry (Ctx, 7, Tier_Domain, 1, Other_N, Ent1, Out_Buf, Out_Len, St);
      Check (St = SRS.Authentication_Failed and then Out_Len = 0 and then SRS.All_Zero (Out_Buf),
             "SEC-029.5: Wrong secret Name fails auth and zeroes output");

      Ent2.Ciphertext (0) := Ent2.Ciphertext (0) xor 16#01#;
      SRS.Unseal_Entry (Ctx, 7, Tier_Domain, 1, Name_B, Ent2, Out_Buf, Out_Len, St);
      Check (St = SRS.Authentication_Failed and then Out_Len = 0 and then SRS.All_Zero (Out_Buf),
             "SEC-029.5: 1-bit ciphertext tamper fails auth and zeroes output");

      --  7. Builder P-384 signing scalar RAM shielding
      SRS.Seal_Scalar (Ctx, 0, Tier_System, Scalar_In, Sc_Seal, St);
      Check (St = SRS.OK and then Sc_Seal.Active
             and then not Contains_Subsequence (Sc_Seal.Ciphertext, Scalar_In),
             "SEC-029.5: Builder P-384 Leaf_Key is encrypted in RAM (zero plaintext scalar)");
      SRS.Unseal_Scalar (Ctx, 0, Tier_System, Sc_Seal, Sc_Out, St);
      Check (St = SRS.OK and then Sc_Out = Scalar_In,
             "SEC-029.5: Builder Leaf_Key unseals cleanly under matching System context");
      SRS.Unseal_Scalar (Ctx, 0, Tier_Domain, Sc_Seal, Sc_Out, St);
      Check (St = SRS.Authentication_Failed and then SRS.All_Zero (Sc_Out),
             "SEC-029.5: Builder Leaf_Key refuses wrong tier and zeroes output");

      --  8. Nonce exhaustion fails closed at Unsigned_64'Last
      Ctx.Counter := Unsigned_64'Last;
      SRS.Next_Nonce (Ctx, Bad_N, St);
      Check (St = SRS.Nonce_Exhausted and then SRS.All_Zero (Bad_N),
             "SEC-029.5: Nonce counter exhaustion fails closed");

      --  9. Clear_Context / Clear_Entry / Clear_Scalar wipe all bytes
      SRS.Clear_Entry (Ent1);
      SRS.Clear_Scalar (Sc_Seal);
      SRS.Clear_Context (Ctx);
      Check (SRS.Entry_Is_Cleared (Ent1) and then SRS.Scalar_Is_Cleared (Sc_Seal)
             and then SRS.Context_Is_Cleared (Ctx),
             "SEC-029.5: Clear_Context/Entry/Scalar zeroize all state");
      Secrets_Vault.Zeroize (Scalar_In);
      Secrets_Vault.Zeroize (Sc_Out);
   end Test_RAM_Shield_And_Secure_Zero;

   procedure Test_Identity_Policy_And_CBVT_Codec is
      package SP  renames CuBit.Secrets_Protocol;
      package SIP renames Secrets_Identity_Policy;
      package SCC renames Secrets_CBVT_Codec;
      use type SCC.Codec_Status;

      function Make_Rule (R : Unsigned_8; P : String) return SIP.Scope_Rule is
         Res : SIP.Scope_Rule := SIP.Empty_Scope;
      begin
         Res.Rights := R;
         Res.Len := P'Length;
         Res.Pattern (1 .. P'Length) := P;
         return Res;
      end Make_Rule;

      function Make_Target (Role : Unsigned_32; Port : Unsigned_16; Peer : String) return SIP.Egress_Target is
         Res : SIP.Egress_Target := SIP.Empty_Target;
      begin
         Res.Active := True;
         Res.Transport_Role := Role;
         Res.Port := Port;
         Res.Peer_Len := Peer'Length;
         Res.Peer (1 .. Peer'Length) := Peer;
         return Res;
      end Make_Target;

      T         : SIP.Process_Table;
      Mail_ID   : constant SIP.Identity_String := SIP.Make_Identity ("com.cubit-os.mail");
      Sib_ID    : constant SIP.Identity_String := SIP.Make_Identity ("com.cubit-os.feeds");
      Mail_Sc   : SIP.Scope_Array := [others => SIP.Empty_Scope];
      Sib_Sc    : SIP.Scope_Array := [others => SIP.Empty_Scope];
      OK, Found : Boolean;
      Proc      : SIP.Process_Entry;
      RP        : SIP.Read_Permit;
      EP        : SIP.Egress_Permit;
      STP       : SIP.Status_Permit;
      SU_Grant  : SIP.Step_Up_Grant;
      SUP       : SIP.Step_Up_Permit;
      Targets   : SIP.Target_List := [others => SIP.Empty_Target];
      Buf       : Byte_Seq (0 .. 2047) := [others => 0];
      Pos, Len  : N32;
      Cnt       : Natural;
      C_Stat    : SCC.Codec_Status;
      Item_In, Item_Out : SCC.Plain_Entry;
   begin
      --  1. Pattern matching & boundary soundness
      Check (SIP.Pattern_Matches ("mail/acc-*", "mail/acc-1"),
             "SEC-029.1: prefix wildcard matches mail/acc-1");
      Check (not SIP.Pattern_Matches ("mail/acc-*", "mail/cache-key"),
             "SEC-029.1: mail/acc-* rejects mail/cache-key");
      Check (not SIP.Pattern_Matches ("mail/*", "mailbox/acc-1"),
             "SEC-029.1: mail/* rejects mailbox/acc-1 (slash boundary)");
      Check (SIP.Pattern_Matches ("mail/cache-key", "mail/cache-key")
             and then not SIP.Pattern_Matches ("mail/cache-key", "mail/cache-key2"),
             "SEC-029.1: exact pattern matches only exact name");

      --  2. Register mail.app (PID 100) and sibling feeds.app (PID 101) in same domain 7
      Mail_Sc (1) := Make_Rule (SP.Right_Delegate_Egress, "mail/acc-*");
      Mail_Sc (2) := Make_Rule (SP.Right_Write_Only or SP.Right_Read, "mail/cache-key");
      SIP.Register_Process (T, 100, 7, Mail_ID, Mail_Sc, 2, OK);
      Check (OK and then SIP.Has_Process (T, 100),
             "SEC-029.1: Register mail.app PID 100");

      Sib_Sc (1) := Make_Rule (SP.Right_Read or SP.Right_Write_Only, "feeds/*");
      SIP.Register_Process (T, 101, 7, Sib_ID, Sib_Sc, 1, OK);
      Check (OK and then SIP.Has_Process (T, 101),
             "SEC-029.1: Register sibling feeds.app PID 101");

      --  3. mail.app holds zero Read right on mail/acc-1, but holds Delegate_Egress!
      SIP.Lookup_Process (T, 100, Found, Proc);
      Check (Found
             and then not SIP.Process_Has_Right (Proc, "mail/acc-1", SP.Right_Read)
             and then SIP.Process_Has_Right (Proc, "mail/acc-1", SP.Right_Delegate_Egress)
             and then SIP.Process_Has_Right (Proc, "mail/cache-key", SP.Right_Read),
             "SEC-029.1: mail.app has Delegate_Egress (zero Read) on mail/acc-1 and Read on mail/cache-key");

      Targets (1) := Make_Target (23, 993, "imap.fastmail.com");
      Targets (2) := Make_Target (23, 465, "smtp.fastmail.com");

      SIP.Request_Read_Permit
        (True, False, Proc.Active, Proc.Domain_Word = 7, True, False,
         SIP.Process_Has_Right (Proc, "mail/acc-1", SP.Right_Read),
         SIP.Is_Valid_Identity (Mail_ID), SIP.Identities_Equal (Proc.Pkg_ID, Mail_ID), RP);
      Check (not SIP.Is_Granted (RP),
             "SEC-029.1: mail.app refused Read_Permit on mail/acc-1");

      SIP.Request_Egress_Permit
        (True, False, Proc.Active, Proc.Domain_Word = 7, True, False,
         SIP.Process_Has_Right (Proc, "mail/acc-1", SP.Right_Delegate_Egress),
         SIP.Is_Valid_Identity (Mail_ID), SIP.Identities_Equal (Proc.Pkg_ID, Mail_ID),
         SIP.Targets_Allow (Targets, 2, 23, "imap.fastmail.com", 993), EP);
      Check (SIP.Is_Granted (EP),
             "SEC-029.1: mail.app granted Egress_Permit for allowed target (role 23, imap.fastmail.com:993)");

      SIP.Request_Egress_Permit
        (True, False, Proc.Active, Proc.Domain_Word = 7, True, False,
         SIP.Process_Has_Right (Proc, "mail/acc-1", SP.Right_Delegate_Egress),
         SIP.Is_Valid_Identity (Mail_ID), SIP.Identities_Equal (Proc.Pkg_ID, Mail_ID),
         SIP.Targets_Allow (Targets, 2, 23, "evil.example.com", 993), EP);
      Check (not SIP.Is_Granted (EP),
             "SEC-029.1: mail.app refused Egress_Permit for unapproved peer evil.example.com");

      --  4. Relaunch mail.app under NEW PID 200 -> SAME package identity keeps access!
      SIP.Revoke_Process (T, 100);
      Check (not SIP.Has_Process (T, 100), "SEC-029.1: Revoked old PID 100 removed");
      SIP.Register_Process (T, 200, 7, Mail_ID, Mail_Sc, 2, OK);
      SIP.Lookup_Process (T, 200, Found, Proc);
      Check (OK and then Found and then SIP.Identities_Equal (Proc.Pkg_ID, Mail_ID),
             "SEC-029.1: Relaunched mail.app PID 200 matches saved holder identity");

      --  5. Sibling app in SAME domain refused Status & Read on mail/acc-1
      SIP.Lookup_Process (T, 101, Found, Proc);
      SIP.Request_Status_Permit
        (False, Proc.Active, Proc.Domain_Word = 7, False, False,
         SIP.Process_Has_Any_Right (Proc, "mail/acc-1"), True,
         SIP.Identities_Equal (Proc.Pkg_ID, Mail_ID), STP);
      Check (not SIP.Is_Granted (STP),
             "SEC-029.1: Sibling feeds.app refused Status_Permit on mail/acc-1 (zero probing)");

      --  6. Step-Up 30s monotonic grant check
      SIP.Issue_Step_Up (SU_Grant, 200, 7, Tier_Vault, 10_000);
      SIP.Request_Step_Up_Permit
        (True, False, True, True, True, True,
         SIP.Step_Up_Valid (SU_Grant, 200, 7, Tier_Vault, 39_999), SUP);
      Check (SIP.Is_Granted (SUP), "SEC-029.3: Step-up valid inside 30s window");
      SIP.Request_Step_Up_Permit
        (True, False, True, True, True, True,
         SIP.Step_Up_Valid (SU_Grant, 200, 7, Tier_Vault, 40_000), SUP);
      Check (not SIP.Is_Granted (SUP), "SEC-029.3: Step-up expires strictly at +30s");

      --  7. Streaming CBVT v2 ("CBPL" v2) codec round-trip + tamper zero-on-failure
      SCC.Clear_Plain_Entry (Item_In);
      Item_In.Name_Len := 10;
      Item_In.Name (1 .. 10) := "mail/acc-1";
      Item_In.Holder_ID := Mail_ID;
      Item_In.Use_Revoked := False;
      Item_In.Value_Len := 12;
      Item_In.Value (0 .. 11) := To_Bytes ("app-pass-xyz");
      Item_In.Target_Count := 2;
      Item_In.Targets := Targets;

      SCC.Begin_Encode (Buf, Pos, C_Stat);
      Check (C_Stat = SCC.OK, "SEC-029.1: CBVT codec Begin_Encode OK");
      SCC.Append_Entry (Buf, Pos, Item_In, C_Stat);
      Check (C_Stat = SCC.OK, "SEC-029.1: CBVT codec Append_Entry OK");
      SCC.Finish_Encode (Buf, 1, Pos, Len, C_Stat);
      Check (C_Stat = SCC.OK and then Len = Pos, "SEC-029.1: CBVT codec Finish_Encode OK");

      SCC.Begin_Decode (Buf, Len, Cnt, Pos, C_Stat);
      Check (C_Stat = SCC.OK and then Cnt = 1, "SEC-029.1: CBVT codec Begin_Decode OK");
      SCC.Read_Next_Entry (Buf, Len, Pos, Item_Out, C_Stat);
      Check (C_Stat = SCC.OK
             and then Pos = Len
             and then Item_Out.Name_Len = 10
             and then Item_Out.Name (1 .. 10) = "mail/acc-1"
             and then SIP.Identities_Equal (Item_Out.Holder_ID, Mail_ID)
             and then Item_Out.Value_Len = 12
             and then Item_Out.Value (0 .. 11) = To_Bytes ("app-pass-xyz")
             and then Item_Out.Target_Count = 2
             and then SIP.Targets_Allow (Item_Out.Targets, Item_Out.Target_Count, 23, "smtp.fastmail.com", 465),
             "SEC-029.1: CBVT codec round-trips Holder_ID, Value, and Egress Targets");

      --  Truncated buffer fails closed and zeroes Item_Out
      Pos := SCC.Header_Bytes;
      SCC.Read_Next_Entry (Buf, Len - 3, Pos, Item_Out, C_Stat);
      Check (C_Stat = SCC.Truncated_Entry and then SCC.Entry_Is_Cleared (Item_Out),
             "SEC-029.1: Truncated CBVT payload fails closed and zeroizes output");
      SCC.Clear_Plain_Entry (Item_In);
      Secrets_Vault.Zeroize (Buf);
   end Test_Identity_Policy_And_CBVT_Codec;

   procedure Test_Secret_Egress_Splice is
      package SEP renames CuBit.Secret_Egress_Protocol;
      package SES renames Secret_Egress_Splice;
      use type SEP.Framing_Mode;
      use type SEP.Egress_Error;

      function Str_Of (Buf : SES.Splice_Buffer; Len : SES.Splice_Len_Type) return String is
         S : String (1 .. Len);
      begin
         for I in 0 .. Len - 1 loop
            S (I + 1) := Character'Val (Buf (I));
         end loop;
         return S;
      end Str_Of;

      function Make_Peer (S : String) return SES.Peer_Buffer is
         B : SES.Peer_Buffer := [others => 0];
      begin
         for I in 0 .. S'Length - 1 loop
            B (I) := Unsigned_8 (Character'Pos (S (S'First + I)));
         end loop;
         return B;
      end Make_Peer;

      function Make_Pkt
        (Port   : Unsigned_16;
         Mode   : SEP.Framing_Mode;
         Peer   : String;
         Prefix : String;
         Inner  : String;
         Secret : String;
         Suffix : String) return SES.Decoded_Packet
      is
         P : SES.Decoded_Packet := SES.Empty_Packet;
      begin
         P.Port             := Port;
         P.Mode             := Mode;
         P.Peer_Len         := Peer'Length;
         P.Prefix_Len       := Prefix'Length;
         P.Inner_Prefix_Len := Inner'Length;
         P.Secret_Len       := Secret'Length;
         P.Suffix_Len       := Suffix'Length;
         for I in 0 .. Peer'Length - 1 loop
            P.Peer (I) := Unsigned_8 (Character'Pos (Peer (Peer'First + I)));
         end loop;
         for I in 0 .. Prefix'Length - 1 loop
            P.Prefix (I) := Unsigned_8 (Character'Pos (Prefix (Prefix'First + I)));
         end loop;
         for I in 0 .. Inner'Length - 1 loop
            P.Inner_Prefix (I) := Unsigned_8 (Character'Pos (Inner (Inner'First + I)));
         end loop;
         for I in 0 .. Secret'Length - 1 loop
            P.Secret (I) := Unsigned_8 (Character'Pos (Secret (Secret'First + I)));
         end loop;
         for I in 0 .. Suffix'Length - 1 loop
            P.Suffix (I) := Unsigned_8 (Character'Pos (Suffix (Suffix'First + I)));
         end loop;
         return P;
      end Make_Pkt;

      CRLF    : constant String := ASCII.CR & ASCII.LF;
      Pkt     : SES.Decoded_Packet;
      Dec     : SES.Decoded_Packet;
      Wire    : SES.Wire_Buffer;
      Out_Buf : SES.Splice_Buffer;
      Out_Len : SES.Splice_Len_Type;
      St      : SEP.Egress_Error;
      Used    : Boolean;
      OK      : Boolean;
      Peer_Imap : constant SES.Peer_Buffer := Make_Peer ("imap.fastmail.com");
      Peer_Smtp : constant SES.Peer_Buffer := Make_Peer ("smtp.fastmail.com");
   begin
      --  1. Structured Template_IMAP_Login with '\' and '"' escaping + wire round-trip
      Pkt := Make_Pkt
        (993, SEP.Template_IMAP_Login, "imap.fastmail.com",
         "A001", "alice", "p""a\ss!9", CRLF);
      SES.Encode_Wire (Pkt, Wire);
      SES.Decode_Wire (Wire, Dec, OK);
      Check (OK and then Dec.Port = 993 and then Dec.Mode = SEP.Template_IMAP_Login,
             "SEC-029.6 Wave 4: Wire encode/decode round-trip (Template_IMAP_Login)");

      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 993,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Dec, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (OK and then St = SEP.Err_None and then Used
             and then Str_Of (Out_Buf, Out_Len) = "A001 LOGIN ""alice"" ""p\""a\\ss!9""" & CRLF,
             "SEC-029.6 Wave 4: Template_IMAP_Login generates exact RFC LOGIN line with escaping");

      --  2. Replay on same channel refused with Err_Already_Used & output zeroed
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 993,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Dec, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Already_Used and then Out_Len = 0
             and then (for all B of Out_Buf => B = 0),
             "SEC-029.2: One-shot Auth_Splice_Used blocks replay & zeroes output");

      --  3. Structured Template_SMTP_Auth_Plain (RFC 4616 Base64("\0alice\0secret"))
      Pkt := Make_Pkt
        (465, SEP.Template_SMTP_Auth_Plain, "smtp.fastmail.com",
         "", "alice", "secret", CRLF);
      SES.Encode_Wire (Pkt, Wire);
      SES.Decode_Wire (Wire, Dec, OK);
      Check (OK and then Dec.Mode = SEP.Template_SMTP_Auth_Plain,
             "SEC-029.6 Wave 4: Wire round-trip (Template_SMTP_Auth_Plain)");
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Smtp, Chan_Peer_Len => 17, Chan_Port => 465,
         Chan_Bytes_Tx => 512, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Dec, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (OK and then Str_Of (Out_Buf, Out_Len) = "AUTH PLAIN AGFsaWNlAHNlY3JldA==" & CRLF,
             "SEC-029.6 Wave 4: Template_SMTP_Auth_Plain matches exact RFC 4616 vector at Bytes_Tx=512");

      --  4. Structured Template_HTTP_Bearer (zero user-controlled prefix/inner_prefix)
      Pkt := Make_Pkt
        (443, SEP.Template_HTTP_Bearer, "imap.fastmail.com",
         "", "", "tok-1234", CRLF);
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 443,
         Chan_Bytes_Tx => 128, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (OK and then Str_Of (Out_Buf, Out_Len) = "Authorization: Bearer tok-1234" & CRLF,
             "SEC-029.6 Wave 4: Template_HTTP_Bearer generates exact Bearer header");

      --  4b. Structured Template_HTTP_Basic (Base64("alice:secret") = "YWxpY2U6c2VjcmV0")
      declare
         Basic_Pkt : constant SES.Decoded_Packet :=
           Make_Pkt (443, SEP.Template_HTTP_Basic, "imap.fastmail.com", "", "alice", "secret", CRLF);
         Bad_Colon : constant SES.Decoded_Packet :=
           Make_Pkt (443, SEP.Template_HTTP_Basic, "imap.fastmail.com", "", "alice:evil", "secret", CRLF);
      begin
         Used := False;
         SES.Authorize_And_Splice
           (Chan_Owner => 42, Chan_Established => True,
            Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 443,
            Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
            Pkt => Basic_Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
         Check (OK and then Str_Of (Out_Buf, Out_Len) = "Authorization: Basic YWxpY2U6c2VjcmV0" & CRLF,
                "SEC-029.6 Wave 4: Template_HTTP_Basic matches exact RFC 7617 Base64 vector");
         Used := False;
         SES.Authorize_And_Splice
           (Chan_Owner => 42, Chan_Established => True,
            Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 443,
            Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
            Pkt => Bad_Colon, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
         Check (not OK and then St = SEP.Err_Bad_Framing,
                "SEC-029.6 Wave 4: Template_HTTP_Basic REFUSES ':' injection in username");
      end;

      --  5. Wrong owner refused WITHOUT burning victim's channel
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 443,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 99,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Wrong_Owner and then not Used,
             "SEC-029.2: Wrong owner refused without burning victim's channel");

      --  6. Peer mismatch refused AND unconditionally burns Auth_Splice_Used
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Smtp, Chan_Peer_Len => 17, Chan_Port => 443,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Peer_Mismatch and then Used,
             "SEC-029.2: Peer mismatch refused & unconditionally burns Auth_Splice_Used");

      --  7. Port mismatch refused AND burns Auth_Splice_Used
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 993,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Port_Mismatch and then Used,
             "SEC-029.2: Port mismatch refused & burns Auth_Splice_Used");

      --  8. Pre-auth byte cap > 512 refused AND burns Auth_Splice_Used
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 443,
         Chan_Bytes_Tx => 513, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Pre_Auth_Exceeded and then Used,
             "SEC-029.2: Pre-auth Bytes_Tx=513 refused & burns Auth_Splice_Used");

      --  9. Protocol injection negative tests:
      --     (a) Verb/space/CRLF smuggling in IMAP tag rejected
      Pkt := Make_Pkt
        (993, SEP.Template_IMAP_Login, "imap.fastmail.com",
         "A001 LOGOUT", "alice", "pass", CRLF);
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 993,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Bad_Framing and then Used,
             "SEC-029.6 Wave 4: Verb/space smuggling in Template_IMAP_Login tag rejected");

      --     (b) Command smuggling in suffix rejected (only empty or exact CRLF allowed)
      Pkt := Make_Pkt
        (993, SEP.Template_IMAP_Login, "imap.fastmail.com",
         "A001", "alice", "pass", " BAD");
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 993,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Bad_Framing and then Used,
             "SEC-029.2: Non-CRLF smuggling in suffix rejected");

      --     (c) Non-empty prefix on Template_HTTP_Bearer rejected (zero caller-controlled prefix!)
      Pkt := Make_Pkt
        (443, SEP.Template_HTTP_Bearer, "imap.fastmail.com",
         "X-Evil: ", "", "pass", CRLF);
      Used := False;
      SES.Authorize_And_Splice
        (Chan_Owner => 42, Chan_Established => True,
         Chan_Peer => Peer_Imap, Chan_Peer_Len => 17, Chan_Port => 443,
         Chan_Bytes_Tx => 0, Auth_Splice_Used => Used, Client_PID => 42,
         Pkt => Pkt, Output => Out_Buf, Out_Len => Out_Len, Status => St, OK => OK);
      Check (not OK and then St = SEP.Err_Bad_Framing and then Used,
             "SEC-029.6 Wave 4: Freeform prefix injection on Template_HTTP_Bearer rejected");

      --     (d) Tampered wire reserved byte fails Decode_Wire & zeroes Dec
      Wire (12) := 1;
      SES.Decode_Wire (Wire, Dec, OK);
      Check (not OK and then Dec.Secret_Len = 0 and then (for all B of Dec.Secret => B = 0),
             "SEC-029.2: Malformed wire reserved byte fails Decode_Wire & zeroes packet");
      SES.Clear_Packet (Pkt);
   end Test_Secret_Egress_Splice;

   procedure Test_TPM2_Protocol_And_FIPS_ECDSA is
      package TP  renames TPM2_Protocol;
      package TPA renames TPM2_Policy_Authorize;
      package TPE renames TPM2_Policy_Authorize.ECDSA;
      use type TP.Byte_Array;

      Cmd      : TP.Byte_Array (0 .. 1_023) := [others => 0];
      Resp     : TP.Byte_Array (0 .. 1_023) := [others => 0];
      Len      : Natural := 0;
      Priv     : TP.Byte_Array (0 .. 511) := [others => 0];
      Pub      : TP.Byte_Array (0 .. 511) := [others => 0];
      Priv_Len : Natural := 0;
      Pub_Len  : Natural := 0;
      Sec_In   : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#40# + I)];
      Pol_Dig  : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#A0# + I)];
      Sec_Out  : TP.Bytes_32 := [others => 0];
      Hdl      : Unsigned_32 := 0;
      NV_Val   : Unsigned_64 := 0;
      OK       : Boolean := False;
   begin
      --  1. TPM2_CreatePrimary SRK + Parse handle
      TP.Build_Create_Primary_SRK (Cmd, Len);
      Check (Len = 67 and then Cmd (0) = 16#80# and then Cmd (1) = 16#02#
             and then Cmd (9) = 16#31#,
             "SEC-029.4: Build_Create_Primary_SRK wire header & length exact");

      Resp := [others => 0];
      Resp (0) := 16#80#; Resp (1) := 16#02#;
      Resp (5) := 18; -- size=18, rc=0
      Resp (10) := 16#80#; Resp (11) := 16#00#; Resp (12) := 16#00#; Resp (13) := 16#01#;
      TP.Parse_Create_Primary_Handle (Resp (0 .. 17), Hdl, OK);
      Check (OK and then Hdl = 16#8000_0001#,
             "SEC-029.4: Parse_Create_Primary_Handle extracts SRK handle");

      --  2. TPM2_Create (sealed 32B secret with & without policy) + Parse_Create_Blobs
      TP.Build_Create_Sealed (16#8000_0001#, Sec_In, False, Pol_Dig, Cmd, Len);
      Check (Len = 87, "SEC-029.4: Build_Create_Sealed (no policy) length = 87");
      TP.Build_Create_Sealed (16#8000_0001#, Sec_In, True, Pol_Dig, Cmd, Len);
      Check (Len = 119, "SEC-029.4: Build_Create_Sealed (with 32B policy) length = 119");

      --  Synthetic TPM2_Create response: Header(10) + paramSize(4) + priv(2+4) + pub(2+6) = 28
      Resp := [others => 0];
      Resp (0) := 16#80#; Resp (1) := 16#02#; Resp (5) := 28;
      Resp (13) := 14; -- paramSize = 14
      Resp (15) := 4;  -- priv len = 4
      Resp (16 .. 19) := [16#11#, 16#22#, 16#33#, 16#44#];
      Resp (21) := 6;  -- pub len = 6
      Resp (22 .. 27) := [16#AA#, 16#BB#, 16#CC#, 16#DD#, 16#EE#, 16#FF#];
      TP.Parse_Create_Blobs (Resp (0 .. 27), Priv, Priv_Len, Pub, Pub_Len, OK);
      Check (OK and then Priv_Len = 4 and then Pub_Len = 6
             and then Priv (0) = 16#11# and then Pub (5) = 16#FF#,
             "SEC-029.4: Parse_Create_Blobs extracts private & public blobs");

      --  3. TPM2_Load + TPM2_Unseal + Parse_Unseal_32 (valid + failure zeroing)
      TP.Build_Load (16#8000_0001#, Priv (0 .. 3), Pub (0 .. 5), Cmd, Len);
      Check (Len = 41, "SEC-029.4: Build_Load exact wire length = 31 + 4 + 6");
      TP.Build_Unseal (16#8000_0002#, TP.TPM_RS_PW, Cmd, Len);
      Check (Len = 27, "SEC-029.4: Build_Unseal exact wire length = 27");

      Resp := [others => 0];
      Resp (0) := 16#80#; Resp (1) := 16#02#; Resp (5) := 48;
      Resp (13) := 34; Resp (15) := 32;
      for I in 0 .. 31 loop Resp (16 + I) := Sec_In (I); end loop;
      TP.Parse_Unseal_32 (Resp (0 .. 47), Sec_Out, OK);
      Check (OK and then Sec_Out = Sec_In,
             "SEC-029.4: Parse_Unseal_32 recovers exact 32-byte secret");

      Resp (9) := 16#84#; -- TPM_RC_VALUE failure
      TP.Parse_Unseal_32 (Resp (0 .. 47), Sec_Out, OK);
      Check (not OK and then (for all B of Sec_Out => B = 0),
             "SEC-029.4: Parse_Unseal_32 zeroes Secret on TPM error");

      --  4. TPM2_NV_DefineSpace / NV_Increment / NV_Read_U64
      TP.Build_NV_Define_Counter (16#0140_0001#, Cmd, Len);
      Check (Len = 45, "SEC-029.4: Build_NV_Define_Counter length = 45");
      TP.Build_NV_Increment (16#0140_0001#, Cmd, Len);
      Check (Len = 31, "SEC-029.4: Build_NV_Increment length = 31");
      TP.Build_NV_Define_Counter (16#0140_0001#, Cmd, Len, Use_Policy => True, Policy_Digest => Pol_Dig);
      Check (Len = 77 and then Cmd (40) = 16#18# and then Cmd (42) = 32,
             "SEC-029.6: Build_NV_Define_Counter (Use_Policy) sets TPMA_NV_POLICYWRITE + 32B authPolicy");
      TP.Build_NV_Increment (16#0140_0001#, Cmd, Len,
                             Auth_Handle => 16#0140_0001#, Session_Handle => 16#0300_0001#);
      Check (Len = 31 and then Cmd (10) = 16#01# and then Cmd (22) = 16#03#,
             "SEC-029.6: Build_NV_Increment policy session binds Auth_Handle=NV_Index + Session_Handle");
      TP.Build_Start_Auth_Session (Pol_Dig, TP.TPM_SE_TRIAL, Cmd, Len);
      Check (Len = 59 and then Cmd (54) = TP.TPM_SE_TRIAL,
             "SEC-029.6: Build_Start_Auth_Session supports TPM_SE_TRIAL");
      TP.Build_Policy_PCR_Mask_SHA256 (16#0300_0001#, TP.Boot_PCR_Mask, Cmd, Len);
      Check (Len = 26 and then Cmd (23) = 16#95# and then Cmd (24) = 16#08#,
             "SEC-029.6: Build_Policy_PCR_Mask_SHA256 encodes Boot_PCR_Mask (PCRs 0,2,4,7,11)");
      TP.Build_NV_Read_U64 (16#0140_0001#, Cmd, Len);
      Check (Len = 35, "SEC-029.4: Build_NV_Read_U64 length = 35");

      --  Missing-file tamper detection against TPM NV floor
      Check (Secrets_Vault.Evaluate_Persistence_Startup (Blob_Present => False, TPM_NV_Floor => 0)
             = Secrets_Vault.Startup_Ephemeral_Unlocked
             and then Secrets_Vault.Evaluate_Persistence_Startup (Blob_Present => True, TPM_NV_Floor => 0)
             = Secrets_Vault.Startup_Persisted_Locked
             and then Secrets_Vault.Evaluate_Persistence_Startup (Blob_Present => False, TPM_NV_Floor => 3)
             = Secrets_Vault.Startup_Missing_Blob_Tamper
             and then not Secrets_Vault.Allow_Fresh_Vault_Creation (Any_Blob_Present => False, TPM_NV_Floor => 3)
             and then Secrets_Vault.Allow_Fresh_Vault_Creation (Any_Blob_Present => False, TPM_NV_Floor => 0),
             "SEC-029.6: Missing .cbvt/.bak with TPM NV floor > 0 flagged as tamper & refuses fresh create");

      --  Wave 3: TPM 2.0 Salted ECDH KDFa + AES-128-CFB parameter encryption
      declare
         package TSC renames TPM2_Session_Crypto;
         Z_X    : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#10# + I)];
         Qe_X   : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#40# + I)];
         SRK_X  : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#80# + I)];
         N_TPM  : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#A0# + I)];
         N_Cmd  : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#C0# + I)];
         Salt, S_Key : TP.Bytes_32 := [others => 0];
         A_Key, IV   : TSC.Bytes_16 := [others => 0];
         P36    : constant TP.Byte_Array (0 .. 35) := [for I in 0 .. 35 => Unsigned_8 (16#30# + I)];
         C36, D36 : TP.Byte_Array (0 .. 35) := [others => 0];
         P32    : constant TP.Bytes_32 := [for I in 0 .. 31 => Unsigned_8 (16#55#) xor Unsigned_8 (I)];
         C32, D32 : TP.Bytes_32 := [others => 0];
      begin
         TSC.Derive_Salt (Z_X, Qe_X, SRK_X, Salt);
         TSC.Derive_Session_Key (Salt, N_TPM, N_Cmd, S_Key);
         TSC.Derive_CFB_Key_IV (S_Key, N_Cmd, N_TPM, A_Key, IV);
         TSC.AES128_CFB_Encrypt (A_Key, IV, P36, C36);
         TSC.AES128_CFB_Decrypt (A_Key, IV, C36, D36);
         TSC.AES128_CFB_Encrypt (A_Key, IV, P32, C32);
         TSC.AES128_CFB_Decrypt (A_Key, IV, C32, D32);
         Check (C36 /= P36 and then D36 = P36 and then C32 /= P32 and then D32 = P32,
                "SEC-029.6 Wave 3: TPM2 KDFa + AES-128-CFB encrypts & roundtrips 36B inSensitive and 32B outData");

         TP.Build_Start_Salted_AES_Session (16#8000_0001#, N_Cmd, Qe_X, SRK_X, Cmd, Len);
         Check (Len = 131 and then Cmd (122) = TP.TPM_SE_HMAC and then Cmd (124) = 6,
                "SEC-029.6 Wave 3: Build_Start_Salted_AES_Session encodes 131B salted AES-128-CFB session");
         TP.Build_Create_Sealed_Encrypted (16#8000_0001#, C36, Pol_Dig, 16#0300_0001#, N_Cmd, Cmd, Len);
         Check (Len = 160 and then Cmd (65) = TP.TPMA_SESSION_DECRYPT,
                "SEC-029.6 Wave 3: Build_Create_Sealed_Encrypted encodes 160B 2-session TPMA_SESSION_DECRYPT");
         TP.Build_Unseal_Encrypted (16#8000_0002#, 16#0300_0001#, 16#0300_0002#, N_Cmd, Cmd, Len);
         Check (Len = 68 and then Cmd (65) = TP.TPMA_SESSION_ENCRYPT,
                "SEC-029.6 Wave 3: Build_Unseal_Encrypted encodes 68B 2-session TPMA_SESSION_ENCRYPT");
      end;

      Resp := [others => 0];
      Resp (0) := 16#80#; Resp (1) := 16#02#; Resp (5) := 24;
      Resp (13) := 10; Resp (15) := 8;
      Resp (22) := 16#01#; Resp (23) := 16#2A#; -- 0x012A = 298
      TP.Parse_NV_Read_U64 (Resp (0 .. 23), NV_Val, OK);
      Check (OK and then NV_Val = 298,
             "SEC-029.4: Parse_NV_Read_U64 decodes 64-bit big-endian monotonic counter");

      --  5. FIPS 186-5 ECDSA P-256 Policy_Approval_Record sign + encode/decode + verify + tamper
      declare
         D256   : constant SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half :=
           [0 => 16#12#, 1 => 16#34#, 31 => 16#7F#, others => 16#55#];
         K256   : constant SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half :=
           [0 => 16#21#, 1 => 16#43#, 31 => 16#33#, others => 16#66#];
         B40    : constant Byte_Seq (0 .. 39) := [for I in 0 .. 39 => Byte (I + 3)];
         Pub65  : Byte_Seq (0 .. 64) := [others => 0];
         Jac    : SPARKTLSCrypto.P256.Point.P256_Jacobian;
         Qx, Qy : Bytes_32 := [others => 0];
         R256, S256 : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
         Msg    : TPA.Signed_Message_Bytes;
         Dig256 : SPARKTLSCrypto.Hashing.SHA256.Digest;
         Rec, Dec : TPA.Policy_Approval_Record;
         Wire   : TPA.Record_Buffer;
         Sign_OK : Boolean := False;
      begin
         SPARKTLSCrypto.P256.Point.P256_Mulgen (Jac, D256, 32);
         SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
         SPARKTLSCrypto.P256.Point.P256_Encode (Pub65, Jac);
         for I in 0 .. 31 loop
            Qx (N32 (I)) := Pub65 (N32 (1 + I));
            Qy (N32 (I)) := Pub65 (N32 (33 + I));
         end loop;
         TPA.Build_Signing_Message (11, 5, Pol_Dig, Msg);
         SPARKTLSCrypto.Hashing.SHA256.Hash (Dig256, Msg);
         SPARKTLSCrypto.P256.ECDSA.Sign (Dig256, D256, K256, B40, R256, S256, Sign_OK);
         Rec := (Valid => True, Algorithm => TPA.Alg_ECDSA_P256, PCR => 11, Min_SVN => 5,
                 Authority_Key_ID => 16#CAFE_0256#, Approved_PCR11_SHA256 => Pol_Dig,
                 Signature => [others => 0], Signature_P384 => [others => 0]);
         for I in 0 .. 31 loop
            Rec.Signature (Index_64 (I))      := R256 (N32 (I));
            Rec.Signature (Index_64 (32 + I)) := S256 (N32 (I));
         end loop;
         TPA.Encode_Approval (Rec, Wire);
         TPA.Decode_Approval (Wire, Dec);
         Check (Sign_OK and then Dec.Valid
                and then Dec.Algorithm = TPA.Alg_ECDSA_P256
                and then TPE.Verify_Approval_ECDSA_P256 (Dec, Qx, Qy, 16#CAFE_0256#),
                "SEC-029.4: FIPS ECDSA P-256 Policy_Approval_Record verifies cleanly");
         Dec.Approved_PCR11_SHA256 (0) := Dec.Approved_PCR11_SHA256 (0) xor 16#FF#;
         Check (not TPE.Verify_Approval_ECDSA_P256 (Dec, Qx, Qy, 16#CAFE_0256#),
                "SEC-029.4: Tampered ECDSA P-256 Policy_Approval_Record REFUSED");
      end;

      --  6. FIPS 186-5 ECDSA P-384 Policy_Approval_Record sign + encode/decode + verify + tamper
      declare
         D384   : constant Byte_Seq (0 .. 47) := [0 => 16#22#, 47 => 16#11#, others => 16#44#];
         K384   : constant Byte_Seq (0 .. 47) := [0 => 16#33#, 47 => 16#77#, others => 16#55#];
         B56    : constant Byte_Seq (0 .. 55) := [for I in 0 .. 55 => Byte (I + 9)];
         Qx, Qy : Bytes_48 := [others => 0];
         R384, S384 : Bytes_48 := [others => 0];
         Msg    : TPA.Signed_Message_Bytes;
         Dig384 : SPARKTLSCrypto.Hashing.SHA384.Digest;
         Rec, Dec : TPA.Policy_Approval_Record;
         Wire   : TPA.Record_V2_Buffer;
         Sign_OK : Boolean := False;
      begin
         SPARKTLSCrypto.P384.ECDSA.Public_Key (D384, Qx, Qy);
         TPA.Build_Signing_Message (11, 7, Pol_Dig, Msg);
         SPARKTLSCrypto.Hashing.SHA384.Hash (Dig384, Msg);
         SPARKTLSCrypto.P384.ECDSA.Sign (Dig384, D384, K384, B56, R384, S384, Sign_OK);
         Rec := (Valid => True, Algorithm => TPA.Alg_ECDSA_P384, PCR => 11, Min_SVN => 7,
                 Authority_Key_ID => 16#CAFE_0384#, Approved_PCR11_SHA256 => Pol_Dig,
                 Signature => [others => 0], Signature_P384 => [others => 0]);
         for I in 0 .. 47 loop
            Rec.Signature_P384 (N32 (I))      := R384 (N32 (I));
            Rec.Signature_P384 (N32 (48 + I)) := S384 (N32 (I));
         end loop;
         TPA.Encode_Approval_P384 (Rec, Wire);
         TPA.Decode_Approval_P384 (Wire, Dec);
         Check (Sign_OK and then Dec.Valid
                and then Dec.Algorithm = TPA.Alg_ECDSA_P384
                and then TPE.Verify_Approval_ECDSA_P384 (Dec, Qx, Qy, 16#CAFE_0384#),
                "SEC-029.4: FIPS ECDSA P-384 Policy_Approval_Record verifies cleanly");
         Dec.Min_SVN := 8;
         Check (not TPE.Verify_Approval_ECDSA_P384 (Dec, Qx, Qy, 16#CAFE_0384#),
                "SEC-029.4: Tampered ECDSA P-384 Policy_Approval_Record REFUSED");
      end;
   end Test_TPM2_Protocol_And_FIPS_ECDSA;

   procedure Test_Secrets_Wire_Codec is
      package SWC renames Secrets_Wire_Codec;
      package SP  renames CuBit.Secrets_Protocol;
      package SEP renames CuBit.Secret_Egress_Protocol;
      package SIP renames Secrets_Identity_Policy;
      use type SEP.Framing_Mode;
   begin
      --  1. Delegate_Egress_Operation wire decoder: valid + CRLF injection + reserved byte refusal
      declare
         Raw : Byte_Seq (0 .. N32 (SP.Delegate_Request_Bytes) - 1) := [others => 0];
         Req : SWC.Decoded_Delegate_Request;
         OK  : Boolean := False;
         Nm  : constant String := "mail/imap";
         Pr  : constant String := "imap.example.com";
         Pfx : constant String := "A001";
         Usr : constant String := "user";
         Sfx : constant String := ASCII.CR & ASCII.LF;
      begin
         Raw (0) := 16#E1#; Raw (1) := 16#03#; --  993 LE
         Raw (2) := 0; --  Template_IMAP_Login
         Raw (3) := Byte (Nm'Length);
         Raw (4) := Byte (Pr'Length);
         Raw (5) := Byte (Sfx'Length);
         Raw (6) := Byte (Pfx'Length); Raw (7) := 0;
         Raw (8) := Byte (Usr'Length); Raw (9) := 0;
         for I in 1 .. Nm'Length loop Raw (N32 (SP.Del_Off_Name + I - 1)) := Byte (Character'Pos (Nm (I))); end loop;
         for I in 1 .. Pr'Length loop Raw (N32 (SP.Del_Off_Peer + I - 1)) := Byte (Character'Pos (Pr (I))); end loop;
         for I in 1 .. Pfx'Length loop Raw (N32 (SP.Del_Off_Prefix + I - 1)) := Byte (Character'Pos (Pfx (I))); end loop;
         for I in 1 .. Usr'Length loop Raw (N32 (SP.Del_Off_Inner_Prefix + I - 1)) := Byte (Character'Pos (Usr (I))); end loop;
         for I in 1 .. Sfx'Length loop Raw (N32 (SP.Del_Off_Suffix + I - 1)) := Byte (Character'Pos (Sfx (I))); end loop;

         SWC.Decode_Delegate_Request (Raw, Req, OK);
         Check (OK and then Req.Port = 993 and then Req.Mode = SEP.Template_IMAP_Login
                and then Req.Name (1 .. Req.Name_Len) = Nm
                and then Req.Peer (1 .. Req.Peer_Len) = Pr,
                "SEC-029.6 Wave 4: Decode_Delegate_Request parses structured Template_IMAP_Login");

         --  Inject space/CR into IMAP tag -> MUST refuse
         Raw (N32 (SP.Del_Off_Prefix + 2)) := 13;
         SWC.Decode_Delegate_Request (Raw, Req, OK);
         Check (not OK, "SEC-029.6: Decode_Delegate_Request REFUSES CR injection in tag");
         Raw (N32 (SP.Del_Off_Prefix + 2)) := Byte (Character'Pos ('0'));

         --  Non-zero reserved byte -> MUST refuse
         Raw (12) := 1;
         SWC.Decode_Delegate_Request (Raw, Req, OK);
         Check (not OK, "SEC-029.6: Decode_Delegate_Request REFUSES non-zero reserved header byte");
         Raw (12) := 0;

         --  Non-CRLF smuggling in suffix -> MUST refuse
         Raw (N32 (SP.Del_Off_Suffix)) := Byte (Character'Pos ('X'));
         SWC.Decode_Delegate_Request (Raw, Req, OK);
         Check (not OK, "SEC-029.6: Decode_Delegate_Request REFUSES command smuggling in suffix");
      end;

      --  2. Decode_Target_List & Decode_Process_Identity & Decode_Store_For_App
      declare
         Raw   : Byte_Seq (0 .. 511) := [others => 0];
         Name  : String (1 .. SP.Maximum_Name_Bytes);
         Val   : String (1 .. SP.Maximum_Value_Bytes);
         Tgts  : SIP.Target_List;
         H_ID  : SIP.Identity_String;
         Scps  : SIP.Scope_Array;
         OK    : Boolean;
         Nm    : constant String := "mail/smtp";
         Pr    : constant String := "smtp.example.com";
         Hid   : constant String := "com.cubit-os.mail";
         Sec   : constant String := "s3cr3t-pass!";
      begin
         for I in 1 .. Nm'Length loop Raw (N32 (I - 1)) := Byte (Character'Pos (Nm (I))); end loop;
         Raw (64) := 23; --  TLS role LE
         Raw (68) := 16#D1#; Raw (69) := 16#01#; --  465 LE
         Raw (70) := Byte (Pr'Length);
         Raw (71) := 0;
         for I in 1 .. Pr'Length loop Raw (72 + N32 (I - 1)) := Byte (Character'Pos (Pr (I))); end loop;
         SWC.Decode_Target_List (Raw, Nm'Length, 1, Name, Tgts, OK);
         Check (OK and then Tgts (1).Port = 465 and then Tgts (1).Transport_Role = 23,
                "SEC-029.6: Decode_Target_List validates pinned egress target");
         Raw (71) := 99; --  non-zero reserved byte
         SWC.Decode_Target_List (Raw, Nm'Length, 1, Name, Tgts, OK);
         Check (not OK, "SEC-029.6: Decode_Target_List REFUSES non-zero reserved byte");

         Raw := [others => 0];
         for I in 1 .. Hid'Length loop Raw (N32 (I - 1)) := Byte (Character'Pos (Hid (I))); end loop;
         Raw (64) := Byte (SP.Right_Delegate_Egress);
         Raw (65) := 6;
         for I in 1 .. 6 loop Raw (72 + N32 (I - 1)) := Byte (Character'Pos (String'("mail/*") (I))); end loop;
         SWC.Decode_Process_Identity (Raw, Hid'Length, 1, H_ID, Scps, OK);
         Check (OK and then H_ID.Len = Hid'Length and then Scps (1).Rights = SP.Right_Delegate_Egress,
                "SEC-029.6: Decode_Process_Identity validates Pkg_ID + glob scope");
         Raw (64) := 16#F0#; --  invalid rights bits
         SWC.Decode_Process_Identity (Raw, Hid'Length, 1, H_ID, Scps, OK);
         Check (not OK, "SEC-029.6: Decode_Process_Identity REFUSES invalid rights bits");

         Raw := [others => 0];
         for I in 1 .. Hid'Length loop Raw (N32 (SP.Store_App_Off_Holder + I - 1)) := Byte (Character'Pos (Hid (I))); end loop;
         Raw (N32 (SP.Store_App_Off_HLen)) := Byte (Hid'Length);
         for I in 1 .. Nm'Length loop Raw (N32 (SP.Store_App_Off_Name + I - 1)) := Byte (Character'Pos (Nm (I))); end loop;
         for I in 1 .. Sec'Length loop Raw (N32 (SP.Store_App_Off_Value + I - 1)) := Byte (Character'Pos (Sec (I))); end loop;
         SWC.Decode_Store_For_App (Raw, Nm'Length, Sec'Length, 0, H_ID, Name, Val, Tgts, OK);
         Check (OK and then Val (1 .. Sec'Length) = Sec,
                "SEC-029.6: Decode_Store_For_App parses valid enrollment payload");
         --  Bad control byte in secret value -> MUST fail AND zeroize Val!
         Raw (N32 (SP.Store_App_Off_Value + 2)) := 10;
         SWC.Decode_Store_For_App (Raw, Nm'Length, Sec'Length, 0, H_ID, Name, Val, Tgts, OK);
         Check (not OK and then (for all C of Val => C = Character'Val (0)),
                "SEC-029.6: Decode_Store_For_App REFUSES bad value and zeroizes output buffer");
      end;

      --  3. Encode_HW_Meta / Decode_HW_Meta lossless roundtrip + bad magic/len refusal
      declare
         M_In  : SWC.HW_Binding_Meta := SWC.Empty_HW_Meta;
         M_Out : SWC.HW_Binding_Meta;
         Buf   : SWC.HWMeta_Buffer;
         OK    : Boolean := False;
      begin
         M_In.FIDO2_Active   := True;
         M_In.FIDO2_Cred_Len := 32;
         M_In.FIDO2_Cred_ID (0) := 16#AA#;
         M_In.PIV_Active     := True;
         M_In.PIV_Peer_Len   := 65;
         M_In.PIV_Peer_Pub (0) := 16#04#;
         M_In.TPM_Active     := True;
         M_In.TPM_Priv_Len   := 120;
         M_In.TPM_Pub_Len    := 88;
         M_In.TPM_Priv (119) := 16#55#;
         M_In.TPM_Pub (87)   := 16#99#;
         SWC.Encode_HW_Meta (M_In, Buf);
         SWC.Decode_HW_Meta (Buf, M_Out, OK);
         Check (OK and then M_Out.FIDO2_Active and then M_Out.FIDO2_Cred_Len = 32
                and then M_Out.PIV_Active and then M_Out.PIV_Peer_Len = 65
                and then M_Out.TPM_Active and then M_Out.TPM_Priv (119) = 16#55#
                and then M_Out.TPM_Pub (87) = 16#99#,
                "SEC-029.6: Encode_HW_Meta / Decode_HW_Meta roundtrips losslessly");
         Buf (0) := 0;
         SWC.Decode_HW_Meta (Buf, M_Out, OK);
         Check (not OK, "SEC-029.6: Decode_HW_Meta REFUSES corrupted magic");
      end;
   end Test_Secrets_Wire_Codec;

   procedure Test_Dispatch_Guard_And_Passphrase_Strength is
      package SDG renames Secrets_Dispatch_Guard;
      package SP  renames CuBit.Secrets_Protocol;
      use type SP.Refusal;
      V : SDG.Dispatch_Verdict;
      P_Short  : constant Byte_Seq (0 .. 4)  := [for I in 0 .. 4 => Byte (Character'Pos ('a') + I)];
      P_Weak   : constant Byte_Seq (0 .. 7)  := [for I in 0 .. 7 => Byte (Character'Pos ('a') + I)];
      P_Fair   : constant Byte_Seq (0 .. 9)  :=
        [Character'Pos ('S'), Character'Pos ('e'), Character'Pos ('c'), Character'Pos ('r'),
         Character'Pos ('e'), Character'Pos ('t'), Character'Pos ('2'), Character'Pos ('0'),
         Character'Pos ('2'), Character'Pos ('6')];
      P_Strong : constant Byte_Seq (0 .. 15) :=
        [Character'Pos ('C'), Character'Pos ('u'), Character'Pos ('B'), Character'Pos ('i'),
         Character'Pos ('t'), Character'Pos ('-'), Character'Pos ('V'), Character'Pos ('a'),
         Character'Pos ('u'), Character'Pos ('l'), Character'Pos ('t'), Character'Pos ('!'),
         Character'Pos ('2'), Character'Pos ('0'), Character'Pos ('2'), Character'Pos ('6')];
   begin
      --  1. Tier_System isolation
      V := SDG.Check_Dispatch_Gate
        (SDG.Class_Secret_Data, Tier_System, Is_System_Domain => False,
         Is_Policy_Tagged => False, Is_Admin_Tagged => True, Has_Admin_Scope => True,
         Step_Up_Grant_Valid => True, Vault_Locked => False,
         Missing_Blob_Tamper => False, Caller_Claims_OK => True);
      Check (not V.Allowed and then V.Refusal = SP.Tier_Denied,
             "SEC-029.6 Wave 5: Dispatch guard REFUSES non-System Tier_System with Tier_Denied");

      --  2. Policy ops strictly System_Domain + Policy_Tag
      V := SDG.Check_Dispatch_Gate
        (SDG.Class_Policy_Admin, Tier_System, Is_System_Domain => True,
         Is_Policy_Tagged => False, Is_Admin_Tagged => True, Has_Admin_Scope => True,
         Step_Up_Grant_Valid => True, Vault_Locked => False,
         Missing_Blob_Tamper => False, Caller_Claims_OK => True);
      Check (not V.Allowed and then V.Refusal = SP.Not_Granted,
             "SEC-029.6 Wave 5: Dispatch guard REFUSES Policy op without Policy_Tag");

      V := SDG.Check_Dispatch_Gate
        (SDG.Class_Policy_Admin, Tier_System, Is_System_Domain => True,
         Is_Policy_Tagged => True, Is_Admin_Tagged => False, Has_Admin_Scope => False,
         Step_Up_Grant_Valid => False, Vault_Locked => True,
         Missing_Blob_Tamper => True, Caller_Claims_OK => False);
      Check (V.Allowed, "SEC-029.6 Wave 5: Dispatch guard ALLOWS System+Policy_Tag policy op");

      --  3. Missing_Blob_Tamper blocks secret/manage/step-up even if Vault_Locked=False
      V := SDG.Check_Dispatch_Gate
        (SDG.Class_Secret_Data, Tier_Domain, Is_System_Domain => False,
         Is_Policy_Tagged => False, Is_Admin_Tagged => True, Has_Admin_Scope => True,
         Step_Up_Grant_Valid => True, Vault_Locked => False,
         Missing_Blob_Tamper => True, Caller_Claims_OK => True);
      Check (not V.Allowed and then V.Refusal = SP.Vault_Locked,
             "SEC-029.6 Wave 5: Dispatch guard REFUSES secret ops on Missing_Blob_Tamper");

      --  4. Step-up op requires Admin_Tag + Admin_Scope + Step_Up_Grant
      V := SDG.Check_Dispatch_Gate
        (SDG.Class_Step_Up_Secret, Tier_Domain, Is_System_Domain => False,
         Is_Policy_Tagged => False, Is_Admin_Tagged => True, Has_Admin_Scope => True,
         Step_Up_Grant_Valid => False, Vault_Locked => False,
         Missing_Blob_Tamper => False, Caller_Claims_OK => True);
      Check (not V.Allowed and then V.Refusal = SP.Not_Granted,
             "SEC-029.6 Wave 5: Dispatch guard REFUSES Step_Up op without server-side grant");

      V := SDG.Check_Dispatch_Gate
        (SDG.Class_Step_Up_Secret, Tier_Domain, Is_System_Domain => False,
         Is_Policy_Tagged => False, Is_Admin_Tagged => True, Has_Admin_Scope => True,
         Step_Up_Grant_Valid => True, Vault_Locked => False,
         Missing_Blob_Tamper => False, Caller_Claims_OK => True);
      Check (V.Allowed, "SEC-029.6 Wave 5: Dispatch guard ALLOWS fully authorized Step_Up op");

      --  5. Passphrase strength classifier
      Check (Evaluate_Passphrase_Strength (P_Short) = Pass_Too_Short
             and then Evaluate_Passphrase_Strength (P_Weak) = Pass_Weak
             and then Evaluate_Passphrase_Strength (P_Fair) = Pass_Fair
             and then Evaluate_Passphrase_Strength (P_Strong) = Pass_Strong,
             "SEC-029.6 Wave 5: Evaluate_Passphrase_Strength classifies Too_Short/Weak/Fair/Strong");
   end Test_Dispatch_Guard_And_Passphrase_Strength;

begin
   Test_KDF_SHA384_And_SHA256;
   Test_3Tier_MultiSlot_Safe_Deposit_Box;
   Test_Secrets_Wire_Codec;
   Test_Unlock_Rate_Limiter;
   Test_Permits_And_Payload_Separation;
   Test_RAM_Shield_And_Secure_Zero;
   Test_Identity_Policy_And_CBVT_Codec;
   Test_Secret_Egress_Splice;
   Test_TPM2_Protocol_And_FIPS_ECDSA;
   Test_Dispatch_Guard_And_Passphrase_Strength;

   Ada.Text_IO.Put_Line
     ("secrets-vault:" & Natural'Image (Checks) & " checks," & Natural'Image (Failures) & " failed");
   if Failures > 0 then
      raise Program_Error;
   end if;
end Main;
