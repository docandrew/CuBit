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
with SPARKNaCl; use SPARKNaCl;
with Secrets_Vault; use Secrets_Vault;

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
   end Test_Permits_And_Payload_Separation;

begin
   Test_KDF_SHA384_And_SHA256;
   Test_3Tier_MultiSlot_Safe_Deposit_Box;
   Test_Unlock_Rate_Limiter;
   Test_Permits_And_Payload_Separation;

   Ada.Text_IO.Put_Line
     ("secrets-vault:" & Natural'Image (Checks) & " checks," & Natural'Image (Failures) & " failed");
   if Failures > 0 then
      raise Program_Error;
   end if;
end Main;
