------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secure_Zero;
with SPARKNaCl.AES;
with SPARKTLSCrypto.AES_GCM;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.HKDF;
with SPARKTLSCrypto.HKDF384;
with SPARKTLSCrypto.HMAC384;
with SPARKTLSCrypto.MAC;

package body Secrets_Vault with SPARK_Mode => On is

   Magic_0 : constant Byte := Character'Pos ('C');
   Magic_1 : constant Byte := Character'Pos ('B');
   Magic_2 : constant Byte := Character'Pos ('V');
   Magic_3 : constant Byte := Character'Pos ('T');
   Format_Version_V2 : constant Byte := 2;

   Flag_Hardware_Only   : constant Byte := 1;
   Flag_Builder_Payload : constant Byte := 2;
   Flag_Backup_Payload  : constant Byte := 4;
   Known_Header_Flags   : constant Byte :=
     Flag_Hardware_Only or Flag_Builder_Payload or Flag_Backup_Payload;

   procedure Put_U16_LE (Buf : in out Byte_Seq; Offset : N32; Val : Unsigned_16)
   with Pre => Buf'First = 0 and then Buf'Last >= 1 and then Offset <= Buf'Last - 1 is
   begin
      Buf (Offset)     := Byte (Val and 16#FF#);
      Buf (Offset + 1) := Byte (Shift_Right (Val, 8) and 16#FF#);
   end Put_U16_LE;

   procedure Put_U32_LE (Buf : in out Byte_Seq; Offset : N32; Val : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Last >= 3 and then Offset <= Buf'Last - 3 is
   begin
      Buf (Offset)     := Byte (Val and 16#FF#);
      Buf (Offset + 1) := Byte (Shift_Right (Val, 8) and 16#FF#);
      Buf (Offset + 2) := Byte (Shift_Right (Val, 16) and 16#FF#);
      Buf (Offset + 3) := Byte (Shift_Right (Val, 24) and 16#FF#);
   end Put_U32_LE;

   procedure Put_U64_LE (Buf : in out Byte_Seq; Offset : N32; Val : Unsigned_64)
   with Pre => Buf'First = 0 and then Buf'Last >= 7 and then Offset <= Buf'Last - 7 is
   begin
      for K in N32 range 0 .. 7 loop
         Buf (Offset + K) := Byte (Shift_Right (Val, Natural (K) * 8) and 16#FF#);
      end loop;
   end Put_U64_LE;

   function Get_U32_LE (Buf : Byte_Seq; Offset : N32) return Unsigned_32
   with Pre => Buf'First = 0 and then Buf'Last >= 3 and then Offset <= Buf'Last - 3 is
   begin
      return Unsigned_32 (Buf (Offset))
        or Shift_Left (Unsigned_32 (Buf (Offset + 1)), 8)
        or Shift_Left (Unsigned_32 (Buf (Offset + 2)), 16)
        or Shift_Left (Unsigned_32 (Buf (Offset + 3)), 24);
   end Get_U32_LE;

   function Get_U64_LE (Buf : Byte_Seq; Offset : N32) return Unsigned_64
   with Pre => Buf'First = 0 and then Buf'Last >= 7 and then Offset <= Buf'Last - 7 is
      Acc : Unsigned_64 := 0;
   begin
      for K in N32 range 0 .. 7 loop
         Acc := Acc or Shift_Left (Unsigned_64 (Buf (Offset + K)), Natural (K) * 8);
      end loop;
      return Acc;
   end Get_U64_LE;

   function Tier_Byte (T : Vault_Tier) return Byte is
     (case T is
         when Tier_System => 0,
         when Tier_Domain => 1,
         when Tier_Vault  => 2);

   function Slot_Kind_Byte (K : Slot_Kind) return Byte is
     (case K is
         when Slot_Unused       => 0,
         when Slot_Passphrase   => 1,
         when Slot_Hardware_Key => 2,
         when Slot_Recovery_Key => 3,
         when Slot_TPM_Boot     => 4);

   function Algo_Byte_Of (A : KDF_Algorithm) return Byte is
     (case A is
         when PBKDF2_HMAC_SHA256 => 1,
         when HKDF_SHA256        => 2,
         when PBKDF2_HMAC_SHA384 => 3,
         when HKDF_SHA384        => 4);

   function Valid_KDF_Params (Algo : KDF_Algorithm; Iterations : Unsigned_32) return Boolean is
     (case Algo is
         when PBKDF2_HMAC_SHA256 | PBKDF2_HMAC_SHA384 =>
            Iterations in Minimum_PBKDF2_Iterations .. Maximum_PBKDF2_Iterations,
         when HKDF_SHA256 | HKDF_SHA384 =>
            Iterations = 0);

   procedure Zeroize (Buf : out Byte_Seq) with SPARK_Mode => Off is
   begin
      if Buf'Length > 0 then
         CuBit.Secure_Zero.Wipe_Span (Buf'Address, Natural (Buf'Length));
      end if;
      pragma Inspection_Point (Buf);
   end Zeroize;

   procedure Next_Generation
     (Current : in  Unsigned_64;
      Next    : out Unsigned_64;
      OK      : out Boolean)
   is
   begin
      if Current = Unsigned_64'Last then
         Next := Current;
         OK := False;
      else
         Next := Current + 1;
         OK := True;
      end if;
   end Next_Generation;

   procedure Clear_Slot (Slot : out Wrapped_Slot) is
   begin
      Slot.Active     := False;
      Slot.Kind       := Slot_Unused;
      Slot.Algo       := PBKDF2_HMAC_SHA384;
      Slot.Iterations := 0;
      Zeroize (Slot.Salt);
      Zeroize (Slot.Wrap_Nonce);
      Zeroize (Slot.Wrapped_MK);
      Zeroize (Slot.Wrap_Tag);
   end Clear_Slot;

   procedure Clear_Slots (Slots : out Key_Slot_Array) is
   begin
      Slots := [others => <>];
      Clear_Slot (Slots (1));
      Clear_Slot (Slots (2));
      Clear_Slot (Slots (3));
      Clear_Slot (Slots (4));
   end Clear_Slots;

   ---------------------------------------------------------------------------
   --  1. FIPS 140-3 Key Derivation
   ---------------------------------------------------------------------------
   procedure Derive_Key_PBKDF2_SHA384
     (Passphrase : in  Byte_Seq;
      Salt       : in  Salt_Array;
      Iterations : in  Unsigned_32;
      Key        : out Vault_Key)
   is
      Salt_Block : Byte_Seq (0 .. 19) := [others => 0];
      U          : SPARKTLSCrypto.HMAC384.Digest_384;
      T          : SPARKTLSCrypto.HMAC384.Digest_384;
      Next_U     : SPARKTLSCrypto.HMAC384.Digest_384 := [others => 0];
   begin
      Salt_Block (0 .. 15) := Salt;
      Salt_Block (16) := 0;
      Salt_Block (17) := 0;
      Salt_Block (18) := 0;
      Salt_Block (19) := 1;

      SPARKTLSCrypto.HMAC384.HMAC_SHA_384 (U, Salt_Block, Passphrase);
      T := U;

      if Iterations > 1 then
         for Round in Unsigned_32 range 2 .. Iterations loop
            SPARKTLSCrypto.HMAC384.HMAC_SHA_384 (Next_U, U, Passphrase);
            U := Next_U;
            for I in T'Range loop
               T (I) := T (I) xor U (I);
            end loop;
         end loop;
      end if;

      --  NIST SP 800-132: first 32 bytes (256 bits) of the 48-byte block T_1.
      for I in Key'Range loop
         Key (I) := T (I);
      end loop;

      Zeroize (U);
      Zeroize (Next_U);
      Zeroize (T);
      Zeroize (Salt_Block);
      pragma Unreferenced (U, Next_U, T, Salt_Block);
   end Derive_Key_PBKDF2_SHA384;

   procedure Derive_Key_PBKDF2
     (Passphrase : in  Byte_Seq;
      Salt       : in  Salt_Array;
      Iterations : in  Unsigned_32;
      Key        : out Vault_Key)
   is
      Salt_Block : Byte_Seq (0 .. 19) := [others => 0];
      U          : SPARKTLSCrypto.Hashing.SHA256.Digest;
      T          : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Next_U     : SPARKTLSCrypto.Hashing.SHA256.Digest := [others => 0];
   begin
      Salt_Block (0 .. 15) := Salt;
      Salt_Block (16) := 0;
      Salt_Block (17) := 0;
      Salt_Block (18) := 0;
      Salt_Block (19) := 1;

      SPARKTLSCrypto.MAC.HMAC_SHA_256 (U, Salt_Block, Passphrase);
      T := U;

      if Iterations > 1 then
         for Round in Unsigned_32 range 2 .. Iterations loop
            SPARKTLSCrypto.MAC.HMAC_SHA_256 (Next_U, U, Passphrase);
            U := Next_U;
            for I in T'Range loop
               T (I) := T (I) xor U (I);
            end loop;
         end loop;
      end if;

      Key := T;
      Zeroize (U);
      Zeroize (Next_U);
      Zeroize (T);
      Zeroize (Salt_Block);
      pragma Unreferenced (U, Next_U, T, Salt_Block);
   end Derive_Key_PBKDF2;

   procedure Build_HKDF_Info
     (Domain_Word : Unsigned_64;
      Tier        : Vault_Tier;
      Info        : out Byte_Seq)
   with Pre => Info'First = 0 and then Info'Last = 24 is
   begin
      --  "cubit-secrets-v2" (16 bytes) || Domain_Word (8 bytes LE) || Tier (1 byte)
      Info :=
        [0  => Character'Pos ('c'), 1  => Character'Pos ('u'),
         2  => Character'Pos ('b'), 3  => Character'Pos ('i'),
         4  => Character'Pos ('t'), 5  => Character'Pos ('-'),
         6  => Character'Pos ('s'), 7  => Character'Pos ('e'),
         8  => Character'Pos ('c'), 9  => Character'Pos ('r'),
         10 => Character'Pos ('e'), 11 => Character'Pos ('t'),
         12 => Character'Pos ('s'), 13 => Character'Pos ('-'),
         14 => Character'Pos ('v'), 15 => Character'Pos ('2'),
         others => 0];
      Put_U64_LE (Info, 16, Domain_Word);
      Info (24) := Tier_Byte (Tier);
   end Build_HKDF_Info;

   procedure Zeroize_OKM384 (Buf : out SPARKTLSCrypto.HKDF384.OKM384_Seq)
   with Global => null, No_Inline,
        Post   => (for all I in Buf'Range => Buf (I) = 0);

   procedure Zeroize_OKM384 (Buf : out SPARKTLSCrypto.HKDF384.OKM384_Seq)
   with SPARK_Mode => Off is
   begin
      if Buf'Length > 0 then
         CuBit.Secure_Zero.Wipe_Span (Buf'Address, Natural (Buf'Length));
      end if;
      pragma Inspection_Point (Buf);
   end Zeroize_OKM384;

   procedure Zeroize_OKM (Buf : out SPARKTLSCrypto.HKDF.OKM_Seq)
   with Global => null, No_Inline,
        Post   => (for all I in Buf'Range => Buf (I) = 0);

   procedure Zeroize_OKM (Buf : out SPARKTLSCrypto.HKDF.OKM_Seq)
   with SPARK_Mode => Off is
   begin
      if Buf'Length > 0 then
         CuBit.Secure_Zero.Wipe_Span (Buf'Address, Natural (Buf'Length));
      end if;
      pragma Inspection_Point (Buf);
   end Zeroize_OKM;

   procedure Derive_Key_HKDF_SHA384
     (IKM         : in  Byte_Seq;
      Salt        : in  Salt_Array;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Key         : out Vault_Key)
   is
      PRK  : SPARKTLSCrypto.HKDF384.Digest_384;
      OKM  : SPARKTLSCrypto.HKDF384.OKM384_Seq (0 .. 31);
      Info : Byte_Seq (0 .. 24);
   begin
      Build_HKDF_Info (Domain_Word, Tier, Info);
      SPARKTLSCrypto.HKDF384.Extract (PRK, IKM, Salt);
      SPARKTLSCrypto.HKDF384.Expand (OKM, PRK, Info);
      for I in Key'Range loop
         Key (I) := OKM (I);
      end loop;
      Zeroize (PRK);
      Zeroize_OKM384 (OKM);
      pragma Unreferenced (PRK, OKM);
   end Derive_Key_HKDF_SHA384;

   procedure Derive_Key_HKDF
     (IKM         : in  Byte_Seq;
      Salt        : in  Salt_Array;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Key         : out Vault_Key)
   is
      PRK  : SPARKTLSCrypto.Hashing.SHA256.Digest;
      OKM  : SPARKTLSCrypto.HKDF.OKM_Seq (0 .. 31);
      Info : Byte_Seq (0 .. 24);
   begin
      Build_HKDF_Info (Domain_Word, Tier, Info);
      SPARKTLSCrypto.HKDF.Extract (PRK, IKM, Salt);
      SPARKTLSCrypto.HKDF.Expand (OKM, PRK, Info);
      for I in Key'Range loop
         Key (I) := OKM (I);
      end loop;
      Zeroize (PRK);
      Zeroize_OKM (OKM);
      pragma Unreferenced (PRK, OKM);
   end Derive_Key_HKDF;

   ---------------------------------------------------------------------------
   --  2. Multi-Keyslot Master Key Wrapping
   ---------------------------------------------------------------------------
   function Active_Slot_Count (Slots : Key_Slot_Array) return Slot_Count is
      Count : Slot_Count := 0;
   begin
      for S in Slot_Index loop
         pragma Loop_Invariant (Count < S);
         if Slots (S).Active and then Slots (S).Kind /= Slot_Unused then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Active_Slot_Count;

   function Slot_Mask (Slots : Key_Slot_Array) return Unsigned_32 is
      Mask : Unsigned_32 := 0;
   begin
      for S in Slot_Index loop
         if Slots (S).Active and then Slots (S).Kind /= Slot_Unused then
            Mask := Mask or Shift_Left (Unsigned_32 (1), Natural (Slot_Kind_Byte (Slots (S).Kind)));
         end if;
      end loop;
      return Mask;
   end Slot_Mask;

   --  42-byte slot AAD: "CBVT2-SLOT" (10) || Domain (8) || Tier (1) || Kind (1)
   --                    || Algo (1) || 0 (1) || Iterations (4) || Salt (16).
   --  Mutable payload Generation lives in the Envelope Header AAD so writing
   --  new secrets advances Generation without invalidating enrolled KEK slots.
   procedure Build_Slot_AAD
     (Domain_Word : Unsigned_64;
      Tier        : Vault_Tier;
      Kind        : Slot_Kind;
      Algo        : KDF_Algorithm;
      Iterations  : Unsigned_32;
      Salt        : Salt_Array;
      AAD         : out Byte_Seq)
   with Pre => AAD'First = 0 and then AAD'Last = 41 is
   begin
      AAD :=
        [0 => Character'Pos ('C'), 1 => Character'Pos ('B'),
         2 => Character'Pos ('V'), 3 => Character'Pos ('T'),
         4 => Character'Pos ('2'), 5 => Character'Pos ('-'),
         6 => Character'Pos ('S'), 7 => Character'Pos ('L'),
         8 => Character'Pos ('O'), 9 => Character'Pos ('T'),
         others => 0];
      Put_U64_LE (AAD, 10, Domain_Word);
      AAD (18) := Tier_Byte (Tier);
      AAD (19) := Slot_Kind_Byte (Kind);
      AAD (20) := Algo_Byte_Of (Algo);
      AAD (21) := 0;
      Put_U32_LE (AAD, 22, Iterations);
      AAD (26 .. 41) := Salt;
   end Build_Slot_AAD;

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
   is
      AAD     : Byte_Seq (0 .. 41);
      Buf     : Vault_Key := Master_Key;
      Tag     : Bytes_16;
      Ctx     : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      AES_Key : SPARKNaCl.AES.AES256_Key;
   begin
      Clear_Slot (Slot);
      if not Valid_KDF_Params (Algo, Iterations) then
         Zeroize (Buf);
         Status := Invalid_Parameters;
         return;
      end if;

      Build_Slot_AAD (Domain_Word, Tier, Kind, Algo, Iterations, Salt, AAD);
      SPARKNaCl.AES.Construct (AES_Key, KEK);
      SPARKTLSCrypto.AES_GCM.Prepare_256 (Ctx, AES_Key);
      SPARKNaCl.AES.Sanitize (AES_Key);

      SPARKTLSCrypto.AES_GCM.Encrypt_Prepared
        (Buf     => Buf,
         Tag     => Tag,
         N       => Wrap_Nonce,
         Context => Ctx,
         AAD     => AAD);
      SPARKTLSCrypto.AES_GCM.Clear (Ctx);

      Slot :=
        (Active     => True,
         Kind       => Kind,
         Algo       => Algo,
         Iterations => Iterations,
         Salt       => Salt,
         Wrap_Nonce => Wrap_Nonce,
         Wrapped_MK => Buf,
         Wrap_Tag   => Tag);
      Zeroize (Buf);
      Status := OK;
   end Wrap_Master_Key;

   procedure Unwrap_Master_Key
     (Slot        : in  Wrapped_Slot;
      KEK         : in  Vault_Key;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Vault_Tier;
      Master_Key  : out Vault_Key;
      Status      : out Seal_Status)
   is
      AAD     : Byte_Seq (0 .. 41);
      Buf     : Vault_Key := Slot.Wrapped_MK;
      Ctx     : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      AES_Key : SPARKNaCl.AES.AES256_Key;
      Dec_OK  : Boolean := False;
   begin
      Master_Key := [others => 0];
      if not Slot.Active or else Slot.Kind = Slot_Unused
        or else not Valid_KDF_Params (Slot.Algo, Slot.Iterations)
      then
         Zeroize (Buf);
         Status := Invalid_Parameters;
         return;
      end if;

      Build_Slot_AAD
        (Domain_Word, Tier, Slot.Kind, Slot.Algo, Slot.Iterations, Slot.Salt, AAD);
      SPARKNaCl.AES.Construct (AES_Key, KEK);
      SPARKTLSCrypto.AES_GCM.Prepare_256 (Ctx, AES_Key);
      SPARKNaCl.AES.Sanitize (AES_Key);

      SPARKTLSCrypto.AES_GCM.Decrypt_Prepared
        (Buf     => Buf,
         Tag     => Slot.Wrap_Tag,
         N       => Slot.Wrap_Nonce,
         Context => Ctx,
         AAD     => AAD,
         Status  => Dec_OK);
      SPARKTLSCrypto.AES_GCM.Clear (Ctx);

      if not Dec_OK then
         Zeroize (Buf);
         Master_Key := [others => 0];
         Status := Authentication_Failed;
         return;
      end if;

      Master_Key := Buf;
      Zeroize (Buf);
      Status := OK;
   end Unwrap_Master_Key;

   ---------------------------------------------------------------------------
   --  3. CBVT v2 Envelope Seal / Inspect / Unseal
   ---------------------------------------------------------------------------
   procedure Serialize_Slot (Slot : Wrapped_Slot; Buf : in out Byte_Seq; Offset : N32)
   with Pre => Buf'First = 0 and then Buf'Last >= Slot_Bytes - 1
               and then Offset <= Buf'Last - Slot_Bytes + 1 is
   begin
      for K in N32 range 0 .. Slot_Bytes - 1 loop
         Buf (Offset + K) := 0;
      end loop;
      Buf (Offset)     := Slot_Kind_Byte (Slot.Kind);
      Buf (Offset + 1) := Algo_Byte_Of (Slot.Algo);
      Put_U16_LE (Buf, Offset + 2, 0);
      Put_U32_LE (Buf, Offset + 4, Slot.Iterations);
      for K in N32 range 0 .. 15 loop
         Buf (Offset + 8 + K) := Slot.Salt (K);
      end loop;
      for K in N32 range 0 .. 11 loop
         Buf (Offset + 24 + K) := Slot.Wrap_Nonce (K);
      end loop;
      for K in N32 range 0 .. 31 loop
         Buf (Offset + 36 + K) := Slot.Wrapped_MK (K);
      end loop;
      for K in N32 range 0 .. 15 loop
         Buf (Offset + 68 + K) := Slot.Wrap_Tag (K);
      end loop;
   end Serialize_Slot;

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
   is
      S_Count    : constant Slot_Count := Active_Slot_Count (Slots);
      Plain_Len  : constant N32 := Plaintext'Length;
      AAD_Len    : constant N32 := Header_Bytes + N32 (S_Count) * Slot_Bytes;
      Total_Need : constant N32 := AAD_Len + Plain_Len + Tag_Bytes;
      Flags_Byte : constant Byte :=
        (if Require_Hardware_Only then Flag_Hardware_Only else 0)
        or (case Kind is
               when Payload_Vault_Table    => 0,
               when Payload_Builder_Key    => Flag_Builder_Payload,
               when Payload_Backup_Archive => Flag_Backup_Payload);
      Ctx        : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      Tag        : Bytes_16;
      Written    : Slot_Count := 0;
   begin
      Blob := [others => 0];
      Blob_Len := 0;

      if S_Count = 0 then
         Status := Invalid_Parameters;
         return;
      end if;
      if Require_Hardware_Only and then S_Count < 2 then
         Status := Invalid_Parameters;
         return;
      end if;
      for S in Slot_Index loop
         if Slots (S).Active then
            if Slots (S).Kind = Slot_Unused
              or else not Valid_KDF_Params (Slots (S).Algo, Slots (S).Iterations)
            then
               Status := Invalid_Parameters;
               return;
            end if;
         end if;
      end loop;
      if Blob'Length < Total_Need then
         Status := Buffer_Too_Small;
         return;
      end if;

      --  Build authenticated 64-byte header + serialized keyslots.
      Blob (0) := Magic_0;
      Blob (1) := Magic_1;
      Blob (2) := Magic_2;
      Blob (3) := Magic_3;
      Blob (4) := Format_Version_V2;
      Blob (5) := Tier_Byte (Tier);
      Blob (6) := Byte (S_Count);
      Blob (7) := Flags_Byte;
      Put_U64_LE (Blob, 8, Domain_Word);
      Put_U64_LE (Blob, 16, Generation);
      for K in N32 range 0 .. 11 loop
         Blob (24 + K) := Data_Nonce (K);
      end loop;
      Put_U32_LE (Blob, 36, Unsigned_32 (Plain_Len));

      for S in Slot_Index loop
         pragma Loop_Invariant (Written <= S_Count);
         if Slots (S).Active and then Written < S_Count then
            Serialize_Slot (Slots (S), Blob, Header_Bytes + N32 (Written) * Slot_Bytes);
            Written := Written + 1;
         end if;
      end loop;

      declare
         AAD_Slice    : constant Byte_Seq (0 .. AAD_Len - 1) := Blob (0 .. AAD_Len - 1);
         Cipher_Slice : Byte_Seq (0 .. Plain_Len - 1) := Plaintext;
         AES_Key      : SPARKNaCl.AES.AES256_Key;
      begin
         SPARKNaCl.AES.Construct (AES_Key, Master_Key);
         SPARKTLSCrypto.AES_GCM.Prepare_256 (Ctx, AES_Key);
         SPARKNaCl.AES.Sanitize (AES_Key);
         SPARKTLSCrypto.AES_GCM.Encrypt_Prepared
           (Buf     => Cipher_Slice,
            Tag     => Tag,
            N       => Data_Nonce,
            Context => Ctx,
            AAD     => AAD_Slice);
         for I in N32 range 0 .. Plain_Len - 1 loop
            Blob (AAD_Len + I) := Cipher_Slice (I);
         end loop;
         Zeroize (Cipher_Slice);
      end;
      SPARKTLSCrypto.AES_GCM.Clear (Ctx);

      for K in N32 range 0 .. Tag_Bytes - 1 loop
         Blob (AAD_Len + Plain_Len + K) := Tag (K);
      end loop;
      Blob_Len := Total_Need;
      Status := OK;
   end Seal_V2;

   procedure Inspect_Header_V2
     (Blob   : in  Byte_Seq;
      Header : out Envelope_Header;
      Status : out Seal_Status)
   is
      Raw_Tier  : Byte;
      Raw_Slots : Byte;
      Raw_Flags : Byte;
      Raw_PLen  : Unsigned_32;
      S_Count   : Slot_Count;
      AAD_Len   : N32;
   begin
      Header :=
        (Tier                  => Tier_Domain,
         Kind                  => Payload_Vault_Table,
         Domain_Word           => 0,
         Generation            => 0,
         Require_Hardware_Only => False,
         Data_Nonce            => [others => 0],
         Plain_Len             => 0,
         Slot_Total            => 0,
         Slots                 => <>);
      Clear_Slots (Header.Slots);

      if Blob'Length < Minimum_Blob_Bytes then
         Status := Malformed_Blob;
         return;
      end if;

      if Blob (0) /= Magic_0 or else Blob (1) /= Magic_1
        or else Blob (2) /= Magic_2 or else Blob (3) /= Magic_3
      then
         Status := Malformed_Blob;
         return;
      end if;

      if Blob (4) /= Format_Version_V2 then
         Status := Unsupported_Version;
         return;
      end if;

      Raw_Tier := Blob (5);
      case Raw_Tier is
         when 0 => Header.Tier := Tier_System;
         when 1 => Header.Tier := Tier_Domain;
         when 2 => Header.Tier := Tier_Vault;
         when others =>
            Status := Malformed_Blob;
            return;
      end case;

      Raw_Slots := Blob (6);
      if Raw_Slots < 1 or else Natural (Raw_Slots) > Max_Key_Slots then
         Status := Malformed_Blob;
         return;
      end if;
      S_Count := Slot_Count (Raw_Slots);

      Raw_Flags := Blob (7);
      if (Raw_Flags and (not Known_Header_Flags)) /= 0 then
         Status := Malformed_Blob;
         return;
      end if;
      if (Raw_Flags and Flag_Builder_Payload) /= 0
        and then (Raw_Flags and Flag_Backup_Payload) /= 0
      then
         Status := Malformed_Blob;
         return;
      end if;
      Header.Require_Hardware_Only := (Raw_Flags and Flag_Hardware_Only) /= 0;
      Header.Kind :=
        (if (Raw_Flags and Flag_Builder_Payload) /= 0 then
            Payload_Builder_Key
         elsif (Raw_Flags and Flag_Backup_Payload) /= 0 then
            Payload_Backup_Archive
         else
            Payload_Vault_Table);
      if Header.Require_Hardware_Only and then S_Count < 2 then
         Status := Malformed_Blob;
         return;
      end if;
      for K in N32 range 40 .. Header_Bytes - 1 loop
         if Blob (K) /= 0 then
            Status := Malformed_Blob;
            return;
         end if;
      end loop;

      AAD_Len := Header_Bytes + N32 (S_Count) * Slot_Bytes;
      Raw_PLen := Get_U32_LE (Blob, 36);
      if Raw_PLen < 2 or else Raw_PLen > Unsigned_32 (Maximum_Payload_Bytes) then
         Status := Malformed_Blob;
         return;
      end if;
      if Blob'Length /= AAD_Len + N32 (Raw_PLen) + Tag_Bytes then
         Status := Malformed_Blob;
         return;
      end if;

      Header.Domain_Word := Get_U64_LE (Blob, 8);
      Header.Generation := Get_U64_LE (Blob, 16);
      for K in N32 range 0 .. 11 loop
         Header.Data_Nonce (K) := Blob (24 + K);
      end loop;

      for S in 1 .. S_Count loop
         declare
            Off  : constant N32 := Header_Bytes + N32 (S - 1) * Slot_Bytes;
            KB   : constant Byte := Blob (Off);
            AB   : constant Byte := Blob (Off + 1);
            Iter : constant Unsigned_32 := Get_U32_LE (Blob, Off + 4);
            Sl   : Wrapped_Slot;
         begin
            Clear_Slot (Sl);
            case KB is
               when 1 => Sl.Kind := Slot_Passphrase;
               when 2 => Sl.Kind := Slot_Hardware_Key;
               when 3 => Sl.Kind := Slot_Recovery_Key;
               when 4 => Sl.Kind := Slot_TPM_Boot;
               when others =>
                  Clear_Slots (Header.Slots);
                  Header.Plain_Len := 0;
                  Header.Slot_Total := 0;
                  Status := Malformed_Blob;
                  return;
            end case;
            case AB is
               when 1 => Sl.Algo := PBKDF2_HMAC_SHA256;
               when 2 => Sl.Algo := HKDF_SHA256;
               when 3 => Sl.Algo := PBKDF2_HMAC_SHA384;
               when 4 => Sl.Algo := HKDF_SHA384;
               when others =>
                  Clear_Slots (Header.Slots);
                  Header.Plain_Len := 0;
                  Header.Slot_Total := 0;
                  Status := Unsupported_Algorithm;
                  return;
            end case;
            if not Valid_KDF_Params (Sl.Algo, Iter) then
               Clear_Slots (Header.Slots);
               Header.Plain_Len := 0;
               Header.Slot_Total := 0;
               Status := Malformed_Blob;
               return;
            end if;
            Sl.Active := True;
            Sl.Iterations := Iter;
            for K in N32 range 0 .. 15 loop
               Sl.Salt (K) := Blob (Off + 8 + K);
            end loop;
            for K in N32 range 0 .. 11 loop
               Sl.Wrap_Nonce (K) := Blob (Off + 24 + K);
            end loop;
            for K in N32 range 0 .. 31 loop
               Sl.Wrapped_MK (K) := Blob (Off + 36 + K);
            end loop;
            for K in N32 range 0 .. 15 loop
               Sl.Wrap_Tag (K) := Blob (Off + 68 + K);
            end loop;
            Header.Slots (S) := Sl;
         end;
      end loop;

      Header.Slot_Total := S_Count;
      Header.Plain_Len := N32 (Raw_PLen);
      Status := OK;
   end Inspect_Header_V2;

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
   is
      Inspect_St : Seal_Status;
      AAD_Len    : N32;
      Tag        : Bytes_16;
      Ctx        : SPARKTLSCrypto.AES_GCM.Prepared_Key;
      Dec_OK     : Boolean := False;
   begin
      Zeroize (Plaintext);
      Plain_Len := 0;

      Inspect_Header_V2 (Blob, Header, Inspect_St);
      if Inspect_St /= OK then
         Status := Inspect_St;
         return;
      end if;

      if Header.Domain_Word /= Expected_Domain then
         Status := Domain_Mismatch;
         return;
      end if;

      if Header.Tier /= Expected_Tier then
         Status := Tier_Mismatch;
         return;
      end if;

      if Header.Kind /= Expected_Kind then
         Status := Payload_Mismatch;
         return;
      end if;

      if Header.Generation < Min_Generation then
         Status := Rollback_Detected;
         return;
      end if;

      if Plaintext'Length < Header.Plain_Len then
         Status := Buffer_Too_Small;
         return;
      end if;

      AAD_Len := Header_Bytes + N32 (Header.Slot_Total) * Slot_Bytes;
      for K in N32 range 0 .. Tag_Bytes - 1 loop
         Tag (K) := Blob (AAD_Len + Header.Plain_Len + K);
      end loop;

      declare
         AAD_Last  : constant N32 := AAD_Len - 1;
         Work_Last : constant N32 := Header.Plain_Len - 1;
         AAD_Slice : constant Byte_Seq (0 .. AAD_Last) := Blob (0 .. AAD_Last);
         Work_Buf  : Byte_Seq (0 .. Work_Last) := [others => 0];
         AES_Key   : SPARKNaCl.AES.AES256_Key;
      begin
         for I in N32 range 0 .. Work_Last loop
            Work_Buf (I) := Blob (AAD_Len + I);
         end loop;

         SPARKNaCl.AES.Construct (AES_Key, Master_Key);
         SPARKTLSCrypto.AES_GCM.Prepare_256 (Ctx, AES_Key);
         SPARKNaCl.AES.Sanitize (AES_Key);
         SPARKTLSCrypto.AES_GCM.Decrypt_Prepared
           (Buf     => Work_Buf,
            Tag     => Tag,
            N       => Header.Data_Nonce,
            Context => Ctx,
            AAD     => AAD_Slice,
            Status  => Dec_OK);
         SPARKTLSCrypto.AES_GCM.Clear (Ctx);

         if not Dec_OK then
            Zeroize (Work_Buf);
            Plaintext := [others => 0];
            Plain_Len := 0;
            Status := Authentication_Failed;
            return;
         end if;

         for I in N32 range 0 .. Header.Plain_Len - 1 loop
            Plaintext (I) := Work_Buf (I);
         end loop;
         Zeroize (Work_Buf);
      end;

      Plain_Len := Header.Plain_Len;
      Status := OK;
   end Unseal_V2;

   ---------------------------------------------------------------------------
   --  4. Pure SPARK Unlock Rate-Limiting
   ---------------------------------------------------------------------------
   procedure Record_Unlock_Failure
     (T      : in out Unlock_Throttle;
      Now_Ms : in     Unsigned_64)
   is
      Delay_Ms : Unsigned_64;
   begin
      if T.Consecutive_Failures < Natural'Last then
         T.Consecutive_Failures := T.Consecutive_Failures + 1;
      end if;
      if T.Total_Failures < Unsigned_64'Last then
         T.Total_Failures := T.Total_Failures + 1;
      end if;
      Delay_Ms := Backoff_Delay_Ms (T.Consecutive_Failures);
      if Delay_Ms = 0 then
         T.Locked_Until_Ms := 0;
      elsif Now_Ms <= Unsigned_64'Last - Delay_Ms then
         T.Locked_Until_Ms := Now_Ms + Delay_Ms;
      else
         T.Locked_Until_Ms := Unsigned_64'Last;
      end if;
   end Record_Unlock_Failure;

   procedure Record_Unlock_Success (T : in out Unlock_Throttle) is
   begin
      T.Consecutive_Failures := 0;
      T.Locked_Until_Ms := 0;
      if T.Total_Successes < Unsigned_64'Last then
         T.Total_Successes := T.Total_Successes + 1;
      end if;
   end Record_Unlock_Success;

   function Evaluate_Passphrase_Strength (Pass : Byte_Seq) return Passphrase_Strength is
      Has_Lower  : Boolean := False;
      Has_Upper  : Boolean := False;
      Has_Digit  : Boolean := False;
      Has_Symbol : Boolean := False;
      Classes    : Natural;
      Len        : constant Natural := Pass'Length;
   begin
      if Len < 8 then
         return Pass_Too_Short;
      end if;
      for I in Pass'Range loop
         declare
            B : constant Byte := Pass (I);
         begin
            if B in Character'Pos ('a') .. Character'Pos ('z') then
               Has_Lower := True;
            elsif B in Character'Pos ('A') .. Character'Pos ('Z') then
               Has_Upper := True;
            elsif B in Character'Pos ('0') .. Character'Pos ('9') then
               Has_Digit := True;
            else
               Has_Symbol := True;
            end if;
         end;
      end loop;
      Classes :=
        (if Has_Lower then 1 else 0)
        + (if Has_Upper then 1 else 0)
        + (if Has_Digit then 1 else 0)
        + (if Has_Symbol then 1 else 0);
      if Len >= 16 and then Classes >= 2 then
         return Pass_Strong;
      elsif Len >= 12 and then Classes >= 3 then
         return Pass_Strong;
      elsif Len >= 10 and then Classes >= 2 then
         return Pass_Fair;
      elsif Len >= 12 then
         return Pass_Fair;
      else
         return Pass_Weak;
      end if;
   end Evaluate_Passphrase_Strength;

   ---------------------------------------------------------------------------
   --  6. Strong-Typed Admission Permits (SEC-027.3)
   ---------------------------------------------------------------------------
   procedure Request_Builder_Permit
     (Caller : in  Caller_Claims;
      Tier   : in  Vault_Tier;
      Locked : in  Boolean;
      Permit : out Builder_Permit)
   is
   begin
      Permit := (Granted => Caller.Is_System and then Tier = Tier_System and then not Locked);
   end Request_Builder_Permit;

   procedure Request_Mutation_Permit
     (Caller : in  Caller_Claims;
      Locked : in  Boolean;
      Permit : out Vault_Manage_Permit)
   is
   begin
      Permit := (Granted => not Locked and then Claims_Satisfied (Caller));
   end Request_Mutation_Permit;

   procedure Request_Unlock_Slot_Permit
     (Caller         : in  Caller_Claims;
      Header_HW_Only : in  Boolean;
      Slot_Kind_Used : in  Slot_Kind;
      Permit         : out Vault_Manage_Permit)
   is
   begin
      Permit :=
        (Granted =>
           Claims_Satisfied (Caller)
           and then Slot_Kind_Used /= Slot_Unused
           and then (not Header_HW_Only or else Slot_Kind_Used /= Slot_Passphrase));
   end Request_Unlock_Slot_Permit;

   procedure Request_Use_Permit
     (Caller                : in  Caller_Claims;
      Locked                : in  Boolean;
      Stored                : in  Boolean;
      Use_Revoked           : in  Boolean;
      Holder_Role           : in  Unsigned_64;
      Caller_Matches_Holder : in  Boolean;
      Permit                : out Secret_Use_Permit)
   is
   begin
      Permit :=
        (Granted =>
           not Locked
           and then Stored
           and then not Use_Revoked
           and then Claims_Satisfied (Caller)
           and then Holder_Role /= 0
           and then Caller_Matches_Holder);
   end Request_Use_Permit;

end Secrets_Vault;
