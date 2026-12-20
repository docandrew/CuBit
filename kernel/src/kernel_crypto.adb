------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  FIPS 140-3 bare-metal crypto wrapper over SPARKNaCl / SPARKTLSCrypto
--  (SHA-384, Ed25519, ECDSA P-384) for hot-swap capsule integrity & signing.
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl.Hashing.SHA384;
with SPARKTLSCrypto.Ed25519;
with Kernel_Strub;
pragma Unreferenced (Kernel_Strub);
with TPM2_Driver;

package body Kernel_Crypto with SPARK_Mode => Off is

   package SHA384 renames SPARKNaCl.Hashing.SHA384;

   Active_Anchor     : Trust_Anchor := Empty_Anchor;
   Rotation_Anchor   : Trust_Anchor := Empty_Anchor;
   Boot_Locked       : Boolean      := False;
   Signing_Enforced : Boolean      := False;
   Boot_SB_On        : Boolean      := False;
   Boot_Embedded     : Boolean      := False;
   Boot_Signed       : Boolean      := False;
   Boot_DMA_Prot     : Boolean      := False;
   Boot_IOMMU_Active : Boolean      := False;
   Active_Min_SVN    : Unsigned_32  := 0;

   function Has_Trust_Anchor return Boolean is (Active_Anchor.Enrolled);

   function Signing_Required return Boolean is
     (Active_Anchor.Enrolled or else Signing_Enforced);

   function Is_Boot_Locked return Boolean is (Boot_Locked);

   function Current_Anchor return Trust_Anchor is (Active_Anchor);
   function Next_Rotation_Anchor return Trust_Anchor is (Rotation_Anchor);
   function Has_Next_Anchor return Boolean is (Rotation_Anchor.Enrolled);

   function Min_Security_Version return Unsigned_32 is (Active_Min_SVN);

   procedure Advance_Min_SVN (New_SVN : Unsigned_32) is
   begin
      if New_SVN > Active_Min_SVN then
         Active_Min_SVN := New_SVN;
      end if;
   end Advance_Min_SVN;

   procedure Set_IOMMU_Active (Active : Boolean) is
   begin
      Boot_IOMMU_Active := Active;
   end Set_IOMMU_Active;

   function Boot_Security_Flags_Word return Unsigned_64 is
      W : Unsigned_64 := 0;
   begin
      if Boot_SB_On then
         W := W or 16#01#;
      end if;
      if Active_Anchor.Enrolled then
         W := W or 16#02#;
      end if;
      if Boot_Embedded then
         W := W or 16#04#;
      end if;
      if Boot_Signed then
         W := W or 16#08#;
      end if;
      if Boot_Locked then
         W := W or 16#10#;
      end if;
      if Boot_DMA_Prot then
         W := W or 16#20#;
      end if;
      if TPM2_Driver.Is_Present then
         W := W or 16#40#;
      end if;
      if Boot_IOMMU_Active then
         W := W or 16#80#;
      end if;
      return W;
   end Boot_Security_Flags_Word;

   procedure Clear_Trust_Anchor is
   begin
      if not Boot_Locked then
         Active_Anchor := Empty_Anchor;
         Rotation_Anchor := Empty_Anchor;
         Signing_Enforced := False;
      end if;
   end Clear_Trust_Anchor;

   function Compute_Key_ID (Pubkey : SPARKNaCl.Byte_Seq) return Unsigned_64 is
      Dig : SHA384.Digest;
      ID  : Unsigned_64 := 0;
   begin
      SHA384.Hash (Dig, Pubkey);
      for I in 0 .. 7 loop
         ID := ID or Shift_Left (Unsigned_64 (Dig (SPARKNaCl.N32 (I))), I * 8);
      end loop;
      return ID;
   end Compute_Key_ID;

   procedure Enroll_Ed25519_Anchor (PK : SPARKNaCl.Bytes_32) is
   begin
      if Boot_Locked then
         return;
      end if;
      Active_Anchor :=
        (Enrolled   => True,
         Algorithm  => KSG.Alg_Ed25519,
         Key_ID     => Compute_Key_ID (PK),
         Ed25519_PK => PK);
      Signing_Enforced := True;
   end Enroll_Ed25519_Anchor;

   procedure Enroll_From_Boot_Info
     (Secure_Boot_On    : Boolean;
      Has_Anchor        : Boolean;
      Embedded          : Boolean;
      Manifest_Signed   : Boolean;
      Anchor            : CuBit_Boot_Info.Trust_Anchor_Record;
      Min_SVN           : Unsigned_32 := 0;
      PreBoot_DMA_Prot  : Boolean := False;
      Has_Next_Anchor   : Boolean := False;
      Next_Anchor_Rec   : CuBit_Boot_Info.Trust_Anchor_Record := (others => <>))
   is
      procedure Decode_Ed25519
        (Rec : CuBit_Boot_Info.Trust_Anchor_Record;
         Out_A : out Trust_Anchor)
      is
      begin
         Out_A := Empty_Anchor;
         if Rec.Algorithm = CuBit_Boot_Info.Trust_Alg_Ed25519
           and then Rec.Key_Bytes = 32
         then
            declare
               PK  : SPARKNaCl.Bytes_32 := [others => 0];
               KID : Unsigned_64;
            begin
               for I in 0 .. 31 loop
                  PK (SPARKNaCl.Index_32 (I)) := Rec.Key_Data (I);
               end loop;
               KID := Compute_Key_ID (PK);
               if KID /= 0 and then KID = Rec.Key_ID then
                  Out_A :=
                    (Enrolled   => True,
                     Algorithm  => KSG.Alg_Ed25519,
                     Key_ID     => KID,
                     Ed25519_PK => PK);
               end if;
            end;
         end if;
      end Decode_Ed25519;

      Primary_Decoded : Trust_Anchor;
      Next_Decoded    : Trust_Anchor;
   begin
      Boot_SB_On      := Secure_Boot_On;
      Boot_Embedded   := Embedded;
      Boot_Signed     := Manifest_Signed;
      Boot_DMA_Prot   := PreBoot_DMA_Prot;
      Rotation_Anchor := Empty_Anchor;
      Advance_Min_SVN (Min_SVN);

      if Has_Anchor then
         Decode_Ed25519 (Anchor, Primary_Decoded);
         if Primary_Decoded.Enrolled then
            Active_Anchor    := Primary_Decoded;
            Signing_Enforced := True;
            Boot_Locked      := Secure_Boot_On or else Embedded;
            if Has_Next_Anchor then
               Decode_Ed25519 (Next_Anchor_Rec, Next_Decoded);
               if Next_Decoded.Enrolled then
                  Rotation_Anchor := Next_Decoded;
               end if;
            end if;
            return;
         end if;
      end if;

      --  Fail-closed: under Secure Boot ON with no valid anchor, lock signing
      --  enforcement so unsigned hot-swaps are unconditionally refused.
      if Secure_Boot_On then
         Active_Anchor    := Empty_Anchor;
         Rotation_Anchor  := Empty_Anchor;
         Signing_Enforced := True;
         Boot_Locked      := True;
      end if;
   end Enroll_From_Boot_Info;

   function Compute_Capsule_SHA384
     (Capsule_Addr : System.Address;
      Total_Bytes  : Unsigned_64) return KSA.Digest_Bytes
   is
      Result : KSA.Digest_Bytes := KSA.Zero_Digest;
   begin
      if Total_Bytes < Unsigned_64 (KSA.Header_Bytes)
        or else Total_Bytes > Unsigned_64 (KSA.Max_Capsule_Bytes)
      then
         return Result;
      end if;

      declare
         Len   : constant SPARKNaCl.N32 := SPARKNaCl.N32 (Total_Bytes);
         Buf   : SPARKNaCl.Byte_Seq (0 .. Len - 1)
           with Import, Address => Capsule_Addr;
         Saved : KSA.Digest_Bytes;
         Dig   : SHA384.Digest;
         Dig0  : constant SPARKNaCl.N32 := SPARKNaCl.N32 (KSA.Header_Digest_Offset);
      begin
         for I in KSA.Digest_Index loop
            Saved (I) := Buf (Dig0 + SPARKNaCl.N32 (I));
            Buf (Dig0 + SPARKNaCl.N32 (I)) := 0;
         end loop;

         SHA384.Hash (Dig, Buf);

         for I in KSA.Digest_Index loop
            Buf (Dig0 + SPARKNaCl.N32 (I)) := Saved (I);
            Result (I) := Dig (SPARKNaCl.N32 (I));
         end loop;
      end;

      return Result;
   end Compute_Capsule_SHA384;

   function Compute_ELF_SHA384
     (ELF_Addr  : System.Address;
      ELF_Bytes : Unsigned_64) return KSG.SHA384_Digest
   is
      Result : KSG.SHA384_Digest := [others => 0];
   begin
      if ELF_Bytes = 0 or else ELF_Bytes > Unsigned_64 (SPARKNaCl.N32'Last - 256) then
         return Result;
      end if;

      declare
         Len    : constant SPARKNaCl.N32 := SPARKNaCl.N32 (ELF_Bytes);
         ELF    : SPARKNaCl.Byte_Seq (0 .. Len - 1)
           with Import, Address => ELF_Addr;
         Inner  : SHA384.Digest;
         Pref   : SPARKNaCl.Byte_Seq (0 .. KSG.Domain_Separator'Length + 47);
         Final  : SHA384.Digest;
      begin
         SHA384.Hash (Inner, ELF);
         for I in KSG.Domain_Separator'Range loop
            Pref (SPARKNaCl.N32 (I - KSG.Domain_Separator'First)) :=
              Unsigned_8 (Character'Pos (KSG.Domain_Separator (I)));
         end loop;
         for I in 0 .. 47 loop
            Pref (SPARKNaCl.N32 (KSG.Domain_Separator'Length + I)) :=
              Inner (SPARKNaCl.N32 (I));
         end loop;
         SHA384.Hash (Final, Pref);
         for I in KSG.SHA384_Digest'Range loop
            Result (I) := Final (SPARKNaCl.N32 (I));
         end loop;
      end;

      return Result;
   end Compute_ELF_SHA384;

   function Verify_ELF_Signature
     (ELF_Addr     : System.Address;
      ELF_Bytes    : Unsigned_64;
      Env_Addr     : System.Address;
      Env_Bytes    : Unsigned_64;
      Anchor       : Trust_Anchor;
      Verified_Alg : out Unsigned_16) return Boolean
   is
      use type KSG.Envelope_Verdict;
   begin
      Verified_Alg := KSG.Alg_None;

      if not Anchor.Enrolled
        or else ELF_Bytes = 0
        or else Env_Bytes < Unsigned_64 (KSG.Header_Bytes)
        or else Env_Bytes > Unsigned_64 (KSG.Max_Envelope_Bytes)
      then
         return False;
      end if;

      declare
         Env_Buf : KSG.Byte_Array (0 .. Natural (Env_Bytes) - 1)
           with Import, Address => Env_Addr;
         Hdr     : KSG.Envelope_Header;
         Sig_Off : Natural;
         Sig_Len : Natural;
         Verdict : KSG.Envelope_Verdict;
         Computed_Hash : KSG.SHA384_Digest;
      begin
         KSG.Decode_Envelope (Env_Buf, Hdr, Sig_Off, Sig_Len, Verdict);
         if Verdict /= KSG.Env_Valid then
            return False;
         end if;

         if Hdr.Signed_ELF_Bytes /= ELF_Bytes
           or else Hdr.Algorithm /= Anchor.Algorithm
           or else Hdr.Key_ID /= Anchor.Key_ID
         then
            return False;
         end if;

         Computed_Hash := Compute_ELF_SHA384 (ELF_Addr, ELF_Bytes);
         if not KSG.Digests_Equal (Computed_Hash, Hdr.ELF_SHA384) then
            return False;
         end if;

         if Hdr.Algorithm = KSG.Alg_Ed25519 then
            --  Ed25519 over 72-byte prehashed message: Domain_Separator (24) || SHA384 (48)
            declare
               Msg_Bytes : constant := KSG.Domain_Separator'Length + KSG.Digest_Bytes;
               SM        : SPARKNaCl.Byte_Seq (0 .. KSG.Ed25519_Sig_Bytes + Msg_Bytes - 1);
               Plain     : SPARKNaCl.Byte_Seq (0 .. KSG.Ed25519_Sig_Bytes + Msg_Bytes - 1);
               Valid     : Boolean;
               Msg_Len   : SPARKNaCl.I32;
            begin
               for I in 0 .. KSG.Ed25519_Sig_Bytes - 1 loop
                  SM (SPARKNaCl.N32 (I)) := Env_Buf (Sig_Off + I);
               end loop;
               for I in KSG.Domain_Separator'Range loop
                  SM (SPARKNaCl.N32 (KSG.Ed25519_Sig_Bytes + I - KSG.Domain_Separator'First)) :=
                    Unsigned_8 (Character'Pos (KSG.Domain_Separator (I)));
               end loop;
               for I in 0 .. KSG.Digest_Bytes - 1 loop
                  SM (SPARKNaCl.N32 (KSG.Ed25519_Sig_Bytes + KSG.Domain_Separator'Length + I)) :=
                    Computed_Hash (I);
               end loop;

               SPARKTLSCrypto.Ed25519.Open
                 (M       => Plain,
                  Valid   => Valid,
                  Msg_Len => Msg_Len,
                  SM      => SM,
                  PK      => Anchor.Ed25519_PK);

               if Valid and then Msg_Len = SPARKNaCl.I32 (Msg_Bytes) then
                  Verified_Alg := KSG.Alg_Ed25519;
                  return True;
               end if;
               return False;
            end;
         end if;

         return False;
      end;
   end Verify_ELF_Signature;

end Kernel_Crypto;
