------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.Hashing.SHA384;
with SPARKTLSCrypto.P256.ECDSA;
with SPARKTLSCrypto.P384.ECDSA;

package body TPM2_Policy_Authorize.ECDSA with SPARK_Mode => On is

   function Verify_Approval_ECDSA_P256
     (Rec              : Policy_Approval_Record;
      Authority_Qx     : SPARKNaCl.Bytes_32;
      Authority_Qy     : SPARKNaCl.Bytes_32;
      Authority_Key_ID : Unsigned_64) return Boolean
   is
      Msg    : Signed_Message_Bytes;
      Digest : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Sig_R  : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
      Sig_S  : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
   begin
      if not Rec.Valid or else Rec.Algorithm /= Alg_ECDSA_P256
        or else Authority_Key_ID = 0
        or else Rec.Authority_Key_ID /= Authority_Key_ID
      then
         return False;
      end if;
      Build_Signing_Message (Rec.PCR, Rec.Min_SVN, Rec.Approved_PCR11_SHA256, Msg);
      SPARKTLSCrypto.Hashing.SHA256.Hash (Digest, Msg);
      for I in 0 .. 31 loop
         Sig_R (SPARKNaCl.N32 (I)) := Rec.Signature (SPARKNaCl.Index_64 (I));
         Sig_S (SPARKNaCl.N32 (I)) := Rec.Signature (SPARKNaCl.Index_64 (32 + I));
      end loop;
      return SPARKTLSCrypto.P256.ECDSA.Verify
        (Hash => Digest,
         Qx   => Authority_Qx,
         Qy   => Authority_Qy,
         R    => Sig_R,
         S    => Sig_S);
   end Verify_Approval_ECDSA_P256;

   function Verify_Approval_ECDSA_P384
     (Rec              : Policy_Approval_Record;
      Authority_Qx     : SPARKNaCl.Bytes_48;
      Authority_Qy     : SPARKNaCl.Bytes_48;
      Authority_Key_ID : Unsigned_64) return Boolean
   is
      Msg    : Signed_Message_Bytes;
      Digest : SPARKTLSCrypto.Hashing.SHA384.Digest;
      Sig_R  : SPARKNaCl.Bytes_48 := [others => 0];
      Sig_S  : SPARKNaCl.Bytes_48 := [others => 0];
   begin
      if not Rec.Valid or else Rec.Algorithm /= Alg_ECDSA_P384
        or else Authority_Key_ID = 0
        or else Rec.Authority_Key_ID /= Authority_Key_ID
      then
         return False;
      end if;
      Build_Signing_Message (Rec.PCR, Rec.Min_SVN, Rec.Approved_PCR11_SHA256, Msg);
      SPARKTLSCrypto.Hashing.SHA384.Hash (Digest, Msg);
      for I in 0 .. 47 loop
         Sig_R (SPARKNaCl.N32 (I)) := Rec.Signature_P384 (SPARKNaCl.N32 (I));
         Sig_S (SPARKNaCl.N32 (I)) := Rec.Signature_P384 (SPARKNaCl.N32 (48 + I));
      end loop;
      return SPARKTLSCrypto.P384.ECDSA.Verify
        (Hash => Digest,
         Qx   => Authority_Qx,
         Qy   => Authority_Qy,
         R    => Sig_R,
         S    => Sig_S);
   end Verify_Approval_ECDSA_P384;

end TPM2_Policy_Authorize.ECDSA;
