------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK FIPS 186-5 ECDSA P-256 & P-384 verifiers for TPM 2.0
--  Policy_Approval_Record (SEC-029.4).
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl;

package TPM2_Policy_Authorize.ECDSA with SPARK_Mode => On is

   --  Verify FIPS 186-5 ECDSA P-256 + SHA-256 signature (native TPM 2.0
   --  TPM2_VerifySignature compatible).
   function Verify_Approval_ECDSA_P256
     (Rec              : Policy_Approval_Record;
      Authority_Qx     : SPARKNaCl.Bytes_32;
      Authority_Qy     : SPARKNaCl.Bytes_32;
      Authority_Key_ID : Unsigned_64) return Boolean;

   --  Verify FIPS 186-5 ECDSA P-384 + SHA-384 signature (CNSA preferred).
   function Verify_Approval_ECDSA_P384
     (Rec              : Policy_Approval_Record;
      Authority_Qx     : SPARKNaCl.Bytes_48;
      Authority_Qy     : SPARKNaCl.Bytes_48;
      Authority_Key_ID : Unsigned_64) return Boolean;

end TPM2_Policy_Authorize.ECDSA;
