------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  SPARKFIDO2 + FIPS 140-3 SPARKTLSCrypto bridge for hwkey.svc.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with FIDO2;
with FIDO2.CTAPHID;
with HWKey_Protocol;

package HWKey_FIDO2 with SPARK_Mode => Off is
   package P renames HWKey_Protocol;

   --  Initialize FIPS 140-3 SPARKTLS.RBG self-tests.
   procedure Init_Crypto (OK : out Boolean);

   --  Enrolled FIDO2 unlock credential (credential ID, public key and the
   --  last accepted signature counter) bound to a Watch Domain by hwkey_main.
   type Unlock_Credential is record
      Cred_ID      : P.Byte_256 := [others => 0];
      Cred_ID_Len  : Natural range 0 .. P.Max_FIDO2_Cred_ID := 0;
      Public_Key   : FIDO2.COSE_Key := FIDO2.Empty_COSE_Key;
      Sign_Count   : Unsigned_32 := 0;
   end record;

   --  Enroll the first resident credential under RP_ID "cubit-os" after PIN
   --  verification through CredentialManagement.  The returned SHA-256
   --  fingerprint commits to the credential ID for policy binding.
   procedure Enroll_Unlock_Credential
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Credential   : out Unlock_Credential;
      Fingerprint  : out P.Byte_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64);

   --  Verify the user's FIDO2 PIN and a fresh GetAssertion challenge against
   --  the enrolled credential (UP+UV, rpIdHash, monotonic signCount and
   --  signature), wiping the PIN token immediately.
   procedure Verify_PIN_Unlock
     (Send           : FIDO2.CTAPHID.Send_Report_Fn;
      Recv           : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN            : String;
      Credential     : Unlock_Credential;
      New_Sign_Count : out Unsigned_32;
      Retries_Left   : out Unsigned_64;
      Status_Code    : out Unsigned_64);

   --  Enumerate discoverable/resident OpenSSH Ed25519 keys under RP_ID "ssh:".
   procedure List_SSH_Keys
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Keys_Out     : out P.SSH_Key_Wire_List;
      Key_Count    : out Natural;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64);

   --  Sign a 32-byte OpenSSH challenge (SHA256(RFC 4252 To_Sign)) under an
   --  SSH RP_ID ("ssh:*" or "ssh.*") with physical User Presence (touch) and PIN.
   procedure Sign_SSH
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      RP_ID        : String;
      Challenge    : P.Byte_32;
      Cred_ID      : P.Byte_256;
      Cred_ID_Len  : Natural;
      Sig_Out      : out P.Byte_64;
      Flags_Out    : out Unsigned_8;
      Counter_Out  : out Unsigned_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64);

   --  SEC-029.4: Create a vault credential under rpId "cubit-vault" with CTAP2
   --  hmac-secret enabled, then immediately derive the initial 32-byte HMAC
   --  output for Salt. Wipes PIN token & assertion secrets on every exit path.
   procedure Make_Vault_HMAC_Credential
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Salt         : P.Byte_32;
      Cred_ID      : out P.Byte_256;
      Cred_ID_Len  : out Natural;
      HMAC_Out     : out P.Byte_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64);

   --  SEC-029.4: Derive 32-byte CTAP2 hmac-secret output for an enrolled vault
   --  credential and 32-byte Salt (requires physical touch UP + PIN UV).
   procedure Derive_HMAC_Secret
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Cred_ID      : P.Byte_256;
      Cred_ID_Len  : Natural;
      Salt         : P.Byte_32;
      HMAC_Out     : out P.Byte_32;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64);

end HWKey_FIDO2;
