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

   --  Verify the user's FIDO2 PIN on the attached hardware security key
   --  (CTAPHID.Init -> GetInfo -> ClientPIN v2/v1 -> immediate token wipe).
   procedure Verify_PIN_Unlock
     (Send         : FIDO2.CTAPHID.Send_Report_Fn;
      Recv         : FIDO2.CTAPHID.Recv_Report_Fn;
      PIN          : String;
      Retries_Left : out Unsigned_64;
      Status_Code  : out Unsigned_64);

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

end HWKey_FIDO2;
