------------------------------------------------------------------------------
--  CuBit Auth / Hardware Security Key & TOTP 2FA Broker Protocol
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  IPC wire protocol for hwkey.svc (Slice C: PIV hardware keys, RFC 6238
--  TOTP 2FA, BYOD unplug-to-freeze, and non-exportable PIV signing for mTLS).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package HWKey_Protocol with
   Pure,
   SPARK_Mode => On
is
   --  Registered service role in native-runtime-services.ccl.
   Service_Role : constant Unsigned_32 := 54;

   --  Opcodes served by hwkey.svc.
   Op_Status          : constant Unsigned_32 := 16#5D01#;
   Op_Unlock_PIV      : constant Unsigned_32 := 16#5D02#;
   Op_Unlock_TOTP     : constant Unsigned_32 := 16#5D03#;
   Op_Enroll_TOTP     : constant Unsigned_32 := 16#5D04#;
   Op_Enroll_PIV      : constant Unsigned_32 := 16#5D05#;
   Op_Sign            : constant Unsigned_32 := 16#5D06#;
   Op_FIDO2_Unlock        : constant Unsigned_32 := 16#5D07#;
   Op_FIDO2_List_Keys     : constant Unsigned_32 := 16#5D08#;
   Op_FIDO2_Sign_SSH      : constant Unsigned_32 := 16#5D09#;
   Op_Enroll_FIDO2        : constant Unsigned_32 := 16#5D11#;
   --  Mutual OS -> User anti-phishing verification (Reverse-TOTP, RFC 6238).
   --  System_Domain only: apps and agents can never read the OS code or secret.
   Op_OS_Verify_Code         : constant Unsigned_32 := 16#5D0A#;
   Op_OS_Verify_Provision    : constant Unsigned_32 := 16#5D0B#;
   Op_OS_Verify_Begin_Pair   : constant Unsigned_32 := 16#5D0C#;
   Op_OS_Verify_Pending_Code : constant Unsigned_32 := 16#5D0D#;
   Op_OS_Verify_Confirm_Pair : constant Unsigned_32 := 16#5D0E#;
   Op_OS_Verify_Cancel_Pair  : constant Unsigned_32 := 16#5D10#;
   Op_Test_Control           : constant Unsigned_32 := 16#5D0F#;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  Status flags in Op_Status reply words(0).
   Flag_CCID_Present  : constant Unsigned_64 := 16#01#;
   Flag_PIV_Ready     : constant Unsigned_64 := 16#02#;
   Flag_TOTP_Ready    : constant Unsigned_64 := 16#04#;
   Flag_Mock_Active   : constant Unsigned_64 := 16#08#;
   Flag_FIDO2_Present    : constant Unsigned_64 := 16#10#;
   Flag_FIDO2_Ready      : constant Unsigned_64 := 16#20#;
   Flag_OS_Verify_Paired : constant Unsigned_64 := 16#40#;

   --  Flags in Op_OS_Verify_Code reply words(0).
   OS_Verify_Flag_Valid  : constant Unsigned_64 := 16#01#;
   OS_Verify_Flag_Paired : constant Unsigned_64 := 16#02#;

   --  Unlock_TOTP flags in request words(3).
   TOTP_Flag_Password_OK : constant Unsigned_64 := 16#01#;
   TOTP_Flag_BYOD_Policy : constant Unsigned_64 := 16#02#;

   --  Test_Control actions in request words(0) (System_Domain only).
   Test_Attach_Mock_PIV : constant Unsigned_64 := 1;
   Test_Detach_Mock_PIV : constant Unsigned_64 := 2;

   --  Unlock status codes in Op_Unlock_PIV / Op_Unlock_TOTP reply words(0)
   --  (matches HWKey_Policy.Unlock_Status'Pos).
   Unlock_Granted       : constant Unsigned_64 := 0;
   Unlock_Unknown_Key   : constant Unsigned_64 := 1;
   Unlock_Revoked_Key   : constant Unsigned_64 := 2;
   Unlock_PIN_Required  : constant Unsigned_64 := 3;

   --  FIDO2 operation status codes in Op_FIDO2_* reply words(0).
   FIDO2_OK             : constant Unsigned_64 := 0;
   FIDO2_Bad_PIN        : constant Unsigned_64 := 1;
   FIDO2_PIN_Blocked    : constant Unsigned_64 := 2;
   FIDO2_PIN_Not_Set    : constant Unsigned_64 := 3;
   FIDO2_No_Key         : constant Unsigned_64 := 4;
   FIDO2_No_Credentials : constant Unsigned_64 := 5;
   FIDO2_Touch_Timeout  : constant Unsigned_64 := 6;
   FIDO2_Transport_Err  : constant Unsigned_64 := 7;
   FIDO2_Denied         : constant Unsigned_64 := 8;

   --  Shared wire structures carried in 4 KiB memory loans for FIDO2 SSH ops.
   Max_FIDO2_PIN_Len    : constant := 63;
   Max_FIDO2_SSH_Keys   : constant := 8;
   Max_FIDO2_Cred_ID    : constant := 256;
   Max_FIDO2_User_Len   : constant := 64;
   Max_FIDO2_RP_Len     : constant := 64;

   type Byte_32 is array (0 .. 31) of Unsigned_8;
   type Byte_64 is array (0 .. 63) of Unsigned_8;
   type Byte_256 is array (0 .. Max_FIDO2_Cred_ID - 1) of Unsigned_8;

   type SSH_Key_Wire_Entry is record
      User_Len    : Unsigned_16 := 0;
      Cred_ID_Len : Unsigned_16 := 0;
      RP_Len      : Unsigned_16 := 0;
      User_Name   : String (1 .. Max_FIDO2_User_Len) := [others => ' '];
      RP_ID       : String (1 .. Max_FIDO2_RP_Len) := [others => ' '];
      Pub_Key     : Byte_32 := [others => 0];
      Cred_ID     : Byte_256 := [others => 0];
   end record;

   type SSH_Key_Wire_List is array (1 .. Max_FIDO2_SSH_Keys) of SSH_Key_Wire_Entry;

   type SSH_Sign_Wire_Buffer is record
      RP_Len    : Unsigned_16 := 0;
      PIN       : String (1 .. Max_FIDO2_PIN_Len) := [others => ' '];
      RP_ID     : String (1 .. Max_FIDO2_RP_Len) := [others => ' '];
      Challenge : Byte_32 := [others => 0];
      Cred_ID   : Byte_256 := [others => 0];
      Signature : Byte_64 := [others => 0];
   end record;

   --  Error codes in Reply_Error words(0).
   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Key       : constant Unsigned_64 := 2;
   Err_Bad_Request  : constant Unsigned_64 := 3;
   Err_Denied       : constant Unsigned_64 := 4;
   Err_Transport    : constant Unsigned_64 := 5;
   Err_Procmgr      : constant Unsigned_64 := 6;
end HWKey_Protocol;
