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
   Op_Status       : constant Unsigned_32 := 16#5D01#;
   Op_Unlock_PIV   : constant Unsigned_32 := 16#5D02#;
   Op_Unlock_TOTP  : constant Unsigned_32 := 16#5D03#;
   Op_Enroll_TOTP  : constant Unsigned_32 := 16#5D04#;
   Op_Enroll_PIV   : constant Unsigned_32 := 16#5D05#;
   Op_Sign         : constant Unsigned_32 := 16#5D06#;
   Op_Test_Control : constant Unsigned_32 := 16#5D0F#;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  Status flags in Op_Status reply words(0).
   Flag_CCID_Present : constant Unsigned_64 := 16#01#;
   Flag_PIV_Ready    : constant Unsigned_64 := 16#02#;
   Flag_TOTP_Ready   : constant Unsigned_64 := 16#04#;
   Flag_Mock_Active  : constant Unsigned_64 := 16#08#;

   --  Unlock_TOTP flags in request words(3).
   TOTP_Flag_Password_OK : constant Unsigned_64 := 16#01#;
   TOTP_Flag_BYOD_Policy : constant Unsigned_64 := 16#02#;

   --  Test_Control actions in request words(0) (System_Domain only).
   Test_Attach_Mock_PIV : constant Unsigned_64 := 1;
   Test_Detach_Mock_PIV : constant Unsigned_64 := 2;

   --  Error codes in Reply_Error words(0).
   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Key       : constant Unsigned_64 := 2;
   Err_Bad_Request  : constant Unsigned_64 := 3;
   Err_Denied       : constant Unsigned_64 := 4;
   Err_Transport    : constant Unsigned_64 := 5;
   Err_Procmgr      : constant Unsigned_64 := 6;
end HWKey_Protocol;
