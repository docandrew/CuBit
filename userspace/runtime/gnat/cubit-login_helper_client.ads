------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-level app-developer client for first-class CuBit Login Helpers
--  (SEC-029.7).
--
--  @description
--  Wraps the full connection-lending authentication flow in a single typed
--  call so client apps never touch Loan_Token, IPC wire offsets, or memory
--  loans:
--    1. Binds the protocol-specific Login Helper via procmgr
--       (e.g. com.cubit-os.login-helper.imap@1 or .smtp@1).
--    2. Calls tls.svc Lend_Connection_To_Login_Helper on the caller's
--       brand-new untouched TLS channel (Bytes_Tx = 0, Bytes_Rx = 0).
--    3. Sends Authenticate_Operation to the helper and waits for completion.
--    4. Scrubs and closes the request loan and helper endpoint on every path,
--       returning a strongly-typed Login_Outcome.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Login_Helper_Protocol;

package CuBit.Login_Helper_Client is
   package H   renames CuBit.Handles;
   package LHP renames CuBit.Login_Helper_Protocol;

   type SSH_Byte_Array       is array (Natural range <>) of Unsigned_8;
   subtype SSH_Public_Key_Bytes is SSH_Byte_Array (0 .. LHP.SSH_Public_Key_Bytes - 1);
   subtype SSH_Signature_Bytes  is SSH_Byte_Array (0 .. LHP.SSH_Signature_Bytes - 1);

   --  Authenticate a brand-new untouched IMAPS connection using
   --  com.cubit-os.login-helper.imap@1 (imap-login.app) and a secret
   --  enrolled in secrets.svc.
   procedure Authenticate_IMAP
     (Procmgr_EP  : H.Endpoint;
      TLS_EP      : H.Endpoint;
      Connection  : LHP.Connection_ID;
      Secret_Name : String;
      Username    : String;
      IMAP_Tag    : String := "A001";
      Outcome     : out LHP.Login_Outcome);

   --  Authenticate a brand-new untouched SMTPS connection (220 + EHLO +
   --  AUTH PLAIN + 235) using com.cubit-os.login-helper.smtp@1
   --  (smtp-login.app) and a secret enrolled in secrets.svc.
   procedure Authenticate_SMTP_Plain
     (Procmgr_EP  : H.Endpoint;
      TLS_EP      : H.Endpoint;
      Connection  : LHP.Connection_ID;
      Secret_Name : String;
      Username    : String;
      Outcome     : out LHP.Login_Outcome);

   --  Authenticate a brand-new untouched HTTPS connection by having
   --  com.cubit-os.login-helper.http@1 (http-auth.app) write a validated
   --  HTTP/1.1 request head with Host from tls.svc, Connection: close,
   --  and `Authorization: Bearer <secret>`, then return the connection.
   procedure Authenticate_HTTP_Bearer
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Secret_Name   : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String := "";
      Outcome       : out LHP.Login_Outcome);

   --  Authenticate a brand-new untouched HTTPS connection with RFC 7617
   --  `Authorization: Basic <Base64(Username:Secret)>`.
   procedure Authenticate_HTTP_Basic
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Secret_Name   : String;
      Username      : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String := "";
      Outcome       : out LHP.Login_Outcome);

   --  Authenticate a brand-new untouched HTTPS connection with a custom
   --  API-key header (e.g. `x-api-key: <secret>`).
   procedure Authenticate_HTTP_API_Key
     (Procmgr_EP    : H.Endpoint;
      TLS_EP        : H.Endpoint;
      Connection    : LHP.Connection_ID;
      Secret_Name   : String;
      Header_Name   : String;
      Method        : LHP.HTTP_Method;
      Path          : String;
      Extra_Headers : String := "";
      Outcome       : out LHP.Login_Outcome);

   --  General protocol-dispatched entry point for callers selecting
   --  IMAP_Login or SMTP_Auth_Plain dynamically.
   procedure Authenticate
     (Procmgr_EP  : H.Endpoint;
      TLS_EP      : H.Endpoint;
      Connection  : LHP.Connection_ID;
      Proto       : LHP.Login_Protocol;
      Secret_Name : String;
      Username    : String;
      IMAP_Tag    : String := "";
      Outcome     : out LHP.Login_Outcome);

   --  SEC-029.8: Derive the 32-byte Ed25519 public key for an authorized
   --  ssh/* secret via com.cubit-os.login-helper.ssh@1 (ssh-sign.app).
   --  Raw private key bytes never leave ssh-sign.app.
   procedure SSH_Get_Public_Key
     (Procmgr_EP  : H.Endpoint;
      Secret_Name : String;
      Public_Key  : out SSH_Public_Key_Bytes;
      Outcome     : out LHP.Login_Outcome);

   --  SEC-029.8: Sign a SPARK-validated RFC 4252 Section 7 SSH userauth
   --  To_Sign payload using com.cubit-os.login-helper.ssh@1 (ssh-sign.app).
   procedure SSH_Sign_Userauth
     (Procmgr_EP  : H.Endpoint;
      Secret_Name : String;
      To_Sign     : SSH_Byte_Array;
      Signature   : out SSH_Signature_Bytes;
      Outcome     : out LHP.Login_Outcome);

end CuBit.Login_Helper_Client;
