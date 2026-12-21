------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared hardened IPC & TLS connection-lending session runtime for
--  protocol-specific CuBit Login Helpers (SEC-029.7).
--
--  @description
--  Encapsulates the common security-critical mechanics shared by every
--  single-protocol Login Helper (imap-login.app, smtp-login.app, etc.):
--    - Strict single-protocol enforcement before touching TLS or secrets.svc
--    - Unsolicited carried handle draining (Drain_Offered)
--    - tls.svc Borrow_Connection_For_Login + HMAC-SHA384 Loan Attestation
--      Ticket extraction and Owner_PID verification
--    - secrets.svc Fetch_Secret_For_Login_Operation + length cross-check
--    - Strict CRLF-terminated 1-byte-at-a-time TLS line reader under a single
--      global handshake deadline (rejecting bare CR, bare LF, and NUL)
--    - Immediate CuBit.Secure_Zero scrubbing and peer mapping revocation on
--      all exit paths
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Login_Helper_Protocol;
with CuBit.Messages;
with Login_Helper_Auth_Codec;

package Login_Helper_Session is
   package H   renames CuBit.Handles;
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC  renames Login_Helper_Auth_Codec;

   IO_Timeout_Ms      : constant Unsigned_64 := 7_000;
   Max_Line_Bytes     : constant Natural := 512;
   Max_Response_Lines : constant Natural := 24;

   type Session_State is record
      Borrowed         : Boolean := False;
      Conn_ID          : Unsigned_64 := 0;
      Owner_PID        : Unsigned_64 := 0;
      Peer_Port        : Unsigned_64 := 0;
      Peer_Len         : Natural := 0;
      Peer_Host        : String (1 .. LHP.Maximum_Peer_Bytes) := [others => ' '];
      Attest_DL_Raw    : AC.Byte_Array (0 .. 7) := [others => 0];
      Attest_Nonce     : AC.Byte_Array (0 .. LHP.Attest_Nonce_Bytes - 1) := [others => 0];
      Attest_MAC       : AC.Byte_Array (0 .. LHP.Attest_MAC_Bytes - 1) := [others => 0];
      Auth_Deadline_Ms : Unsigned_64 := 0;
   end record;

   procedure Init_Buffers (OK : out Boolean);
   procedure Close_Buffers;

   procedure Drain_Offered (Client : CuBit.Messages.Process_ID);
   procedure Reply_Outcome
     (Client  : CuBit.Messages.Process_ID;
      Outcome : LHP.Login_Outcome);

   --  Validate that Req_Msg targets Allowed_Proto, decode the 224-byte request,
   --  borrow the untouched TLS connection, verify Owner_PID = Caller, and
   --  extract the tls.svc HMAC-SHA384 Loan Attestation Ticket.
   --  On failure, cleans up / returns any borrowed connection, replies to
   --  Caller with the failure outcome, and sets OK := False.
   procedure Receive_And_Borrow
     (Caller        : CuBit.Messages.Process_ID;
      Req_Msg       : CuBit.Messages.Message;
      Allowed_Proto : LHP.Login_Protocol;
      TLS_EP        : H.Endpoint;
      Auth_Req      : out AC.Decoded_Auth_Request;
      Sess          : out Session_State;
      OK            : out Boolean);

   --  General raw-request borrow helper for protocol helpers with custom
   --  request layouts (e.g. http-auth.app's 1,808-byte HTTP head request).
   --  Validates Allowed_Mask, copies Req_Bytes into Raw_Out, borrows the
   --  untouched TLS channel, verifies Owner_PID = Caller, and extracts the
   --  tls.svc HMAC-SHA384 Loan Attestation Ticket.
   procedure Receive_Raw_And_Borrow
     (Caller             : CuBit.Messages.Process_ID;
      Req_Msg            : CuBit.Messages.Message;
      Allowed_Mask       : LHP.Protocol_Mask;
      Expected_Req_Bytes : Positive;
      TLS_EP             : H.Endpoint;
      Proto              : out LHP.Login_Protocol;
      Raw_Out            : out AC.Byte_Array;
      Sess               : out Session_State;
      OK                 : out Boolean);

   procedure Fetch_Secret
     (Secrets_EP : H.Endpoint;
      Sess       : Session_State;
      Auth_Req   : AC.Decoded_Auth_Request;
      Proto      : LHP.Login_Protocol;
      Secret_Raw : out AC.Secret_Buffer;
      Secret_Len : out AC.Secret_Len_Type;
      OK         : out Boolean);

   procedure Fetch_Secret_Named
     (Secrets_EP  : H.Endpoint;
      Sess        : Session_State;
      Secret_Name : String;
      Proto       : LHP.Login_Protocol;
      Secret_Raw  : out AC.Secret_Buffer;
      Secret_Len  : out AC.Secret_Len_Type;
      OK          : out Boolean);

   procedure TLS_Write_Exact
     (TLS_EP : H.Endpoint;
      Sess   : Session_State;
      Data   : AC.Byte_Array;
      Length : Positive;
      OK     : out Boolean);

   procedure TLS_Read_Line
     (TLS_EP   : H.Endpoint;
      Sess     : Session_State;
      Line     : out AC.Byte_Array;
      Line_Len : out Natural;
      OK       : out Boolean);

   procedure Finish_And_Reply
     (Caller   : CuBit.Messages.Process_ID;
      TLS_EP   : H.Endpoint;
      Sess     : in out Session_State;
      Auth_Req : in out AC.Decoded_Auth_Request;
      Outcome  : LHP.Login_Outcome);

   procedure Finish_Session_And_Reply
     (Caller  : CuBit.Messages.Process_ID;
      TLS_EP  : H.Endpoint;
      Sess    : in out Session_State;
      Outcome : LHP.Login_Outcome);

end Login_Helper_Session;
