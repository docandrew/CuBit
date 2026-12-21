pragma Ada_2022;
with Interfaces; use Interfaces;

--  IPC protocol of tls.svc, the TLS client service. See
--  docs/secure-networking-roadmap.md. Clients reach the service through
--  (request-service tls read-write NAME); which names and ports they may
--  connect to comes from their manifest's (tls-scope "host:port") entries,
--  installed by procmgr before the client runs.
package CuBit.TLS_Protocol with Pure is
   --  Registered service identity (the kernel service registry) and catalog
   --  service number.
   Service_Role : constant Unsigned_64 := 23;

   --  procmgr's own endpoint to tls.svc carries this kernel-stamped tag.
   --  Only it may install or revoke client scopes.
   Policy_Tag : constant Unsigned_64 := 16#8000_0000_0000_0003#;

   --  procmgr's kernel-badged tag placed ONLY on tls.svc endpoints handed to
   --  declared Login_Helper binaries (App_Declaration.Login_Helper, SEC-029.7).
   --  Matches CuBit.Login_Helper_Protocol.TLS_Login_Helper_Tag ("LHTL").
   Login_Helper_Tag : constant Unsigned_64 := 16#4C48_544C#;

   --  Client operations. A channel is an opaque 64-bit ID, never reused
   --  within a service lifetime, bound to the client process that opened it.
   --
   --  OPEN: tag.length = length of "HOST:PORT" at transfer offset 0;
   --    words = [transfer slot, transfer bytes, 0, transfer generation].
   --    Deferred reply after the handshake: OK [channel] or ERR [Failure].
   --  WRITE: words = [channel, offset, length]. OK [bytes accepted].
   --  READ: words = [channel, offset, max length, optional absolute
   --    monotonic deadline in ms (tag.length = 4)]. Deferred: OK [length],
   --    EOF after the peer's close_notify, or ERR [Failure].
   --  SHUT: words = [channel]. Sends close_notify and releases. OK.
   --  INFO: words = [channel]. OK [version, cipher suite].
   --
   --  SEC-029.7 Pure L6 Connection Lending to Login Helpers (zero L7 code in tls.svc):
   --  LEND_CONNECTION_TO_LOGIN_HELPER (app -> tls.svc):
   --    words = [channel, helper_pid, 0, 0].
   --    Requires Established, Bytes_Tx = 0, Bytes_Rx = 0, not previously lent.
   --    Locks app out of Read/Write and returns OK [loan_token].
   --  BORROW_CONNECTION_FOR_LOGIN (Login_Helper_Tag ONLY -> tls.svc):
   --    words = [channel, loan_token, helper_buf_bytes, claimed_owner_pid];
   --    carries helper's own fresh Memory_Object (and optional Waker).
   --    Verifies claimed_owner_pid = channel owner BEFORE checking token.
   --    Writes WebPKI-verified lowercase peer hostname + HMAC-SHA384 loan
   --    attestation ticket into helper_buf [0 .. 135].
   --    Returns OK [owner_pid, peer_len, port, 0].
   --  RETURN_CONNECTION_AFTER_LOGIN (Login_Helper_Tag ONLY -> tls.svc):
   --    words = [channel, disposition (1=Return_Authenticated, 0=Close_Failed), 0, 0].
   --    Unmaps helper buffer, scrubs consumed read bytes, restores Established
   --    to original owner (if 1) or closes channel (if 0). Returns OK.
   Open_Operation : constant Unsigned_32 := 16#0C01#;
   Write_Operation : constant Unsigned_32 := 16#0C02#;
   Read_Operation : constant Unsigned_32 := 16#0C03#;
   Shut_Operation : constant Unsigned_32 := 16#0C04#;
   Info_Operation : constant Unsigned_32 := 16#0C05#;
   Lend_Connection_To_Login_Helper_Operation : constant Unsigned_32 := 16#0C06#;
   Borrow_Connection_For_Login_Operation     : constant Unsigned_32 := 16#0C07#;
   Return_Connection_After_Login_Operation   : constant Unsigned_32 := 16#0C08#;

   --  Policy operations (Policy_Tag only).
   --  SET_SCOPES: words = [client PID, count, grant slot, grant generation];
   --    the grant holds count 72-byte entries: byte 0 rights (bit 0 =
   --    connect), byte 1 pattern length, bytes 8 .. 71 the pattern.
   --  REVOKE: words = [client PID]. Drops its scopes and closes its channels.
   --  SET_LOGIN_ATTESTATION_KEY (Policy_Tag only, SEC-029.7 C1):
   --    carries read-only Memory_Object with 32-byte per-boot HMAC-SHA384 key
   --    shared strictly with secrets.svc (installed once by procmgr).
   Set_Scopes_Operation : constant Unsigned_32 := 16#0C10#;
   Revoke_Operation : constant Unsigned_32 := 16#0C11#;
   Set_Login_Attestation_Key_Operation : constant Unsigned_32 := 16#0C12#;

   Reply_OK : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;
   Reply_EOF : constant Unsigned_32 := 16#F006#;

   --  Carried in word 0 of Reply_Error.
   type Failure is
     (Malformed_Request, Scope_Denied, Unknown_Channel, Quota_Exceeded,
      Busy, Connect_Failed, Timeout, Clock_Untrusted, Certificate_Expired,
      Certificate_Untrusted, Certificate_Rejected, Protocol_Alert,
      Peer_Closed, Service_Failure, Loan_Denied);
   for Failure use
     (Malformed_Request => 1, Scope_Denied => 2, Unknown_Channel => 3,
      Quota_Exceeded => 4, Busy => 5, Connect_Failed => 6, Timeout => 7,
      Clock_Untrusted => 8, Certificate_Expired => 9,
      Certificate_Untrusted => 10, Certificate_Rejected => 11,
      Protocol_Alert => 12, Peer_Closed => 13, Service_Failure => 14,
      Loan_Denied => 15);

   --  The runtime discards enumeration names, so 'Image gives positions.
   function Name (Value : Failure) return String is
     (case Value is
         when Malformed_Request => "malformed request",
         when Scope_Denied => "scope denied",
         when Unknown_Channel => "unknown channel",
         when Quota_Exceeded => "quota exceeded",
         when Busy => "busy",
         when Connect_Failed => "connect failed",
         when Timeout => "timeout",
         when Clock_Untrusted => "clock untrusted",
         when Certificate_Expired => "certificate expired",
         when Certificate_Untrusted => "certificate untrusted",
         when Certificate_Rejected => "certificate rejected",
         when Protocol_Alert => "protocol alert",
         when Peer_Closed => "peer closed",
         when Service_Failure => "service failure",
         when Loan_Denied => "connection loan denied");

   Scope_Entry_Bytes : constant := 72;
   Maximum_Scopes_Per_Client : constant := 8;
end CuBit.TLS_Protocol;
