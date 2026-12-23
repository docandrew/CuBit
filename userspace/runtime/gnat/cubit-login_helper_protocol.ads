------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  First-class CCL Login Helper wire protocol & distinct strong Ada types
--  (SEC-029.7: zero L7 protocol code in tls.svc; connection lending to
--  manifest-confined, zero-FS, zero-UI, zero-outbound-TLS login helpers).
--
--  @description
--  Defines strongly-typed identifiers, protocol tags, outcomes, and fixed-
--  offset IPC wire layouts shared across:
--    1. Client apps (e.g. mail.app): call tls.svc
--       Lend_Connection_To_Login_Helper on a brand-new untouched TLS session
--       (Bytes_Tx = 0, Bytes_Rx = 0), then send Authenticate_Operation to the
--       protocol-specific Login Helper interface (e.g.
--       com.cubit-os.login-helper.imap@1 or com.cubit-os.login-helper.smtp@1).
--    2. Login Helpers (e.g. imap-login.app, smtp-login.app,
--       App_Declaration.Login_Helper):
--       hold procmgr-badged TLS_Login_Helper_Tag (on tls.svc) and
--       Secrets_Login_Helper_Tag (on secrets.svc) with ZERO outbound TLS
--       scopes, ZERO filesystem, ZERO UI, and ZERO may_launch. They call
--       Borrow_Connection_For_Login, verify Owner_PID = caller, fetch the
--       secret for the tls.svc-attested (Verified_Host, Verified_Port) via
--       Fetch_Secret_For_Login_Operation, run the minimal login handshake,
--       scrub all secret buffers, and call Return_Connection_After_Login.
--    3. tls.svc: pure L6 transport with zero knowledge of IMAP/SMTP/HTTP.
--    4. secrets.svc: pure vault + identity + pinned-target policy engine.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Login_Helper_Protocol with
   Pure,
   SPARK_Mode => On
is
   --  COMP-001 / CCL per-protocol interface contracts for connection login & signing.
   Contract_IMAP_Login : constant String := "com.cubit-os.login-helper.imap@1";
   Contract_SMTP_Login : constant String := "com.cubit-os.login-helper.smtp@1";
   Contract_HTTP_Auth  : constant String := "com.cubit-os.login-helper.http@1";
   Contract_SSH_Sign   : constant String := "com.cubit-os.login-helper.ssh@1";

   --  Kernel-badged capability tags minted exclusively by procmgr when
   --  spawning a signed binary whose manifest declares App_Declaration.Login_Helper
   --  (Purity_Class.Login_Helper in .cubit.interfaces):
   --    - TLS_Login_Helper_Tag     ("LHTL"): stamped on the helper's tls endpoint
   --    - Secrets_Login_Helper_Tag ("LHSC"): stamped on the helper's secrets endpoint
   TLS_Login_Helper_Tag     : constant Unsigned_64 := 16#4C48_544C#;
   Secrets_Login_Helper_Tag : constant Unsigned_64 := 16#4C48_5343#;

   --  Distinct strong scalar types (never raw Unsigned_64 / Unsigned_16).
   type Connection_ID is new Unsigned_64;
   type Loan_Token    is new Unsigned_64;
   type Peer_Port     is new Unsigned_16;
   type Protocol_Mask is new Unsigned_8;

   No_Connection : constant Connection_ID := 0;
   No_Loan_Token : constant Loan_Token    := 0;

   --  First-class CCL Login_Protocol enum (matches executable-manifest.ccl
   --  and CCL.Interfaces.Login_Helper).
   type Login_Protocol is
     (IMAP_Login,
      SMTP_Auth_Plain,
      HTTP_Bearer,
      HTTP_Basic,
      HTTP_API_Key,
      SSH_Ed25519);
   for Login_Protocol use
     (IMAP_Login      => 0,
      SMTP_Auth_Plain => 1,
      HTTP_Bearer     => 2,
      HTTP_Basic      => 3,
      HTTP_API_Key    => 4,
      SSH_Ed25519     => 5);

   Proto_Mask_Any            : constant Protocol_Mask := 0;
   Proto_Bit_IMAP_Login      : constant Protocol_Mask := 1;
   Proto_Bit_SMTP_Auth_Plain : constant Protocol_Mask := 2;
   Proto_Bit_HTTP_Bearer     : constant Protocol_Mask := 4;
   Proto_Bit_HTTP_Basic      : constant Protocol_Mask := 8;
   Proto_Bit_HTTP_API_Key    : constant Protocol_Mask := 16;
   Proto_Bit_SSH_Ed25519     : constant Protocol_Mask := 32;
   Valid_Proto_Mask_Bits     : constant Protocol_Mask :=
     Proto_Bit_IMAP_Login
     or Proto_Bit_SMTP_Auth_Plain
     or Proto_Bit_HTTP_Bearer
     or Proto_Bit_HTTP_Basic
     or Proto_Bit_HTTP_API_Key
     or Proto_Bit_SSH_Ed25519;

   function Protocol_Bit (P : Login_Protocol) return Protocol_Mask is
     (case P is
         when IMAP_Login      => Proto_Bit_IMAP_Login,
         when SMTP_Auth_Plain => Proto_Bit_SMTP_Auth_Plain,
         when HTTP_Bearer     => Proto_Bit_HTTP_Bearer,
         when HTTP_Basic      => Proto_Bit_HTTP_Basic,
         when HTTP_API_Key    => Proto_Bit_HTTP_API_Key,
         when SSH_Ed25519     => Proto_Bit_SSH_Ed25519)
   with Global => null;

   function Contract_For_Protocol (P : Login_Protocol) return String is
     (case P is
         when IMAP_Login                               => Contract_IMAP_Login,
         when SMTP_Auth_Plain                          => Contract_SMTP_Login,
         when HTTP_Bearer | HTTP_Basic | HTTP_API_Key  => Contract_HTTP_Auth,
         when SSH_Ed25519                              => Contract_SSH_Sign)
   with Global => null;

   function Valid_Protocol_Byte (Raw : Unsigned_8) return Boolean is
     (Raw <= Login_Protocol'Enum_Rep (Login_Protocol'Last))
   with Global => null;

   function To_Login_Protocol (Raw : Unsigned_8) return Login_Protocol is
     (case Raw is
         when 0      => IMAP_Login,
         when 1      => SMTP_Auth_Plain,
         when 2      => HTTP_Bearer,
         when 3      => HTTP_Basic,
         when 4      => HTTP_API_Key,
         when others => SSH_Ed25519)
   with Global => null,
        Pre    => Valid_Protocol_Byte (Raw);

   function Valid_Protocol_Mask (Mask : Protocol_Mask) return Boolean is
     ((Mask and not Valid_Proto_Mask_Bits) = 0)
   with Global => null;

   function Valid_Explicit_Protocol_Mask (Mask : Protocol_Mask) return Boolean is
     (Mask /= 0 and then Valid_Protocol_Mask (Mask))
   with Global => null;

   --  SEC-029.7 M4: Require an explicit non-zero protocol bitmask on every
   --  pinned egress target (no Proto_Mask_Any = 0 wildcard cross-protocol confusion).
   function Protocol_Allowed_By_Mask
     (Mask : Protocol_Mask;
      P    : Login_Protocol) return Boolean is
     ((Mask and Protocol_Bit (P)) /= 0)
   with Global => null;

   --  Disposition sent by Login Helper to tls.svc in Return_Connection_After_Login.
   type Return_Disposition is
     (Close_Failed,
      Return_Authenticated);
   for Return_Disposition use
     (Close_Failed         => 0,
      Return_Authenticated => 1);

   --  First-class CCL Login_Outcome enum returned by Login Helper to app.
   type Login_Outcome is
     (Authenticated,
      Auth_Rejected,
      Protocol_Error,
      Secret_Denied,
      Loan_Invalid,
      Peer_Mismatch,
      Timed_Out,
      Helper_Unavailable);
   for Login_Outcome use
     (Authenticated      => 0,
      Auth_Rejected      => 1,
      Protocol_Error     => 2,
      Secret_Denied      => 3,
      Loan_Invalid       => 4,
      Peer_Mismatch      => 5,
      Timed_Out          => 6,
      Helper_Unavailable => 7);

   function Outcome_Name (Item : Login_Outcome) return String is
     (case Item is
         when Authenticated      => "authenticated",
         when Auth_Rejected      => "authentication rejected by server",
         when Protocol_Error     => "protocol error during login",
         when Secret_Denied      => "secret access denied or disabled",
         when Loan_Invalid       => "connection loan invalid or already used",
         when Peer_Mismatch      => "server identity mismatch",
         when Timed_Out          => "login timed out",
         when Helper_Unavailable => "login helper unavailable");

   ---------------------------------------------------------------------------
   --  IPC Operation: App -> Login Helper (Authenticate_Operation)
   --    words (0) = Unsigned_64 (Connection_ID)
   --    words (1) = Unsigned_64 (Loan_Token)
   --    words (2) = Login_Protocol'Enum_Rep
   --    words (3) = Auth_Request_Bytes (224)
   --    Read-only 4 KiB loan layout:
   --      [0]       secret_name_len (1 .. 64)
   --      [1]       username_len    (1 .. 128)
   --      [2]       imap_tag_len    (1 .. 16 for IMAP_Login, 0 for SMTP_Auth_Plain)
   --      [3..15]   reserved        (must be 0)
   --      [16..79]  secret_name     (64 B)
   --      [80..207] username        (128 B)
   --      [208..223] imap_tag       (16 B)
   --    Reply:
   --      Reply_OK    words = [Login_Outcome'Enum_Rep (Authenticated), 0, 0, 0]
   --      Reply_Error words = [Login_Outcome'Enum_Rep (err), 0, 0, 0]
   ---------------------------------------------------------------------------
   Authenticate_Operation       : constant Unsigned_32 := 16#0E20#;
   SSH_Get_Public_Key_Operation : constant Unsigned_32 := 16#0E21#;
   SSH_Sign_Userauth_Operation  : constant Unsigned_32 := 16#0E22#;
   Reply_OK                     : constant Unsigned_32 := 16#F000#;
   Reply_Error                  : constant Unsigned_32 := 16#F001#;

   SSH_Max_To_Sign_Bytes : constant := 1_024;
   SSH_Public_Key_Bytes  : constant := 32;
   SSH_Signature_Bytes   : constant := 64;
   SSH_Off_Secret_Name   : constant := 0;
   SSH_Off_To_Sign       : constant := 64;

   Maximum_Secret_Name_Bytes : constant := 64;
   Maximum_Username_Bytes    : constant := 128;
   Maximum_IMAP_Tag_Bytes    : constant := 16;
   Maximum_Peer_Bytes        : constant := 64;
   Maximum_Secret_Bytes      : constant := 256;

   Auth_Off_Name_Len : constant := 0;
   Auth_Off_User_Len : constant := 1;
   Auth_Off_Tag_Len  : constant := 2;
   Auth_Off_Reserved : constant := 3;
   Auth_Off_Name     : constant := 16;
   Auth_Off_Username : constant := 80;
   Auth_Off_IMAP_Tag : constant := 208;
   Auth_Request_Bytes : constant := 224;

   ---------------------------------------------------------------------------
   --  IPC Request Layout: App -> http-auth.app (Authenticate_Operation)
   --    words (0) = Unsigned_64 (Connection_ID)
   --    words (1) = Unsigned_64 (Loan_Token)
   --    words (2) = Login_Protocol'Enum_Rep (HTTP_Bearer | HTTP_Basic | HTTP_API_Key)
   --    words (3) = HTTP_Auth_Request_Bytes (1_808)
   --    Read-only 4 KiB loan layout:
   --      [0]         secret_name_len   (1 .. 64)
   --      [1]         method            (HTTP_Method'Enum_Rep, 0 .. 5)
   --      [2]         username_len      (1 .. 128 for HTTP_Basic; 0 otherwise)
   --      [3]         header_name_len   (1 .. 64 for HTTP_API_Key; 0 otherwise)
   --      [4..5]      path_len          (u16 LE, 1 .. 512; must begin with '/')
   --      [6..7]      extra_headers_len (u16 LE, 0 .. 1024; CRLF-separated lines)
   --      [8..15]     reserved          (must be 0)
   --      [16..79]    secret_name       (64 B)
   --      [80..207]   username          (128 B)
   --      [208..271]  header_name       (64 B)
   --      [272..783]  path              (512 B)
   --      [784..1807] extra_headers     (1024 B)
   ---------------------------------------------------------------------------
   type HTTP_Method is
     (HTTP_GET,
      HTTP_POST,
      HTTP_PUT,
      HTTP_PATCH,
      HTTP_DELETE,
      HTTP_HEAD);
   for HTTP_Method use
     (HTTP_GET    => 0,
      HTTP_POST   => 1,
      HTTP_PUT    => 2,
      HTTP_PATCH  => 3,
      HTTP_DELETE => 4,
      HTTP_HEAD   => 5);

   function Valid_HTTP_Method_Byte (Raw : Unsigned_8) return Boolean is
     (Raw <= HTTP_Method'Enum_Rep (HTTP_Method'Last))
   with Global => null;

   function To_HTTP_Method (Raw : Unsigned_8) return HTTP_Method is
     (case Raw is
         when 0      => HTTP_GET,
         when 1      => HTTP_POST,
         when 2      => HTTP_PUT,
         when 3      => HTTP_PATCH,
         when 4      => HTTP_DELETE,
         when others => HTTP_HEAD)
   with Global => null,
        Pre    => Valid_HTTP_Method_Byte (Raw);

   Maximum_HTTP_Header_Name_Bytes : constant := 64;
   Maximum_HTTP_Path_Bytes        : constant := 512;
   Maximum_HTTP_Extra_Bytes       : constant := 1_024;

   HTTP_Off_Name_Len     : constant := 0;
   HTTP_Off_Method       : constant := 1;
   HTTP_Off_User_Len     : constant := 2;
   HTTP_Off_Hdr_Name_Len : constant := 3;
   HTTP_Off_Path_Len     : constant := 4;
   HTTP_Off_Extra_Len    : constant := 6;
   HTTP_Off_Reserved     : constant := 8;
   HTTP_Off_Name         : constant := 16;
   HTTP_Off_Username     : constant := 80;
   HTTP_Off_Header_Name  : constant := 208;
   HTTP_Off_Path         : constant := 272;
   HTTP_Off_Extra        : constant := 784;
   HTTP_Auth_Request_Bytes : constant := 1_808;

   ---------------------------------------------------------------------------
   --  SEC-029.7 C1: FIPS HMAC-SHA384 Login Loan Attestation Ticket
   --  Written by tls.svc into Helper_Buf on Borrow_Connection_For_Login:
   --    [0..63]    verified_peer (null-padded lowercase ASCII)
   --    [64..71]   loan_deadline_ms (u64 LE)
   --    [72..87]   attest_nonce (16 B random from SPARKTLS.RBG)
   --    [88..135]  attest_mac   (48 B HMAC-SHA384 under per-boot key)
   ---------------------------------------------------------------------------
   Attest_Key_Bytes   : constant := 32;
   Attest_Nonce_Bytes : constant := 16;
   Attest_MAC_Bytes   : constant := 48;

   Borrow_Off_Peer     : constant := 0;
   Borrow_Off_Deadline : constant := 64;
   Borrow_Off_Nonce    : constant := 72;
   Borrow_Off_MAC      : constant := 88;
   Borrow_Reply_Bytes  : constant := 136;

   ---------------------------------------------------------------------------
   --  IPC Operation: Login Helper -> secrets.svc (Fetch_Secret_For_Login_Operation)
   --    Strictly requires Secrets_Login_Helper_Tag AND a valid tls.svc
   --    HMAC-SHA384 Loan Attestation Ticket bound to (Helper_PID, Owner_PID,
   --    Channel_ID, Verified_Port, Verified_Host, Loan_Deadline_Ms, Nonce)!
   --    words (0) = Tier (0=Default/Domain, 1=Tier_Domain ONLY; Tier_Vault forbidden)
   --    words (1) = Owner_PID (app PID attested by tls.svc Borrow_Connection_For_Login)
   --    words (2) = Unsigned_64 (Verified_Port)
   --    words (3) = Login_Protocol'Enum_Rep
   --    Writable 4 KiB loan layout (input, Fetch_Request_Bytes = 224):
   --      [0]        secret_name_len (1 .. 64)
   --      [1]        peer_len        (1 .. 64)
   --      [2..15]    reserved        (must be 0)
   --      [16..79]   secret_name     (64 B)
   --      [80..143]  verified_peer   (64 B, lowercase ASCII attested by tls.svc)
   --      [144..151] channel_id      (u64 LE)
   --      [152..159] loan_deadline   (u64 LE)
   --      [160..175] attest_nonce    (16 B)
   --      [176..223] attest_mac      (48 B HMAC-SHA384)
   --    Writable 4 KiB loan layout (output on Reply_OK, wiped before write):
   --      [0..1]    secret_len      (u16 LE, 1 .. 256)
   --      [2..257]  secret_bytes    (scrubbed by helper immediately after copy)
   --    Reply OK: words = [secret_len, 0, 0, 0]
   ---------------------------------------------------------------------------
   Fetch_Secret_For_Login_Operation    : constant Unsigned_32 := 16#0D3E#;
   --  IPC Operation: ssh-sign.app -> secrets.svc (Fetch_Secret_For_SSH_Sign_Operation)
   --    Strictly requires Secrets_Login_Helper_Tag AND a procmgr-attested
   --    Per_Caller Bound_Owner_PID (never helper-supplied!) whose signed
   --    manifest declares Scope.Login_Helper [SSH_Ed25519] for the named
   --    secret, whose Holder_ID matches the owner's signed Pkg_ID, and whose
   --    helper manifest declares Login_Protocol.SSH_Ed25519.
   --    words (0) = Tier (0=Default/Domain, 1=Tier_Domain ONLY; Tier_Vault forbidden)
   --    words (1) = secret_name_len (1 .. 64)
   --    words (2..3) = 0
   --    Writable 4 KiB loan:
   --      input:  [0..63] secret_name (zero-padded ASCII)
   --      output: [0..1]  secret_len (u16 LE, 1 .. 256), [2..2+len-1] secret_bytes
   Fetch_Secret_For_SSH_Sign_Operation : constant Unsigned_32 := 16#0D40#;

   Fetch_Off_Name_Len   : constant := 0;
   Fetch_Off_Peer_Len   : constant := 1;
   Fetch_Off_Reserved   : constant := 2;
   Fetch_Off_Name       : constant := 16;
   Fetch_Off_Peer       : constant := 80;
   Fetch_Off_Channel_ID : constant := 144;
   Fetch_Off_Deadline   : constant := 152;
   Fetch_Off_Nonce      : constant := 160;
   Fetch_Off_MAC        : constant := 176;
   Fetch_Request_Bytes  : constant := 224;

   Fetch_Reply_Off_Len    : constant := 0;
   Fetch_Reply_Off_Secret : constant := 2;

   --  Loan timeout enforced by tls.svc for a lent connection (ms).
   Loan_Timeout_Ms : constant Unsigned_64 := 10_000;

   function Is_Printable_ASCII (B : Unsigned_8) return Boolean is
     (B in 32 .. 126)
   with Global => null;

   function Is_IMAP_Tag_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z')
      or else B in Character'Pos ('a') .. Character'Pos ('z')
      or else B in Character'Pos ('0') .. Character'Pos ('9')
      or else B = Character'Pos ('.')
      or else B = Character'Pos ('_')
      or else B = Character'Pos ('-'))
   with Global => null;

   function Valid_Peer_Byte (B : Unsigned_8) return Boolean is
     ((B >= Character'Pos ('a') and then B <= Character'Pos ('z'))
      or else (B >= Character'Pos ('0') and then B <= Character'Pos ('9'))
      or else B = Character'Pos ('.')
      or else B = Character'Pos ('-')
      or else B = Character'Pos (':'))
   with Global => null;

end CuBit.Login_Helper_Protocol;
