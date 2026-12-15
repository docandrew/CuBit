------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  TLS 1.3 Mutual-TLS (mTLS) transport wrapper for ccl-remote using
--  SPARKTLS.Server + SPARKX509 + Auth_TOTP.SHA256_Digest.
--
--  @description
--  When @system/tls/remote-ca.der, remote-server.der, and remote-server.key
--  are present, Remote_TLS enforces mandatory TLS 1.3 mTLS (Request_Client_Cert
--  and Require_Client_Cert both True) on every incoming TCP connection,
--  extracts the verified client certificate's Subject CN and 32-byte SHA-256
--  fingerprint via SPARKTLS.Peer_Verify_Hook, and transparently encrypts and
--  decrypts Remote_Wire frames.
--
--  When mTLS credentials are absent on disk (legacy token-only profiles),
--  Is_Enabled returns False and Read_Exact / Write_All pass through to
--  Remote_Transport unchanged.
------------------------------------------------------------------------------
pragma Ada_2022;
with Auth_TOTP;
with Domain_Control_ABI;

package Remote_TLS is
   subtype Monotonic_Ms is Domain_Control_ABI.Monotonic_Ms;
   Max_Peer_Name : constant := 64;

   --  Load mTLS server identity and trusted Agent CA from @system/tls/.
   --  Enabled is True iff mTLS credentials loaded and SPARKTLS DRBG passed.
   --  Fatal is True iff at least one mTLS file was present on disk but loading
   --  or initialization failed (callers must fail closed, never downgrade to plaintext).
   procedure Initialize (Enabled : out Boolean; Fatal : out Boolean);

   function Is_Enabled return Boolean;

   --  Run the TLS 1.3 mTLS server handshake on the newly accepted TCP
   --  connection. When Is_Enabled is False, succeeds immediately (passthrough).
   procedure Accept_Handshake (Deadline : Monotonic_Ms; Success : out Boolean);

   --  Authenticated client X.509 identity (valid after Accept_Handshake when
   --  Is_Enabled and Peer_Authenticated are True).
   function Peer_Authenticated return Boolean;
   function Peer_Name return String;
   function Peer_Fingerprint return Auth_TOTP.SHA256_Digest_Bytes;
   function Peer_Fingerprint_Short_Hex return String;

   --  Encrypted (TLS 1.3) or passthrough framed I/O matching Remote_Transport.
   procedure Read_Exact
     (Data : out String; Deadline : Monotonic_Ms; Success : out Boolean);
   procedure Read_Some
     (Data : out String; Count : out Natural; Deadline : Monotonic_Ms; Success : out Boolean);
   procedure Write_All
     (Data : String; Deadline : Monotonic_Ms; Success : out Boolean);
   procedure Close_Connection;
end Remote_TLS;
