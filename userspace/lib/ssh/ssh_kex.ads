------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Crypto-agile FIPS 140-3 & PQC SSH-2 Key Exchange, Host Key Verification,
--  and RFC 4253 Section 7.2 Key Derivation over SPARKTLSCrypto & SPARKMLKEM.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with MLKEM.ML_KEM_768;
with SSH_Wire; use SSH_Wire;

package SSH_KEX is

   Max_Client_Init_Bytes : constant N32 := 1_249;  --  1184 (ML-KEM-768 EK) + 65 (P-256 Q_C)
   Max_Hash_Bytes        : constant N32 := 48;     --  SHA-384 (48) or SHA-256 (32)
   Max_Secret_Bytes      : constant N32 := 80;     --  32 (MLKEM) + 32 (P256) or 48 (P384)

   type Ephemeral_State is record
      Algo        : KEX_Algo := KEX_None;
      P384_SK     : Bytes_48 := [others => 0];
      P256_SK     : Bytes_32 := [others => 0];
      MLKEM_Pair  : MLKEM.ML_KEM_768.MLKEM_Key;
      --  Wire-encoded client public payload (Q_C or EK || Q_C)
      Client_Pub  : Byte_Seq (0 .. Max_Client_Init_Bytes - 1) := [others => 0];
      Client_Len  : N32 := 0;
   end record;

   type Session_Keys is record
      Exchange_Hash   : Byte_Seq (0 .. Max_Hash_Bytes - 1) := [others => 0];
      Hash_Len        : N32 := 0;
      Host_Key_SHA256 : Bytes_32 := [others => 0];
      IV_C2S          : Bytes_12 := [others => 0];
      IV_S2C          : Bytes_12 := [others => 0];
      Key_C2S         : Bytes_32 := [others => 0];
      Key_S2C         : Bytes_32 := [others => 0];
   end record;

   --  Generate fresh ephemeral key(s) from SPARKTLS.RBG and build the
   --  MSG_KEX_ECDH_INIT (30) packet payload.
   procedure Start_KEX
     (Algo        : in  KEX_Algo;
      State       : out Ephemeral_State;
      Init_Out    : out Byte_Seq;
      Init_Len    : out N32;
      OK          : out Boolean)
   with Pre => Init_Out'First = 0 and then Init_Out'Length >= Max_Client_Init_Bytes + 16;

   --  Process MSG_KEX_ECDH_REPLY (31): compute shared secret K, exchange hash H,
   --  verify server host key signature over H, and derive directional AES-GCM keys.
   --  Session_ID is H on initial KEX (set Session_ID_Len = 0 on first KEX).
   procedure Complete_KEX
     (State          : in out Ephemeral_State;
      Negotiated     : in     Negotiated_Algorithms;
      Client_Banner  : in     String;
      Server_Banner  : in     String;
      Client_KEXINIT : in     Byte_Seq;
      Server_KEXINIT : in     Byte_Seq;
      Reply_Payload  : in     Byte_Seq;
      Reply_Len      : in     N32;
      Session_ID     : in     Byte_Seq;
      Session_ID_Len : in     N32;
      Keys           : out    Session_Keys;
      OK             : out    Boolean);

   --  Wipe ephemeral secret key material.
   procedure Sanitize (State : in out Ephemeral_State);
   procedure Sanitize (Keys : in out Session_Keys);

   --  Compute SHA-256 digest of a raw host key blob for known_hosts pinning.
   procedure Host_Key_Fingerprint (Host_Key_Blob : Byte_Seq; Digest : out Bytes_32);

   procedure Ed25519_Keypair_From_Seed
     (Seed : in  Bytes_32;
      PK   : out Bytes_32;
      SK   : out Bytes_64);

   --  Sign arbitrary SSH userauth data with a local Ed25519 64-byte secret key
   --  (RFC 8709 / FIPS 186-5) into wire-encoded SSH signature blob.
   procedure Build_Ed25519_Signature
     (Message  : in  Byte_Seq;
      SK       : in  Bytes_64;
      Sig_Blob : out Byte_Seq;
      Sig_Len  : out N32)
   with Pre => Message'First = 0 and then Sig_Blob'First = 0 and then Sig_Blob'Length >= 128;

end SSH_KEX;
