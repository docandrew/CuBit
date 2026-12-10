------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved SSH-2 binary wire codec, crypto-agile FIPS/PQC algorithm
--  negotiator, and RFC 5647 / OpenSSH AES-GCM packet framer.
--
--  @description
--  Uses strictly FIPS 140-3 approved algorithms by default via SPARKTLSCrypto:
--    - KEX: mlkem768nistp256-sha256 (FIPS 203 hybrid), ecdh-sha2-nistp384,
--           ecdh-sha2-nistp256
--    - Cipher: aes256-gcm@openssh.com, aes128-gcm@openssh.com
--    - Host/User Keys: ecdsa-sha2-nistp384, ssh-ed25519 (FIPS 186-5),
--           ecdsa-sha2-nistp256 (with agile slots for ML-DSA FIPS 204)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLSCrypto.AES_GCM;

package SSH_Wire with SPARK_Mode => On is

   --  SSH-2 Message Numbers (RFC 4253 / 4252 / 4254 / 5656)
   MSG_DISCONNECT                : constant Byte := 1;
   MSG_IGNORE                    : constant Byte := 2;
   MSG_UNIMPLEMENTED             : constant Byte := 3;
   MSG_DEBUG                     : constant Byte := 4;
   MSG_SERVICE_REQUEST           : constant Byte := 5;
   MSG_SERVICE_ACCEPT            : constant Byte := 6;
   MSG_EXT_INFO                  : constant Byte := 7;
   MSG_KEXINIT                   : constant Byte := 20;
   MSG_NEWKEYS                   : constant Byte := 21;
   MSG_KEX_ECDH_INIT             : constant Byte := 30;
   MSG_KEX_ECDH_REPLY            : constant Byte := 31;
   MSG_USERAUTH_REQUEST          : constant Byte := 50;
   MSG_USERAUTH_FAILURE          : constant Byte := 51;
   MSG_USERAUTH_SUCCESS          : constant Byte := 52;
   MSG_USERAUTH_BANNER           : constant Byte := 53;
   MSG_USERAUTH_PK_OK            : constant Byte := 60;
   MSG_USERAUTH_INFO_REQUEST     : constant Byte := 60;
   MSG_USERAUTH_INFO_RESPONSE    : constant Byte := 61;
   MSG_GLOBAL_REQUEST            : constant Byte := 80;
   MSG_REQUEST_SUCCESS           : constant Byte := 81;
   MSG_REQUEST_FAILURE           : constant Byte := 82;
   MSG_CHANNEL_OPEN              : constant Byte := 90;
   MSG_CHANNEL_OPEN_CONFIRMATION : constant Byte := 91;
   MSG_CHANNEL_OPEN_FAILURE      : constant Byte := 92;
   MSG_CHANNEL_WINDOW_ADJUST     : constant Byte := 93;
   MSG_CHANNEL_DATA              : constant Byte := 94;
   MSG_CHANNEL_EXTENDED_DATA     : constant Byte := 95;
   MSG_CHANNEL_EOF               : constant Byte := 96;
   MSG_CHANNEL_CLOSE             : constant Byte := 97;
   MSG_CHANNEL_REQUEST           : constant Byte := 98;
   MSG_CHANNEL_SUCCESS           : constant Byte := 99;
   MSG_CHANNEL_FAILURE           : constant Byte := 100;

   Max_Payload_Bytes : constant N32 := 35_000;
   Max_Packet_Bytes  : constant N32 := 36_000;
   GCM_Tag_Bytes     : constant N32 := 16;

   --  Crypto-agile FIPS / PQC algorithm identifiers
   type KEX_Algo is
     (KEX_None,
      KEX_MLKEM768_P256_SHA256,
      KEX_ECDH_P384_SHA384,
      KEX_ECDH_P256_SHA256);

   type Host_Key_Algo is
     (HK_None,
      HK_ECDSA_P384,
      HK_ED25519,
      HK_ECDSA_P256);

   type Cipher_Algo is
     (Cipher_None,
      Cipher_AES256_GCM,
      Cipher_AES128_GCM);

   --  Client preference lists advertised in KEXINIT (PQC / P-384 / AES-256-GCM first)
   Client_KEX_List : constant String :=
     "mlkem768nistp256-sha256,ecdh-sha2-nistp384,ecdh-sha2-nistp256";
   Client_Host_Key_List : constant String :=
     "ecdsa-sha2-nistp384,ssh-ed25519,ecdsa-sha2-nistp256";
   Client_Cipher_List : constant String :=
     "aes256-gcm@openssh.com,aes128-gcm@openssh.com";
   Client_MAC_List : constant String :=
     "hmac-sha2-256";  --  AEAD ciphers ignore MAC list; required non-empty by RFC 4253
   Client_Comp_List : constant String := "none";

   type Negotiated_Algorithms is record
      KEX        : KEX_Algo      := KEX_None;
      Host_Key   : Host_Key_Algo := HK_None;
      Cipher_C2S : Cipher_Algo   := Cipher_None;
      Cipher_S2C : Cipher_Algo   := Cipher_None;
      Valid      : Boolean       := False;
   end record;

   --  RFC 5647 / OpenSSH AES-GCM directional cipher state.
   type Cipher_State is record
      Active     : Boolean := False;
      Algo       : Cipher_Algo := Cipher_None;
      Key_Ctx    : SPARKTLSCrypto.AES_GCM.Prepared_Key :=
        SPARKTLSCrypto.AES_GCM.Unprepared_Key;
      IV_Fixed   : Bytes_4 := [others => 0];
      IV_Counter : Unsigned_64 := 0;
      Seq_No     : Unsigned_32 := 0;
   end record;

   procedure Activate_Cipher
     (State  : in out Cipher_State;
      Algo   : in     Cipher_Algo;
      Key    : in     Byte_Seq;
      IV     : in     Bytes_12)
   with Pre => Algo /= Cipher_None
               and then Key'First = 0
               and then ((Algo = Cipher_AES256_GCM and then Key'Length = 32)
                         or else (Algo = Cipher_AES128_GCM and then Key'Length = 16));

   procedure Clear_Cipher (State : in out Cipher_State);

   --  Low-level RFC 4251 big-endian binary reader/writer helpers
   type Writer is record
      Pos      : N32 := 0;
      Overflow : Boolean := False;
   end record;

   type Reader is record
      Pos   : N32 := 0;
      Limit : N32 := 0;
      Error : Boolean := False;
   end record;

   procedure Put_Byte (Buf : in out Byte_Seq; W : in out Writer; Val : Byte)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Put_Bool (Buf : in out Byte_Seq; W : in out Writer; Val : Boolean)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Put_U32 (Buf : in out Byte_Seq; W : in out Writer; Val : Unsigned_32)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Put_U64 (Buf : in out Byte_Seq; W : in out Writer; Val : Unsigned_64)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes;

   procedure Put_Raw (Buf : in out Byte_Seq; W : in out Writer; Data : Byte_Seq)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
               and then Data'First = 0 and then Data'Last < Max_Packet_Bytes;

   procedure Put_Bytes (Buf : in out Byte_Seq; W : in out Writer; Data : Byte_Seq)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
               and then Data'First = 0 and then Data'Last < Max_Packet_Bytes;

   procedure Put_String (Buf : in out Byte_Seq; W : in out Writer; S : String)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
               and then S'Length <= Natural (Max_Payload_Bytes);

   --  RFC 4251 mpint (positive big-endian unsigned integer: strips leading
   --  zeros and prepends 0x00 if MSB is set).
   procedure Put_MPInt (Buf : in out Byte_Seq; W : in out Writer; Magnitude : Byte_Seq)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
               and then Magnitude'First = 0 and then Magnitude'Last < 1_024;

   procedure Get_Byte (Buf : Byte_Seq; R : in out Reader; Val : out Byte)
   with Pre  => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
                and then R.Limit <= Buf'Length,
        Post => R.Limit = R'Old.Limit
                and then (if not R.Error then R.Pos <= R.Limit);

   procedure Get_U32 (Buf : Byte_Seq; R : in out Reader; Val : out Unsigned_32)
   with Pre  => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
                and then R.Limit <= Buf'Length,
        Post => R.Limit = R'Old.Limit
                and then (if not R.Error then R.Pos <= R.Limit);

   procedure Get_U64 (Buf : Byte_Seq; R : in out Reader; Val : out Unsigned_64)
   with Pre  => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
                and then R.Limit <= Buf'Length,
        Post => R.Limit = R'Old.Limit
                and then (if not R.Error then R.Pos <= R.Limit);

   --  Read length-prefixed byte slice bounds [First .. Last] inside Buf.
   procedure Get_Slice
     (Buf   : Byte_Seq;
      R     : in out Reader;
      First : out N32;
      Len   : out N32)
   with Pre  => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes
                and then R.Limit <= Buf'Length,
        Post => R.Limit = R'Old.Limit
                and then First <= R.Limit
                and then Len <= R.Limit - First
                and then (if not R.Error then R.Pos <= R.Limit);

   --  Build client KEXINIT payload (MSG_KEXINIT + 16-byte cookie + 10 name-lists).
   procedure Build_KEXINIT
     (Cookie  : in  Bytes_16;
      Payload : out Byte_Seq;
      Length  : out N32)
   with Pre => Payload'First = 0 and then Payload'Last >= 511
               and then Payload'Last < Max_Packet_Bytes;

   --  Parse server KEXINIT payload and negotiate first mutually supported
   --  FIPS/PQC algorithms (RFC 4253 Section 7.1 client-preference rule).
   procedure Negotiate_KEXINIT
     (Server_Payload : in  Byte_Seq;
      Server_Len     : in  N32;
      Result         : out Negotiated_Algorithms)
   with Pre => Server_Payload'First = 0
               and then Server_Payload'Last < Max_Packet_Bytes
               and then Server_Len <= Server_Payload'Length;

   --  Frame (and encrypt if Cipher.Active) one SSH-2 packet ready to send.
   procedure Build_Packet
     (Cipher      : in out Cipher_State;
      Payload     : in     Byte_Seq;
      Payload_Len : in     N32;
      Pad_Random  : in     Bytes_16;
      Packet_Out  : out    Byte_Seq;
      Packet_Len  : out    N32;
      OK          : out    Boolean)
   with Pre => Payload'First = 0
               and then Payload'Last < Max_Packet_Bytes
               and then Payload_Len in 1 .. Max_Payload_Bytes
               and then Payload_Len <= Payload'Length
               and then Packet_Out'First = 0
               and then Packet_Out'Last < Max_Packet_Bytes;

   type Parse_Status is (Need_More, Packet_Ready, Protocol_Error, Auth_Failed);

   --  Attempt to parse (and decrypt/authenticate if Cipher.Active) one SSH-2
   --  packet from the start of Stream_Buf (0 .. Stream_Len - 1).
   procedure Parse_Packet
     (Cipher       : in out Cipher_State;
      Stream_Buf   : in     Byte_Seq;
      Stream_Len   : in     N32;
      Consumed     : out    N32;
      Payload_Out  : out    Byte_Seq;
      Payload_Len  : out    N32;
      Status       : out    Parse_Status)
   with Pre => Stream_Buf'First = 0
               and then Stream_Buf'Last < Max_Packet_Bytes
               and then Stream_Len <= Stream_Buf'Length
               and then Payload_Out'First = 0
               and then Payload_Out'Last < Max_Packet_Bytes;

end SSH_Wire;
