------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: AGPL-3.0-only
--
--  @summary
--  Bounded Ada 2022 bindings to official Signal Protocol (`signalapp/libsignal`
--  v0.99.4 via `cubit-signal-core`):
--    - PQXDH (Curve25519 + formally verified ML-KEM-1024 / FIPS 203)
--    - Double Ratchet + SPQR end-to-end encryption & decryption
--    - Official 60-digit Safety Number (`Fingerprint::new(2, 5200, ...)`)
--    - Linked-Device provisioning URI (`sgnl://linkdevice?...`) + QR matrix
--    - FIPS-approved AES-256-GCM at-rest local vault sealing (`signal-crypto`)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with System;

package CuBit.Signal is
   subtype Byte is Interfaces.Unsigned_8;
   type Byte_Array is array (Positive range <>) of Byte;

   subtype Key_32 is Byte_Array (1 .. 32);
   subtype Nonce_12 is Byte_Array (1 .. 12);

   type Message_Kind is (Kind_Signal, Kind_PreKey_PQXDH);

   --  Official libsignal version word (0.99.4 -> 0x0000_6304)
   function Protocol_Version return Interfaces.Unsigned_32;
   function Protocol_Version_String return String;

   --  Stateful Signal account owning IdentityKeyPair, PreKeys (Curve25519 +
   --  ML-KEM-1024), and Double Ratchet sessions inside libsignal-protocol.
   type Account is limited private;

   procedure Open
     (Acct      : in out Account;
      Local_ID  : String;
      Device_ID : Positive := 1;
      TS_Secs   : Interfaces.Unsigned_64 := 1_797_467_000;
      Ok        : out Boolean);

   procedure Close (Acct : in out Account);
   function Is_Open (Acct : Account) return Boolean;

   procedure Export_Identity_Key
     (Acct    : Account;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   procedure Export_PreKey_Bundle
     (Acct    : Account;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   procedure Establish_PQXDH
     (Acct           : in out Account;
      Peer_ID        : String;
      Peer_Device_ID : Positive := 1;
      Bundle         : Byte_Array;
      TS_Secs        : Interfaces.Unsigned_64 := 1_797_467_000;
      Ok             : out Boolean);

   procedure Encrypt_Message
     (Acct           : in out Account;
      Peer_ID        : String;
      Peer_Device_ID : Positive := 1;
      Plaintext      : String;
      TS_Secs        : Interfaces.Unsigned_64 := 1_797_467_000;
      Out_CT         : out Byte_Array;
      Out_Len        : out Natural;
      Kind           : out Message_Kind;
      Ok             : out Boolean);

   procedure Decrypt_Message
     (Acct           : in out Account;
      Peer_ID        : String;
      Peer_Device_ID : Positive := 1;
      Kind           : Message_Kind;
      Ciphertext     : Byte_Array;
      Out_Plain      : out String;
      Out_Len        : out Natural;
      Ok             : out Boolean);

   --  Official 60-digit Signal Safety Number (5200 SHA-512 iterations)
   procedure Safety_Number
     (Acct         : Account;
      Peer_ID      : String;
      Peer_Id_Key  : Byte_Array;
      Digits_60    : out String;
      Ok           : out Boolean);

   --  Format a 60-digit Safety Number into 3 readable lines of 4 x 5-digit blocks
   function Safety_Number_Row (Digits_60 : String; Row : Positive) return String;

   --  Linked-Device provisioning URI (`sgnl://linkdevice?uuid=...&pub_key=...`)
   procedure Link_Device_URI
     (Acct    : Account;
      Out_URI : out String;
      Out_Len : out Natural;
      Ok      : out Boolean);

   --  FIPS-approved AES-256-GCM at-rest vault sealing / unsealing (fails closed on tamper)
   procedure Vault_Seal
     (Key       : Key_32;
      Nonce     : Nonce_12;
      AAD       : String;
      Plaintext : String;
      Out_CT    : out Byte_Array;
      Out_Len   : out Natural;
      Ok        : out Boolean);

   procedure Vault_Open
     (Key        : Key_32;
      Nonce      : Nonce_12;
      AAD        : String;
      Ciphertext : Byte_Array;
      Out_Plain  : out String;
      Out_Len    : out Natural;
      Ok         : out Boolean);

   --  25x25 Linked-Device QR Matrix (finder + timing + alignment + URI modules)
   QR_SIZE : constant := 25;
   type QR_Matrix is array (0 .. QR_SIZE - 1, 0 .. QR_SIZE - 1) of Boolean;
   procedure Build_Link_QR (URI : String; Grid : out QR_Matrix);

private
   type Account is record
      Handle : System.Address := System.Null_Address;
   end record;
end CuBit.Signal;
