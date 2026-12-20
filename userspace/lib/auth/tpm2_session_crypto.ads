------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK TCG TPM 2.0 Part 1 KDFa (HMAC-SHA256) & AES-128-CFB parameter
--  encryption engine (SEC-029.6 Wave 3).
--
--  @description
--  Eliminates plaintext KEK transmission across discrete dTPM SPI/LPC buses
--  and CRB/TIS MMIO buffers during TPM2_Create (TPMA_SESSION_DECRYPT) and
--  TPM2_Unseal (TPMA_SESSION_ENCRYPT). Uses SPARKTLSCrypto.MAC.HMAC_SHA_256
--  and SPARKNaCl.AES (AES-128) with deterministic round-key sanitization.
------------------------------------------------------------------------------
pragma Ada_2022;
with TPM2_Protocol;

package TPM2_Session_Crypto with
   SPARK_Mode => On
is
   subtype Bytes_16 is TPM2_Protocol.Byte_Array (0 .. 15);
   subtype Bytes_32 is TPM2_Protocol.Bytes_32;
   subtype Byte_Array is TPM2_Protocol.Byte_Array;

   --  TCG TPM 2.0 Part 1 §11.4.9.3 KDFa (counter=1, 256-bit output):
   --    Out_32 = HMAC-SHA256(Key, 0x00000001 || Label || 0x00 || Context_U || Context_V || 0x00000100)
   procedure KDFa_SHA256
     (Key       : in  Bytes_32;
      Label     : in  String;
      Context_U : in  Bytes_32;
      Context_V : in  Bytes_32;
      Out_32    : out Bytes_32)
   with Global => null,
        Pre    => Label'Length in 1 .. 16;

   --  Salted ECDH session salt derivation (TCG Part 1 §24.4.4):
   --    Salt = KDFa(Z.x, "SECRET", Q_e.x, SRK_Pub.x, 256)
   procedure Derive_Salt
     (Shared_X : in  Bytes_32;
      Ephem_X  : in  Bytes_32;
      SRK_X    : in  Bytes_32;
      Salt     : out Bytes_32)
   with Global => null;

   --  Session key derivation:
   --    Session_Key = KDFa(Salt, "ATH", Nonce_TPM, Nonce_Caller, 256)
   procedure Derive_Session_Key
     (Salt         : in  Bytes_32;
      Nonce_TPM    : in  Bytes_32;
      Nonce_Caller : in  Bytes_32;
      Session_Key  : out Bytes_32)
   with Global => null;

   --  Per-command / per-response AES-128-CFB key + IV derivation:
   --    (AES_Key[0..15] || IV[16..31]) = KDFa(Session_Key, "CFB", Nonce_Newer, Nonce_Older, 256)
   procedure Derive_CFB_Key_IV
     (Session_Key : in  Bytes_32;
      Nonce_Newer : in  Bytes_32;
      Nonce_Older : in  Bytes_32;
      AES_Key     : out Bytes_16;
      IV          : out Bytes_16)
   with Global => null;

   --  NIST SP 800-38A / TCG TPM 2.0 AES-128-CFB (128-bit feedback) encryption.
   procedure AES128_CFB_Encrypt
     (AES_Key : in  Bytes_16;
      IV      : in  Bytes_16;
      Plain   : in  Byte_Array;
      Cipher  : out Byte_Array)
   with Global => null,
        Pre    => Plain'First = 0
                  and then Plain'Length in 1 .. 256
                  and then Cipher'First = 0
                  and then Cipher'Length = Plain'Length;

   --  NIST SP 800-38A / TCG TPM 2.0 AES-128-CFB (128-bit feedback) decryption.
   procedure AES128_CFB_Decrypt
     (AES_Key : in  Bytes_16;
      IV      : in  Bytes_16;
      Cipher  : in  Byte_Array;
      Plain   : out Byte_Array)
   with Global => null,
        Pre    => Cipher'First = 0
                  and then Cipher'Length in 1 .. 256
                  and then Plain'First = 0
                  and then Plain'Length = Cipher'Length;

end TPM2_Session_Crypto;
