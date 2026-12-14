------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved Stage-1 Ed25519 manifest signature verification wrapper over
--  SPARKTLSCrypto.Ed25519 (RFC 8032 / FIPS 186-5 7.7) and constant-time
--  Storehouse SHA-256 digest verification (BOOT-001.3).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Boot_Config;
with SPARKNaCl;
with Storehouse;
with Storehouse.Hex;

package Boot_Signature with SPARK_Mode => On is

   Max_Manifest_Bytes : constant := Boot_Config.Max_Source_Bytes;
   Sig_Bytes_Length   : constant := 64;
   Key_Bytes_Length   : constant := 32;
   Key_Hex_Length     : constant := 64;
   Sig_Hex_Length     : constant := 128;

   subtype Public_Key is SPARKNaCl.Bytes_32;
   subtype Signature  is SPARKNaCl.Bytes_64;

   function Is_Hex_Char (C : Character) return Boolean is
     (Storehouse.Hex.Is_Digit (C) or else C in 'A' .. 'F');

   --  Constant-time comparison between a computed Storehouse.Digest and a
   --  canonical lowercase 64-char hex digest string (reuses Storehouse.Hex).
   function Matches_Digest_Hex
     (Actual       : Storehouse.Digest;
      Expected_Hex : Storehouse.Hex.Text) return Boolean
   with Pre => Storehouse.Hex.Is_Name (Expected_Hex);

   procedure Decode_Hex_Key
     (Hex_Text : String;
      Key      : out Public_Key;
      OK       : out Boolean)
   with Pre => Hex_Text'First = 1 and then Hex_Text'Length <= 256;

   procedure Decode_Hex_Signature
     (Hex_Text : String;
      Sig      : out Signature;
      OK       : out Boolean)
   with Pre => Hex_Text'First = 1 and then Hex_Text'Length <= 256;

   --  Compute Key_ID = little-endian first 8 bytes of FIPS 180-4 SHA-384(Key)
   --  (matches kernel Kernel_Crypto.Compute_Key_ID and tools/sign_kernel.py).
   function Compute_Key_ID (Key : Public_Key) return Unsigned_64;

   --  Verifies an RFC 8032 Ed25519 signature over Manifest_Raw using
   --  SPARKTLSCrypto.Ed25519.Open. Uses fixed bounded buffers (zero heap).
   function Verify_Manifest
     (Manifest_Raw : String;
      Sig          : Signature;
      Key          : Public_Key) return Boolean
   with Pre => Manifest_Raw'First = 1
               and then Manifest_Raw'Length in 1 .. Max_Manifest_Bytes;

end Boot_Signature;
