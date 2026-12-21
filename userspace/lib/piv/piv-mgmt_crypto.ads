------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK block ciphers for PIV Slot 9B management-key mutual
--  authentication (NIST SP 800-73-4 §3.2.4):
--    - FIPS 197 AES-192 (YubiKey 5.4.2+ FIPS default, preferred)
--    - Legacy NIST SP 800-67 3DES-EDE3 (strictly for one-time on-card key
--      provisioning on factory-default YubiKey NEO / YubiKey 4 hardware;
--      NEVER used for secret or vault encryption).
------------------------------------------------------------------------------
pragma Ada_2022;

package PIV.Mgmt_Crypto with
   SPARK_Mode => On
is
   --  Yubico factory default 24-byte PIV Slot 9B management key.
   Default_Management_Key : constant Bytes (0 .. 23) :=
     [16#01#, 16#02#, 16#03#, 16#04#, 16#05#, 16#06#, 16#07#, 16#08#,
      16#01#, 16#02#, 16#03#, 16#04#, 16#05#, 16#06#, 16#07#, 16#08#,
      16#01#, 16#02#, 16#03#, 16#04#, 16#05#, 16#06#, 16#07#, 16#08#];

   --  FIPS 197 AES-192 single-block ECB encrypt/decrypt (24-byte key, 16-byte block).
   procedure AES192_ECB_Block
     (Key     : in  Bytes;
      Input   : in  Bytes;
      Output  : out Bytes;
      Encrypt : in  Boolean)
   with
     Global => null,
     Pre    => Key'First = 0 and then Key'Length = 24
               and then Input'First = 0 and then Input'Length = 16
               and then Output'First = 0 and then Output'Length = 16;

   --  NIST SP 800-67 3DES-EDE3 single-block ECB encrypt/decrypt (24-byte key, 8-byte block).
   --  Strictly scoped to YubiKey NEO / YubiKey 4 factory PIV Slot 9B provisioning.
   procedure Triple_DES_ECB_Block
     (Key     : in  Bytes;
      Input   : in  Bytes;
      Output  : out Bytes;
      Encrypt : in  Boolean)
   with
     Global => null,
     Pre    => Key'First = 0 and then Key'Length = 24
               and then Input'First = 0 and then Input'Length = 8
               and then Output'First = 0 and then Output'Length = 8;
end PIV.Mgmt_Crypto;
