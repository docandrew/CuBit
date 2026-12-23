------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK RFC 4252 Section 7 SSH userauth To_Sign validator and Ed25519
--  seed parser for ssh-sign.app (SEC-029.8).
--
--  @description
--  Proved at GNATprove level >= 2 with zero pragma Assume:
--    1. Parse_Ed25519_Seed_Hex: parses an exact 64-character hexadecimal
--       32-byte Ed25519 seed, zeroing output on any malformed input.
--    2. Validate_Userauth_To_Sign: strictly validates that the caller's
--       signing payload is a well-formed RFC 4252 Section 7 Ed25519
--       publickey userauth request whose embedded public key blob matches
--       Expected_PK byte-for-byte with zero trailing bytes. Prevents any
--       compromised SSH client from abusing ssh-sign.app as an arbitrary
--       Ed25519 signing oracle.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Login_Helper_Protocol;

package SSH_Sign_Protocol with
   Pure,
   SPARK_Mode => On
is
   package LHP renames CuBit.Login_Helper_Protocol;

   type Byte_Array is array (Natural range <>) of Unsigned_8;
   subtype Seed_Bytes   is Byte_Array (0 .. 31);
   subtype PubKey_Bytes is Byte_Array (0 .. 31);

   Min_Session_ID_Bytes : constant := 32;
   Max_Session_ID_Bytes : constant := 64;
   Max_Username_Bytes   : constant := 128;
   SSH_Msg_Userauth_Req : constant Unsigned_8 := 50;
   Expected_PubBlob_Len : constant := 51; --  4 + 11 ("ssh-ed25519") + 4 + 32 (PK)

   function Is_Hex_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('0') .. Character'Pos ('9')
      or else B in Character'Pos ('a') .. Character'Pos ('f')
      or else B in Character'Pos ('A') .. Character'Pos ('F'))
   with Global => null;

   procedure Parse_Ed25519_Seed_Hex
     (Raw  : in  Byte_Array;
      Len  : in  Natural;
      Seed : out Seed_Bytes;
      OK   : out Boolean)
   with Global => null,
        Pre    => Raw'First = 0
                  and then Raw'Last < Natural'Last
                  and then Len <= Raw'Length,
        Post   => (if OK then
                     Len = 64
                     and then (for all I in 0 .. 63 => Is_Hex_Byte (Raw (I)))
                   else
                     (for all I in Seed'Range => Seed (I) = 0));

   function Validate_Userauth_To_Sign
     (Buf         : Byte_Array;
      Len         : Natural;
      Expected_PK : PubKey_Bytes) return Boolean
   with Global => null,
        Pre    => Buf'First = 0
                  and then Buf'Last < Natural'Last
                  and then Len <= Buf'Length,
        Post   => (if Validate_Userauth_To_Sign'Result then
                     Len in 144 .. LHP.SSH_Max_To_Sign_Bytes);

end SSH_Sign_Protocol;
