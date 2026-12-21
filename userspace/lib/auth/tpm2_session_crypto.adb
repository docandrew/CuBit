------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with SPARKNaCl.AES;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.MAC;

package body TPM2_Session_Crypto with
   SPARK_Mode => On
is
   procedure KDFa_SHA256
     (Key       : in  Bytes_32;
      Label     : in  String;
      Context_U : in  Bytes_32;
      Context_V : in  Bytes_32;
      Out_32    : out Bytes_32)
   is
      --  4 (counter=1) + Label'Length + 1 (NUL) + 32 (U) + 32 (V) + 4 (bits=256)
      Msg_Len : constant N32 := N32 (4 + Label'Length + 1 + 32 + 32 + 4);
      Msg     : Byte_Seq (0 .. Msg_Len - 1) := [others => 0];
      Key_B   : Byte_Seq (0 .. 31) := [others => 0];
      Dig     : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Pos     : N32 := 4;
   begin
      Out_32 := [others => 0];
      for I in 0 .. 31 loop
         Key_B (N32 (I)) := Byte (Key (I));
      end loop;

      --  Counter = 0x00000001 (big-endian)
      Msg (0) := 0;
      Msg (1) := 0;
      Msg (2) := 0;
      Msg (3) := 1;

      for I in 0 .. Label'Length - 1 loop
         Msg (Pos + N32 (I)) := Byte (Character'Pos (Label (Label'First + I)));
      end loop;
      Pos := Pos + N32 (Label'Length);
      Msg (Pos) := 0;  --  0x00 delimiter
      Pos := Pos + 1;

      for I in 0 .. 31 loop
         Msg (Pos + N32 (I)) := Byte (Context_U (I));
      end loop;
      Pos := Pos + 32;

      for I in 0 .. 31 loop
         Msg (Pos + N32 (I)) := Byte (Context_V (I));
      end loop;
      Pos := Pos + 32;

      --  Bits = 256 = 0x00000100 (big-endian)
      Msg (Pos)     := 0;
      Msg (Pos + 1) := 0;
      Msg (Pos + 2) := 1;
      Msg (Pos + 3) := 0;

      SPARKTLSCrypto.MAC.HMAC_SHA_256 (Dig, Msg, Key_B);
      for I in 0 .. 31 loop
         Out_32 (I) := Unsigned_8 (Dig (N32 (I)));
      end loop;
   end KDFa_SHA256;

   procedure Derive_Salt
     (Shared_X : in  Bytes_32;
      Ephem_X  : in  Bytes_32;
      SRK_X    : in  Bytes_32;
      Salt     : out Bytes_32)
   is
   begin
      KDFa_SHA256 (Shared_X, "SECRET", Ephem_X, SRK_X, Salt);
   end Derive_Salt;

   procedure Derive_Session_Key
     (Salt         : in  Bytes_32;
      Nonce_TPM    : in  Bytes_32;
      Nonce_Caller : in  Bytes_32;
      Session_Key  : out Bytes_32)
   is
   begin
      KDFa_SHA256 (Salt, "ATH", Nonce_TPM, Nonce_Caller, Session_Key);
   end Derive_Session_Key;

   procedure Derive_CFB_Key_IV
     (Session_Key : in  Bytes_32;
      Nonce_Newer : in  Bytes_32;
      Nonce_Older : in  Bytes_32;
      AES_Key     : out Bytes_16;
      IV          : out Bytes_16)
   is
      Sym : Bytes_32;
   begin
      KDFa_SHA256 (Session_Key, "CFB", Nonce_Newer, Nonce_Older, Sym);
      for I in 0 .. 15 loop
         AES_Key (I) := Sym (I);
         IV (I)      := Sym (16 + I);
      end loop;
   end Derive_CFB_Key_IV;

   procedure AES128_CFB_Encrypt
     (AES_Key : in  Bytes_16;
      IV      : in  Bytes_16;
      Plain   : in  Byte_Array;
      Cipher  : out Byte_Array)
   is
      Raw_K : SPARKNaCl.Bytes_16 := [others => 0];
      Key   : SPARKNaCl.AES.AES128_Key;
      Feed  : SPARKNaCl.Bytes_16 := [others => 0];
      KS    : SPARKNaCl.Bytes_16 := [others => 0];
      Off   : Natural := 0;
   begin
      Cipher := [others => 0];
      for I in 0 .. 15 loop
         Raw_K (N32 (I)) := Byte (AES_Key (I));
         Feed (N32 (I))  := Byte (IV (I));
      end loop;
      SPARKNaCl.AES.Construct (Key, Raw_K);
      declare
         RK : SPARKNaCl.AES.AES128_Round_Keys := SPARKNaCl.AES.Key_Expansion (Key);
      begin
         SPARKNaCl.AES.Sanitize (Key);
         while Off < Plain'Length loop
            pragma Loop_Invariant (Off <= Plain'Length);
            SPARKNaCl.AES.Cipher (KS, Feed, RK);
            declare
               Chunk : constant Natural := Natural'Min (16, Plain'Length - Off);
            begin
               for J in 0 .. Chunk - 1 loop
                  declare
                     C_Byte : constant Unsigned_8 :=
                       Plain (Off + J) xor Unsigned_8 (KS (N32 (J)));
                  begin
                     Cipher (Off + J) := C_Byte;
                     Feed (N32 (J))   := Byte (C_Byte);
                  end;
               end loop;
               Off := Off + Chunk;
            end;
         end loop;
         SPARKNaCl.AES.Sanitize (RK);
      end;
   end AES128_CFB_Encrypt;

   procedure AES128_CFB_Decrypt
     (AES_Key : in  Bytes_16;
      IV      : in  Bytes_16;
      Cipher  : in  Byte_Array;
      Plain   : out Byte_Array)
   is
      Raw_K : SPARKNaCl.Bytes_16 := [others => 0];
      Key   : SPARKNaCl.AES.AES128_Key;
      Feed  : SPARKNaCl.Bytes_16 := [others => 0];
      KS    : SPARKNaCl.Bytes_16 := [others => 0];
      Off   : Natural := 0;
   begin
      Plain := [others => 0];
      for I in 0 .. 15 loop
         Raw_K (N32 (I)) := Byte (AES_Key (I));
         Feed (N32 (I))  := Byte (IV (I));
      end loop;
      SPARKNaCl.AES.Construct (Key, Raw_K);
      declare
         RK : SPARKNaCl.AES.AES128_Round_Keys := SPARKNaCl.AES.Key_Expansion (Key);
      begin
         SPARKNaCl.AES.Sanitize (Key);
         while Off < Cipher'Length loop
            pragma Loop_Invariant (Off <= Cipher'Length);
            SPARKNaCl.AES.Cipher (KS, Feed, RK);
            declare
               Chunk : constant Natural := Natural'Min (16, Cipher'Length - Off);
            begin
               for J in 0 .. Chunk - 1 loop
                  declare
                     C_Byte : constant Unsigned_8 := Cipher (Off + J);
                  begin
                     Plain (Off + J) := C_Byte xor Unsigned_8 (KS (N32 (J)));
                     Feed (N32 (J))  := Byte (C_Byte);
                  end;
               end loop;
               Off := Off + Chunk;
            end;
         end loop;
         SPARKNaCl.AES.Sanitize (RK);
      end;
   end AES128_CFB_Decrypt;

end TPM2_Session_Crypto;
