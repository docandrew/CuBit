------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared pure-SPARK Login Helper request codec and bounded validation types
--  (SEC-029.7).
--
--  @description
--  Contains ZERO L7 protocol formatters or server-response parsers. Shared by
--  protocol-specific Login Helpers (imap-login.app, smtp-login.app, etc.) so
--  each helper binary compiles ONLY its own wire protocol while reusing the
--  formally proved 224-byte Authenticate_Operation wire decoder.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;

package Login_Helper_Auth_Codec with
   Pure,
   SPARK_Mode => On
is
   package SP  renames CuBit.Secrets_Protocol;
   package LHP renames CuBit.Login_Helper_Protocol;
   use type LHP.Login_Protocol;

   type Byte_Array is array (Natural range <>) of Unsigned_8;

   Maximum_Command_Bytes : constant := 1_024;
   subtype Command_Buffer is Byte_Array (0 .. Maximum_Command_Bytes - 1);
   subtype Command_Len    is Natural range 0 .. Maximum_Command_Bytes;

   subtype Name_Buffer   is String (1 .. LHP.Maximum_Secret_Name_Bytes);
   subtype User_Buffer   is Byte_Array (0 .. LHP.Maximum_Username_Bytes - 1);
   subtype Tag_Buffer    is Byte_Array (0 .. LHP.Maximum_IMAP_Tag_Bytes - 1);
   subtype Secret_Buffer is Byte_Array (0 .. LHP.Maximum_Secret_Bytes - 1);

   subtype Name_Len_Type   is Natural range 0 .. LHP.Maximum_Secret_Name_Bytes;
   subtype User_Len_Type   is Natural range 0 .. LHP.Maximum_Username_Bytes;
   subtype Tag_Len_Type    is Natural range 0 .. LHP.Maximum_IMAP_Tag_Bytes;
   subtype Secret_Len_Type is Natural range 0 .. LHP.Maximum_Secret_Bytes;

   type Decoded_Auth_Request is record
      Proto    : LHP.Login_Protocol := LHP.IMAP_Login;
      Name     : Name_Buffer        := [others => ' '];
      Name_Len : Name_Len_Type      := 0;
      User     : User_Buffer        := [others => 0];
      User_Len : User_Len_Type      := 0;
      Tag      : Tag_Buffer         := [others => 0];
      Tag_Len  : Tag_Len_Type       := 0;
   end record;

   Empty_Auth_Request : constant Decoded_Auth_Request :=
     (Proto    => LHP.IMAP_Login,
      Name     => [others => ' '],
      Name_Len => 0,
      User     => [others => 0],
      User_Len => 0,
      Tag      => [others => 0],
      Tag_Len  => 0);

   function Valid_User (Buf : User_Buffer; Len : User_Len_Type) return Boolean is
     (Len in 1 .. LHP.Maximum_Username_Bytes
      and then (for all I in 0 .. Len - 1 => LHP.Is_Printable_ASCII (Buf (I))))
   with Global => null;

   function Valid_Tag
     (Proto : LHP.Login_Protocol;
      Buf   : Tag_Buffer;
      Len   : Tag_Len_Type) return Boolean is
     (case Proto is
         when LHP.IMAP_Login =>
            Len in 1 .. LHP.Maximum_IMAP_Tag_Bytes
            and then (for all I in 0 .. Len - 1 => LHP.Is_IMAP_Tag_Byte (Buf (I))),
         when LHP.SMTP_Auth_Plain | LHP.HTTP_Bearer | LHP.HTTP_Basic
            | LHP.HTTP_API_Key | LHP.SSH_Ed25519 =>
            Len = 0)
   with Global => null;

   function Valid_Secret (Buf : Secret_Buffer; Len : Secret_Len_Type) return Boolean is
     (Len in 1 .. LHP.Maximum_Secret_Bytes
      and then (for all I in 0 .. Len - 1 => LHP.Is_Printable_ASCII (Buf (I))))
   with Global => null;

   function Valid_Auth_Request (R : Decoded_Auth_Request) return Boolean is
     (R.Name_Len in 1 .. LHP.Maximum_Secret_Name_Bytes
      and then SP.Valid_Name (R.Name (1 .. R.Name_Len))
      and then Valid_User (R.User, R.User_Len)
      and then Valid_Tag (R.Proto, R.Tag, R.Tag_Len))
   with Global => null;

   function Upper (B : Unsigned_8) return Unsigned_8 is
     (if B in Character'Pos ('a') .. Character'Pos ('z') then B - 32 else B)
   with Global => null;

   function Has_No_Control_Bytes (Line : Byte_Array; Len : Natural) return Boolean
   with Global => null,
        Pre    => Line'First = 0
                  and then Line'Last < Natural'Last
                  and then Len <= Line'Length;

   procedure Decode_Auth_Request
     (Raw   : in  Byte_Array;
      Proto : in  LHP.Login_Protocol;
      Req   : out Decoded_Auth_Request;
      OK    : out Boolean)
   with Global => null,
        Pre    => Raw'First = 0 and then Raw'Length = LHP.Auth_Request_Bytes,
        Post   => (if OK then
                     Req.Proto = Proto and then Valid_Auth_Request (Req)
                   else
                     Req = Empty_Auth_Request);

end Login_Helper_Auth_Codec;
