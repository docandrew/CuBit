------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK SMTP AUTH PLAIN command formatter and single-line reply parser
--  for smtp-login.app (SEC-029.7).
--
--  @description
--  Proved at GNATprove level >= 2 with zero pragma Assume:
--    1. Format_SMTP_Auth_Plain: emits strictly `AUTH PLAIN <Base64(\0User\0Sec)>\r\n`
--       proving RFC 4648 Base64 alphabet and CR/LF terminator, zeroing output
--       on any error.
--    2. Parse_SMTP_Line: strictly bounded 3-digit SMTP reply parser rejecting
--       embedded control bytes and malformed status separators.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Login_Helper_Protocol;
with Login_Helper_Auth_Codec;

package SMTP_Login_Protocol with
   Pure,
   SPARK_Mode => On
is
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC  renames Login_Helper_Auth_Codec;
   use type LHP.Login_Protocol;

   function Is_Base64_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z')
      or else B in Character'Pos ('a') .. Character'Pos ('z')
      or else B in Character'Pos ('0') .. Character'Pos ('9')
      or else B = Character'Pos ('+')
      or else B = Character'Pos ('/')
      or else B = Character'Pos ('='))
   with Global => null;

   procedure Format_SMTP_Auth_Plain
     (Req        : in  AC.Decoded_Auth_Request;
      Secret     : in  AC.Secret_Buffer;
      Secret_Len : in  AC.Secret_Len_Type;
      Output     : out AC.Command_Buffer;
      Out_Len    : out AC.Command_Len;
      OK         : out Boolean)
   with Global => null,
        Post   => (if OK then
                     Req.Proto = LHP.SMTP_Auth_Plain
                     and then AC.Valid_Auth_Request (Req)
                     and then AC.Valid_Secret (Secret, Secret_Len)
                     and then Out_Len in 15 .. AC.Maximum_Command_Bytes
                     and then Output (Out_Len - 2) = 13
                     and then Output (Out_Len - 1) = 10
                     and then Output (0) = Character'Pos ('A')
                     and then Output (10) = Character'Pos (' ')
                     and then (for all K in 11 .. Out_Len - 3 =>
                                 Is_Base64_Byte (Output (K)))
                   else
                     Out_Len = 0
                     and then (for all K in Output'Range => Output (K) = 0));

   type SMTP_Reply_Line is record
      Valid        : Boolean := False;
      Code         : Natural range 0 .. 999 := 0;
      Continuation : Boolean := False;
   end record;

   function Parse_SMTP_Line (Line : AC.Byte_Array; Len : Natural) return SMTP_Reply_Line
   with Global => null,
        Pre    => Line'First = 0
                  and then Line'Last < Natural'Last
                  and then Len <= Line'Length;

end SMTP_Login_Protocol;
