------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK IMAP LOGIN command formatter and single-line greeting/response
--  parser for imap-login.app (SEC-029.7).
--
--  @description
--  Proved at GNATprove level >= 2 with zero pragma Assume:
--    1. Format_IMAP_Login: emits strictly `<Tag> LOGIN "<Esc(User)>" "<Esc(Sec)>"\r\n`
--       escaping '\' and '"', proving output ends in CR/LF and zeroes output
--       on any error.
--    2. IMAP_Greeting_Is_OK / Classify_IMAP_Line: strictly bounded single-line
--       parsers rejecting embedded control bytes, IMAP literal indicators '{N}',
--       and untagged '* BYE'.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Login_Helper_Protocol;
with Login_Helper_Auth_Codec;

package IMAP_Login_Protocol with
   Pure,
   SPARK_Mode => On
is
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC  renames Login_Helper_Auth_Codec;
   use type LHP.Login_Protocol;

   procedure Format_IMAP_Login
     (Req        : in  AC.Decoded_Auth_Request;
      Secret     : in  AC.Secret_Buffer;
      Secret_Len : in  AC.Secret_Len_Type;
      Output     : out AC.Command_Buffer;
      Out_Len    : out AC.Command_Len;
      OK         : out Boolean)
   with Global => null,
        Post   => (if OK then
                     Req.Proto = LHP.IMAP_Login
                     and then AC.Valid_Auth_Request (Req)
                     and then AC.Valid_Secret (Secret, Secret_Len)
                     and then Out_Len in 4 .. AC.Maximum_Command_Bytes
                     and then Output (Out_Len - 2) = 13
                     and then Output (Out_Len - 1) = 10
                     and then (for all I in 0 .. Req.Tag_Len - 1 => Output (I) = Req.Tag (I))
                     and then Output (Req.Tag_Len) = Character'Pos (' ')
                     and then Output (Req.Tag_Len + 1) = Character'Pos ('L')
                     and then Output (Req.Tag_Len + 5) = Character'Pos ('N')
                   else
                     Out_Len = 0
                     and then (for all K in Output'Range => Output (K) = 0));

   function IMAP_Greeting_Is_OK (Line : AC.Byte_Array; Len : Natural) return Boolean
   with Global => null,
        Pre    => Line'First = 0
                  and then Line'Last < Natural'Last
                  and then Len <= Line'Length;

   type IMAP_Line_Kind is (IMAP_Untagged, IMAP_Tag_OK, IMAP_Tag_Rejected, IMAP_Malformed);

   function Classify_IMAP_Line
     (Line    : AC.Byte_Array;
      Len     : Natural;
      Tag     : AC.Tag_Buffer;
      Tag_Len : AC.Tag_Len_Type) return IMAP_Line_Kind
   with Global => null,
        Pre    => Line'First = 0
                  and then Line'Last < Natural'Last
                  and then Len <= Line'Length
                  and then Tag_Len in 1 .. LHP.Maximum_IMAP_Tag_Bytes;

end IMAP_Login_Protocol;
