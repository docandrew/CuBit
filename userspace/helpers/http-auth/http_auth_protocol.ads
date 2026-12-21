------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK HTTP/1.1 authentication request-head decoder and formatter
--  (Bearer, Basic, API-Key) for http-auth.app (SEC-029.7).
--
--  @description
--  Proved at GNATprove level >= 2 with zero pragma Assume:
--    1. Decode_HTTP_Auth_Request: validates the fixed 1,808-byte wire layout,
--       zero reserved bytes, Valid_Name secret reference, allowlisted HTTP
--       method, RFC-safe request path starting with '/', protocol-specific
--       username (HTTP_Basic only, no ':') or API-key header name (HTTP_API_Key
--       only, RFC 7230 token, never Host/Connection/Authorization/Transfer-Encoding),
--       and CRLF-delimited extra headers forbidding header smuggling.
--    2. Format_HTTP_Head: emits a complete HTTP/1.1 request head ending in
--       CR LF CR LF with Host taken strictly from tls.svc's verified peer,
--       Connection: close (blocking keep-alive smuggling), validated extra
--       headers, and the single injected Authorization / API-key header.
--       Zeroes the entire output buffer on any failure.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;
with Login_Helper_Auth_Codec;

package HTTP_Auth_Protocol with
   Pure,
   SPARK_Mode => On
is
   package SP  renames CuBit.Secrets_Protocol;
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC  renames Login_Helper_Auth_Codec;
   use type LHP.Login_Protocol;

   Maximum_Head_Bytes : constant := 2_560;
   subtype Head_Buffer is AC.Byte_Array (0 .. Maximum_Head_Bytes - 1);
   subtype Head_Len    is Natural range 0 .. Maximum_Head_Bytes;

   subtype Header_Name_Buffer is AC.Byte_Array (0 .. LHP.Maximum_HTTP_Header_Name_Bytes - 1);
   subtype Path_Buffer        is AC.Byte_Array (0 .. LHP.Maximum_HTTP_Path_Bytes - 1);
   subtype Extra_Buffer       is AC.Byte_Array (0 .. LHP.Maximum_HTTP_Extra_Bytes - 1);

   subtype Header_Name_Len is Natural range 0 .. LHP.Maximum_HTTP_Header_Name_Bytes;
   subtype Path_Len_Type   is Natural range 0 .. LHP.Maximum_HTTP_Path_Bytes;
   subtype Extra_Len_Type  is Natural range 0 .. LHP.Maximum_HTTP_Extra_Bytes;

   type Decoded_HTTP_Request is record
      Proto       : LHP.Login_Protocol := LHP.HTTP_Bearer;
      Method      : LHP.HTTP_Method    := LHP.HTTP_GET;
      Name        : AC.Name_Buffer     := [others => ' '];
      Name_Len    : AC.Name_Len_Type   := 0;
      User        : AC.User_Buffer     := [others => 0];
      User_Len    : AC.User_Len_Type   := 0;
      Header_Name : Header_Name_Buffer := [others => 0];
      Header_Len  : Header_Name_Len    := 0;
      Path        : Path_Buffer        := [others => 0];
      Path_Len    : Path_Len_Type      := 0;
      Extra       : Extra_Buffer       := [others => 0];
      Extra_Len   : Extra_Len_Type     := 0;
   end record;

   Empty_HTTP_Request : constant Decoded_HTTP_Request :=
     (Proto       => LHP.HTTP_Bearer,
      Method      => LHP.HTTP_GET,
      Name        => [others => ' '],
      Name_Len    => 0,
      User        => [others => 0],
      User_Len    => 0,
      Header_Name => [others => 0],
      Header_Len  => 0,
      Path        => [others => 0],
      Path_Len    => 0,
      Extra       => [others => 0],
      Extra_Len   => 0);

   function Is_HTTP_Protocol (P : LHP.Login_Protocol) return Boolean is
     (P in LHP.HTTP_Bearer | LHP.HTTP_Basic | LHP.HTTP_API_Key)
   with Global => null;

   function Is_Base64_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z')
      or else B in Character'Pos ('a') .. Character'Pos ('z')
      or else B in Character'Pos ('0') .. Character'Pos ('9')
      or else B = Character'Pos ('+')
      or else B = Character'Pos ('/')
      or else B = Character'Pos ('='))
   with Global => null;

   --  RFC 7230 token characters for HTTP header field names.
   function Is_Token_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z')
      or else B in Character'Pos ('a') .. Character'Pos ('z')
      or else B in Character'Pos ('0') .. Character'Pos ('9')
      or else B = Character'Pos ('-')
      or else B = Character'Pos ('_')
      or else B = Character'Pos ('.')
      or else B = Character'Pos ('!'))
   with Global => null;

   --  Visible non-space ASCII for HTTP request-target paths (no SP/CR/LF/CTL).
   function Is_Path_Byte (B : Unsigned_8) return Boolean is
     (B in 33 .. 126)
   with Global => null;

   function Is_Header_Value_Byte (B : Unsigned_8) return Boolean is
     (B in 32 .. 126 or else B = 9)
   with Global => null;

   function Valid_Path (Buf : Path_Buffer; Len : Path_Len_Type) return Boolean is
     (Len in 1 .. LHP.Maximum_HTTP_Path_Bytes
      and then Buf (0) = Character'Pos ('/')
      and then (for all I in 0 .. Len - 1 => Is_Path_Byte (Buf (I))))
   with Global => null;

   function Valid_Basic_User (Buf : AC.User_Buffer; Len : AC.User_Len_Type) return Boolean is
     (Len in 1 .. LHP.Maximum_Username_Bytes
      and then (for all I in 0 .. Len - 1 =>
                  LHP.Is_Printable_ASCII (Buf (I)) and then Buf (I) /= Character'Pos (':')))
   with Global => null;

   function Is_Forbidden_Header_Name
     (Buf   : AC.Byte_Array;
      First : Natural;
      Len   : Natural) return Boolean
   with Global => null,
        Pre    => Buf'Last < Natural'Last
                  and then First in Buf'Range
                  and then Len <= Buf'Last - First + 1;

   function Valid_API_Header_Name
     (Buf : Header_Name_Buffer;
      Len : Header_Name_Len) return Boolean is
     (Len in 1 .. LHP.Maximum_HTTP_Header_Name_Bytes
      and then (for all I in 0 .. Len - 1 => Is_Token_Byte (Buf (I)))
      and then not Is_Forbidden_Header_Name (Buf, 0, Len))
   with Global => null;

   function Valid_Extra_Headers
     (Buf           : Extra_Buffer;
      Len           : Extra_Len_Type;
      Forbid_Custom : Boolean;
      Custom_Name   : Header_Name_Buffer;
      Custom_Len    : Header_Name_Len) return Boolean
   with Global => null;

   function Valid_HTTP_Request (R : Decoded_HTTP_Request) return Boolean is
     (Is_HTTP_Protocol (R.Proto)
      and then R.Name_Len in 1 .. LHP.Maximum_Secret_Name_Bytes
      and then SP.Valid_Name (R.Name (1 .. R.Name_Len))
      and then Valid_Path (R.Path, R.Path_Len)
      and then (case R.Proto is
                   when LHP.HTTP_Basic =>
                      Valid_Basic_User (R.User, R.User_Len) and then R.Header_Len = 0,
                   when LHP.HTTP_API_Key =>
                      R.User_Len = 0 and then Valid_API_Header_Name (R.Header_Name, R.Header_Len),
                   when others =>
                      R.User_Len = 0 and then R.Header_Len = 0)
      and then Valid_Extra_Headers
                 (R.Extra, R.Extra_Len,
                  Forbid_Custom => R.Proto = LHP.HTTP_API_Key,
                  Custom_Name   => R.Header_Name,
                  Custom_Len    => R.Header_Len))
   with Global => null;

   procedure Decode_HTTP_Auth_Request
     (Raw   : in  AC.Byte_Array;
      Proto : in  LHP.Login_Protocol;
      Req   : out Decoded_HTTP_Request;
      OK    : out Boolean)
   with Global => null,
        Pre    => Raw'First = 0 and then Raw'Length = LHP.HTTP_Auth_Request_Bytes,
        Post   => (if OK then
                     Req.Proto = Proto and then Valid_HTTP_Request (Req)
                   else
                     Req = Empty_HTTP_Request);

   procedure Format_HTTP_Head
     (Req        : in  Decoded_HTTP_Request;
      Peer_Host  : in  String;
      Peer_Port  : in  Unsigned_16;
      Secret     : in  AC.Secret_Buffer;
      Secret_Len : in  AC.Secret_Len_Type;
      Output     : out Head_Buffer;
      Out_Len    : out Head_Len;
      OK         : out Boolean)
   with Global => null,
        Pre    => Peer_Host'First = 1
                  and then Peer_Host'Length in 1 .. LHP.Maximum_Peer_Bytes
                  and then Peer_Port in 1 .. 65_535,
        Post   => (if OK then
                     Valid_HTTP_Request (Req)
                     and then AC.Valid_Secret (Secret, Secret_Len)
                     and then Out_Len in 16 .. Maximum_Head_Bytes
                     and then Output (Out_Len - 4) = 13
                     and then Output (Out_Len - 3) = 10
                     and then Output (Out_Len - 2) = 13
                     and then Output (Out_Len - 1) = 10
                   else
                     Out_Len = 0
                     and then (for all K in Output'Range => Output (K) = 0));

end HTTP_Auth_Protocol;
