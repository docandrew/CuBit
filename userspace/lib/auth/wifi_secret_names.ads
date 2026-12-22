------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK deterministic, collision-resistant secrets.svc naming for
--  IEEE 802.11 Wi-Fi SSIDs (SEC-029).
--
--  @description
--  Maps any 1..32-byte SSID to a valid secrets.svc name of the form
--  "wifi/<sanitized-label>-<8-hex-sha256>" (15..38 ASCII bytes). Guarantees
--  CuBit.Secrets_Protocol.Valid_Name and matching Scope.Secrets "wifi/*"
--  at GNATprove level 2 with 0 pragma Assume.
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl; use SPARKNaCl;
with CuBit.Secrets_Protocol;

package Wifi_Secret_Names with
   SPARK_Mode => On
is
   package SP renames CuBit.Secrets_Protocol;

   Max_SSID_Bytes   : constant := 32;
   Max_Label_Chars  : constant := 24;
   Prefix_Text      : constant String := "wifi/";
   Min_Name_Length  : constant := 15;  --  "wifi/" (5) + "a" (1) + "-" (1) + 8 hex
   Max_Name_Length  : constant := 38;  --  "wifi/" (5) + 24 + "-" (1) + 8 hex

   subtype Secret_Name_Length is Positive range Min_Name_Length .. Max_Name_Length;
   subtype Secret_Name_Buffer is String (1 .. SP.Maximum_Name_Bytes);

   function Is_Safe_Label_Char (C : Character) return Boolean is
     (C in 'a' .. 'z' | '0' .. '9' | '-')
   with Global => null;

   procedure Make_Secret_Name
     (SSID : in  Byte_Seq;
      Name : out Secret_Name_Buffer;
      Len  : out Secret_Name_Length)
   with Global => null,
        Pre    => SSID'Length in 1 .. Max_SSID_Bytes,
        Post   => SP.Valid_Name (Name (1 .. Len))
                  and then Name (1 .. 5) = Prefix_Text;

end Wifi_Secret_Names;
