------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK deterministic Wi-Fi SSID -> secrets.svc name mapping.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKTLSCrypto.Hashing.SHA256;

package body Wifi_Secret_Names with
   SPARK_Mode => On
is
   Hex_Chars : constant String (1 .. 16) := "0123456789abcdef";

   function Hex_Nibble (N : Unsigned_8) return Character is
     (Hex_Chars (Natural (N and 16#0F#) + 1))
   with Global => null;

   procedure Make_Secret_Name
     (SSID : in  Byte_Seq;
      Name : out Secret_Name_Buffer;
      Len  : out Secret_Name_Length)
   is
      Digest    : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Label     : String (1 .. Max_Label_Chars) := [others => ' '];
      Label_Len : Natural range 0 .. Max_Label_Chars := 0;
      Last_Dash : Boolean := True;
      Pos       : Positive;
   begin
      Name := [others => ' '];
      declare
         Raw : Byte_Seq (0 .. SSID'Length - 1) := [others => 0];
      begin
         for I in 0 .. Natural (SSID'Length) - 1 loop
            Raw (N32 (I)) := SSID (SSID'First + N32 (I));
         end loop;
         SPARKTLSCrypto.Hashing.SHA256.Hash (Digest, Raw);
      end;

      for I in 0 .. Natural (SSID'Length) - 1 loop
         pragma Loop_Invariant (Label_Len <= I and then Label_Len <= Max_Label_Chars);
         pragma Loop_Invariant
           (for all K in 1 .. Label_Len => Is_Safe_Label_Char (Label (K)));
         exit when Label_Len = Max_Label_Chars;
         declare
            B : constant Unsigned_8 := Unsigned_8 (SSID (SSID'First + N32 (I)));
            C : Character;
         begin
            if B in 65 .. 90 then
               --  Fold uppercase ASCII 'A'..'Z' to lowercase 'a'..'z'.
               C := Character'Val (Natural (B) + 32);
               Label_Len := Label_Len + 1;
               Label (Label_Len) := C;
               Last_Dash := False;
            elsif B in 32 .. 126 then
               C := Character'Val (Natural (B));
               if Is_Safe_Label_Char (C) then
                  Label_Len := Label_Len + 1;
                  Label (Label_Len) := C;
                  Last_Dash := (C = '-');
               elsif not Last_Dash then
                  Label_Len := Label_Len + 1;
                  Label (Label_Len) := '-';
                  Last_Dash := True;
               end if;
            elsif not Last_Dash then
               Label_Len := Label_Len + 1;
               Label (Label_Len) := '-';
               Last_Dash := True;
            end if;
         end;
      end loop;

      while Label_Len > 0 and then Label (Label_Len) = '-' loop
         pragma Loop_Invariant
           (for all K in 1 .. Label_Len => Is_Safe_Label_Char (Label (K)));
         Label_Len := Label_Len - 1;
      end loop;

      if Label_Len = 0 then
         Label (1 .. 3) := "net";
         Label_Len := 3;
      end if;

      Name (1 .. 5) := Prefix_Text;
      Pos := 6;
      for K in 1 .. Label_Len loop
         pragma Loop_Invariant (Pos = 5 + K);
         pragma Loop_Invariant (Name (1 .. 5) = Prefix_Text);
         pragma Loop_Invariant
           (for all J in 6 .. Pos - 1 => Is_Safe_Label_Char (Name (J)));
         Name (Pos) := Label (K);
         Pos := Pos + 1;
      end loop;

      Name (Pos) := '-';
      Pos := Pos + 1;

      for B_Idx in 0 .. 3 loop
         pragma Loop_Invariant (Pos = 7 + Label_Len + 2 * B_Idx);
         pragma Loop_Invariant (Name (1 .. 5) = Prefix_Text);
         pragma Loop_Invariant
           (for all J in 6 .. Pos - 1 => Is_Safe_Label_Char (Name (J)));
         declare
            Val : constant Unsigned_8 := Unsigned_8 (Digest (N32 (B_Idx)));
         begin
            Name (Pos) := Hex_Nibble (Shift_Right (Val, 4));
            Name (Pos + 1) := Hex_Nibble (Val and 16#0F#);
            Pos := Pos + 2;
         end;
      end loop;

      Len := Pos - 1;
      pragma Assert (Len = 14 + Label_Len);
      pragma Assert (Name (1 .. 5) = Prefix_Text);
      pragma Assert (for all J in 6 .. Len => Is_Safe_Label_Char (Name (J)));
      pragma Assert (for all J in 1 .. Len => SP.Valid_Name_Char (Name (J)));
   end Make_Secret_Name;

end Wifi_Secret_Names;
