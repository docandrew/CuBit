------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secrets_Model with
   SPARK_Mode => On
is
   Hex_Upper : constant array (Unsigned_8 range 0 .. 15) of Character := "0123456789ABCDEF";

   function Enrolled_Slot_Count (Mask : Unsigned_32) return Natural is
      N : Natural := 0;
   begin
      if (Mask and Slot_Bit_Passphrase) /= 0 then
         N := N + 1;
      end if;
      if (Mask and Slot_Bit_Hardware_Key) /= 0 then
         N := N + 1;
      end if;
      if (Mask and Slot_Bit_Recovery_Key) /= 0 then
         N := N + 1;
      end if;
      if (Mask and Slot_Bit_TPM_Boot) /= 0 then
         N := N + 1;
      end if;
      return N;
   end Enrolled_Slot_Count;

   procedure Decode_Metadata_Page
     (Page    : in  Byte_Page;
      Bytes   : in  Natural;
      Entries : out Secret_Entry_Array;
      Count   : out Entry_Count;
      OK      : out Boolean)
   is
      Raw_Count : Natural;
      Pos       : Natural := 2;
      Out_N     : Entry_Count := 0;
   begin
      Entries := [others => (others => <>)];
      Count := 0;
      OK := False;

      if Bytes < 2 then
         return;
      end if;

      Raw_Count := Natural (Page (0)) + Natural (Page (1)) * 256;
      if Raw_Count > 128 then
         return;
      end if;

      for Item in 1 .. Raw_Count loop
         pragma Loop_Invariant (Pos <= Bytes);
         pragma Loop_Invariant (Out_N <= Max_Entries);
         pragma Unreferenced (Item);
         if Bytes - Pos < 10 then
            Entries := [others => (others => <>)];
            Count := 0;
            return;
         end if;
         declare
            NL     : constant Natural := Natural (Page (Pos));
            Holder : Unsigned_64 := 0;
            Flags  : constant Unsigned_8 := Page (Pos + 9);
            Row    : Secret_Entry := (others => <>);
         begin
            if NL = 0 or else NL > Max_Name_Len or else Bytes - Pos < 10 + NL then
               Entries := [others => (others => <>)];
               Count := 0;
               return;
            end if;
            for K in 0 .. 7 loop
               Holder := Holder or Shift_Left (Unsigned_64 (Page (Pos + 1 + K)), K * 8);
            end loop;
            Pos := Pos + 10;
            Row.Name_Len := NL;
            Row.Holder_Role := Holder;
            Row.Use_Revoked := (Flags and 1) /= 0;
            for K in 1 .. NL loop
               pragma Loop_Invariant (Pos + NL - K < Bytes);
               declare
                  B : constant Unsigned_8 := Page (Pos);
               begin
                  if B >= 32 and then B <= 126 then
                     Row.Name (K) := Character'Val (B);
                  else
                     Row.Name (K) := '?';
                  end if;
               end;
               Pos := Pos + 1;
            end loop;
            if Out_N < Max_Entries then
               Out_N := Out_N + 1;
               Entries (Out_N) := Row;
            end if;
         end;
      end loop;

      Count := Out_N;
      OK := True;
   end Decode_Metadata_Page;

   procedure Format_Half_Recovery
     (Key   : Recovery_Bytes;
      Start : Natural;
      Line  : out Recovery_Line)
   with Pre => Start = 0 or else Start = 16
   is
   begin
      Line := [others => ' '];
      for Group in 0 .. 3 loop
         declare
            Base : constant Positive := 1 + Group * 9;
         begin
            if Group > 0 then
               Line (Base - 1) := '-';
            end if;
            for J in 0 .. 3 loop
               declare
                  B : constant Unsigned_8 := Key (Start + Group * 4 + J);
               begin
                  Line (Base + J * 2)     := Hex_Upper (Shift_Right (B, 4) and 16#0F#);
                  Line (Base + J * 2 + 1) := Hex_Upper (B and 16#0F#);
               end;
            end loop;
         end;
      end loop;
   end Format_Half_Recovery;

   procedure Format_Recovery_Lines
     (Key   : in  Recovery_Bytes;
      Line1 : out Recovery_Line;
      Line2 : out Recovery_Line)
   is
   begin
      Format_Half_Recovery (Key, 0, Line1);
      Format_Half_Recovery (Key, 16, Line2);
   end Format_Recovery_Lines;

   procedure Parse_Recovery_Key
     (Text : in  String;
      Key  : out Recovery_Bytes;
      OK   : out Boolean)
   is
      Nibbles  : Natural range 0 .. 64 := 0;
      Have_Hi  : Boolean := False;
      Hi_Nib   : Unsigned_8 := 0;
      Nib      : Unsigned_8;
   begin
      Key := [others => 0];
      OK := False;

      for I in Text'Range loop
         pragma Loop_Invariant (Nibbles <= 64);
         pragma Loop_Invariant (Have_Hi = (Nibbles mod 2 = 1));
         declare
            C : constant Character := Text (I);
         begin
            if C = '-' or else C = ' ' then
               null;
            else
               if C in '0' .. '9' then
                  Nib := Unsigned_8 (Character'Pos (C) - Character'Pos ('0'));
               elsif C in 'A' .. 'F' then
                  Nib := Unsigned_8 (Character'Pos (C) - Character'Pos ('A') + 10);
               elsif C in 'a' .. 'f' then
                  Nib := Unsigned_8 (Character'Pos (C) - Character'Pos ('a') + 10);
               else
                  Key := [others => 0];
                  return;
               end if;

               if Nibbles = 64 then
                  Key := [others => 0];
                  return;
               end if;

               if not Have_Hi then
                  Hi_Nib := Nib;
                  Have_Hi := True;
               else
                  Key (Nibbles / 2) := Shift_Left (Hi_Nib, 4) or Nib;
                  Have_Hi := False;
               end if;
               Nibbles := Nibbles + 1;
            end if;
         end;
      end loop;

      if Nibbles /= 64 or else Have_Hi then
         Key := [others => 0];
         return;
      end if;

      OK := True;
   end Parse_Recovery_Key;

   function Format_TOTP_6 (Code : Unsigned_32) return String is
      Res : String (1 .. 7) := "000 000";
      V   : Unsigned_32 := Code;
   begin
      Res (7) := Character'Val (Character'Pos ('0') + Natural (V mod 10)); V := V / 10;
      Res (6) := Character'Val (Character'Pos ('0') + Natural (V mod 10)); V := V / 10;
      Res (5) := Character'Val (Character'Pos ('0') + Natural (V mod 10)); V := V / 10;
      Res (4) := ' ';
      Res (3) := Character'Val (Character'Pos ('0') + Natural (V mod 10)); V := V / 10;
      Res (2) := Character'Val (Character'Pos ('0') + Natural (V mod 10)); V := V / 10;
      Res (1) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
      return Res;
   end Format_TOTP_6;

   function Mask_Bullets (Len : Natural) return String is
      N   : constant Natural := Natural'Min (Len, 32);
      Res : constant String (1 .. 32) := [others => '*'];
   begin
      if N = 0 then
         return "";
      end if;
      return Res (1 .. N);
   end Mask_Bullets;

   function Format_Natural (V : Natural) return String is
      Tmp : String (1 .. 12) := [others => '0'];
      Res : String (1 .. 12) := [others => '0'];
      Pos : Positive := 12;
      Cur : Natural := V;
      Len : Positive;
   begin
      if Cur = 0 then
         return "0";
      end if;
      while Cur > 0 and then Pos > 1 loop
         pragma Loop_Variant (Decreases => Cur);
         pragma Loop_Invariant (Pos in 1 .. 12);
         Tmp (Pos) := Character'Val (Character'Pos ('0') + (Cur mod 10));
         Cur := Cur / 10;
         if Cur > 0 then
            Pos := Pos - 1;
         end if;
      end loop;
      Len := 12 - Pos + 1;
      for I in 1 .. Len loop
         Res (I) := Tmp (Pos + I - 1);
      end loop;
      return Res (1 .. Len);
   end Format_Natural;

   function Holder_Label (Role : Unsigned_64) return String is
   begin
      case Role is
         when 0  => return "";
         when 12 => return "Network";
         when 24 => return "TLS";
         when 33 => return "Wi-Fi";
         when 37 => return "AI Assistant";
         when 38 => return "Vault";
         when 54 => return "Security Key";
         when 57 => return "Snapshots";
         when 58 => return "System";
         when others => return "App #" & Format_Natural (Natural (Role mod 10_000));
      end case;
   end Holder_Label;

   function Lock_Rule_Summary (R : Room_Lock_Rule) return String is
   begin
      if R.Auth_Code = 2 then
         if R.Confirm then
            return "Security Key + touch";
         elsif R.Presence then
            return "Security Key plugged in";
         else
            return "Security Key required";
         end if;
      elsif R.Auth_Code = 3 then
         return "Company SSO required";
      elsif R.Auth_Code = 1 then
         if R.Shielded then
            return "Passphrase + isolated";
         else
            return "Passphrase or Security Key";
         end if;
      elsif R.Ephemeral then
         return "Clears on exit";
      elsif R.Network_Code = 0 then
         return "Offline only";
      else
         return "Open at sign-in";
      end if;
   end Lock_Rule_Summary;

   function Scale_RGB (RGB : Unsigned_32; Num, Den : Positive) return Unsigned_32 is
      R : constant Natural := Natural (Shift_Right (RGB, 16) and 16#FF#);
      G : constant Natural := Natural (Shift_Right (RGB, 8) and 16#FF#);
      B : constant Natural := Natural (RGB and 16#FF#);
      NR : constant Natural := Natural'Min (255, (R * Num) / Den);
      NG : constant Natural := Natural'Min (255, (G * Num) / Den);
      NB : constant Natural := Natural'Min (255, (B * Num) / Den);
   begin
      return Shift_Left (Unsigned_32 (NR), 16)
        or Shift_Left (Unsigned_32 (NG), 8)
        or Unsigned_32 (NB);
   end Scale_RGB;

end Secrets_Model;
