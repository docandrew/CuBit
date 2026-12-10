------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted tests for Secrets_Model (write-only metadata decoder, Recovery Kit
--  formatting, TOTP display, Room Lock Rules, and slot mask accounting).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Secrets_Model; use Secrets_Model;

procedure Main is
   Checks   : Natural := 0;
   Failures : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   procedure Put_Entry
     (Page   : in out Byte_Page;
      Pos    : in out Natural;
      Name   : String;
      Holder : Unsigned_64;
      Flags  : Unsigned_8)
   is
   begin
      Page (Pos) := Unsigned_8 (Name'Length);
      Pos := Pos + 1;
      for K in 0 .. 7 loop
         Page (Pos + K) := Unsigned_8 (Shift_Right (Holder, K * 8) and 16#FF#);
      end loop;
      Pos := Pos + 8;
      Page (Pos) := Flags;
      Pos := Pos + 1;
      for C of Name loop
         Page (Pos) := Character'Pos (C);
         Pos := Pos + 1;
      end loop;
   end Put_Entry;

begin
   --  1. Enrolled slot accounting & bit helpers.
   Check (Enrolled_Slot_Count (0) = 0, "0 mask -> 0 slots");
   Check (Enrolled_Slot_Count (Slot_Bit_Passphrase) = 1, "Passphrase bit -> 1 slot");
   Check (Enrolled_Slot_Count (Slot_Bit_Passphrase or Slot_Bit_Hardware_Key or Slot_Bit_Recovery_Key) = 3,
          "Passphrase + HWKey + Recovery -> 3 slots");
   Check (Enrolled_Slot_Count (Slot_Bit_Passphrase or Slot_Bit_Hardware_Key
                               or Slot_Bit_Recovery_Key or Slot_Bit_TPM_Boot) = 4,
          "All 4 slot bits -> 4 slots");
   Check (Has_Slot (Slot_Bit_Recovery_Key, Slot_Bit_Recovery_Key), "Has_Slot true for set bit");
   Check (not Has_Slot (Slot_Bit_Recovery_Key, Slot_Bit_Hardware_Key), "Has_Slot false for unset bit");

   --  2. Write-only List_Metadata_Operation page decoding.
   declare
      Page    : Byte_Page := [others => 0];
      Pos     : Natural := 2;
      Entries : Secret_Entry_Array;
      Count   : Entry_Count;
      OK      : Boolean;
   begin
      Page (0) := 2;
      Page (1) := 0;
      Put_Entry (Page, Pos, "wifi/home-5g", 33, 0);
      Put_Entry (Page, Pos, "api/anthropic", 37, 1);
      Decode_Metadata_Page (Page, Pos, Entries, Count, OK);
      Check (OK and then Count = 2, "Decode_Metadata_Page parses 2 valid entries");
      Check (Entries (1).Name (1 .. Entries (1).Name_Len) = "wifi/home-5g"
             and then Entries (1).Holder_Role = 33
             and then not Entries (1).Use_Revoked,
             "Entry 1 matches wifi/home-5g held by role 33");
      Check (Entries (2).Name (1 .. Entries (2).Name_Len) = "api/anthropic"
             and then Entries (2).Holder_Role = 37
             and then Entries (2).Use_Revoked,
             "Entry 2 matches api/anthropic held by role 37 (revoked)");

      --  Truncated buffer fails cleanly with Count = 0.
      Decode_Metadata_Page (Page, Pos - 3, Entries, Count, OK);
      Check (not OK and then Count = 0, "Truncated metadata page rejected safely");

      --  Empty list (0 entries) succeeds cleanly.
      Page (0) := 0;
      Page (1) := 0;
      Decode_Metadata_Page (Page, 2, Entries, Count, OK);
      Check (OK and then Count = 0, "Empty metadata page decodes to 0 entries");
   end;

   --  3. 256-bit Recovery Kit formatter & round-trip parser (SEC-027.3).
   declare
      Seed   : constant Recovery_Bytes := [for I in 0 .. 31 => Unsigned_8 ((I * 17 + 1) mod 256)];
      Parsed : Recovery_Bytes := [others => 0];
      P_OK   : Boolean := False;
      L1, L2 : Recovery_Line;
   begin
      Format_Recovery_Lines (Seed, L1, L2);
      Check (L1 (9) = '-' and then L1 (18) = '-' and then L1 (27) = '-',
             "Recovery line 1 has hyphen group separators: " & L1);
      Check (L2 (9) = '-' and then L2 (18) = '-' and then L2 (27) = '-',
             "Recovery line 2 has hyphen group separators: " & L2);
      Check (L1 /= L2, "Recovery lines 1 and 2 carry distinct 128-bit halves");
      Parse_Recovery_Key (L1 & "-" & L2, Parsed, P_OK);
      Check (P_OK and then Parsed = Seed,
             "SEC-027.3: Parse_Recovery_Key round-trips formatted Recovery Kit exactly");
      Parse_Recovery_Key ("not-a-valid-key", Parsed, P_OK);
      Check (not P_OK and then (for all B of Parsed => B = 0),
             "SEC-027.3: Parse_Recovery_Key rejects malformed input and zeroizes output");
   end;

   --  4. TOTP formatting, masking, holders, and Room Lock Rules.
   Check (Format_TOTP_6 (482_917) = "482 917", "Format_TOTP_6 formats 482 917");
   Check (Format_TOTP_6 (42) = "000 042", "Format_TOTP_6 zero-pads leading digits");
   Check (Mask_Bullets (0) = "" and then Mask_Bullets (5) = "*****", "Mask_Bullets masks cleanly");
   Check (Holder_Label (37) = "AI Assistant" and then Holder_Label (0) = "", "Holder_Label names services");

   declare
      R_HW   : constant Room_Lock_Rule := (Auth_Code => 2, Confirm => True, others => <>);
      R_SSO  : constant Room_Lock_Rule := (Auth_Code => 3, others => <>);
      R_Air  : constant Room_Lock_Rule := (Auth_Code => 0, Network_Code => 0, others => <>);
      R_Eph  : constant Room_Lock_Rule := (Auth_Code => 0, Ephemeral => True, others => <>);
   begin
      Check (Lock_Rule_Summary (R_HW) = "Security Key + touch", "HWKey+Confirm rule text");
      Check (Lock_Rule_Summary (R_SSO) = "Company SSO required", "SSO MFA rule text");
      Check (Lock_Rule_Summary (R_Air) = "Offline only", "Air-gap rule text");
      Check (Lock_Rule_Summary (R_Eph) = "Clears on exit", "Ephemeral rule text");
   end;

   Check (Format_Natural (0) = "0" and then Format_Natural (600_000) = "600000", "Format_Natural");
   Check (Scale_RGB (16#2563EB#, 115, 100) <= 16#FFFFFF#, "Scale_RGB stays in 24-bit bounds");

   Ada.Text_IO.Put_Line
     ("secrets-app:" & Natural'Image (Checks) & " checks," & Natural'Image (Failures) & " failed");
   if Failures > 0 then
      raise Program_Error;
   end if;
end Main;
