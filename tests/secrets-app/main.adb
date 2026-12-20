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

   procedure Put_Entry_V2
     (Page       : in out Byte_Page;
      Pos        : in out Natural;
      Name       : String;
      Holder_ID  : String;
      Flags      : Unsigned_8;
      Peer       : String := "";
      Port       : Unsigned_16 := 0)
   is
      TCnt : constant Unsigned_8 := (if Peer'Length > 0 and then Port > 0 then 1 else 0);
   begin
      Page (Pos)     := Unsigned_8 (Name'Length);
      Page (Pos + 1) := Unsigned_8 (Holder_ID'Length);
      Page (Pos + 2) := Flags;
      Page (Pos + 3) := TCnt;
      Pos := Pos + 4;
      for C of Name loop
         Page (Pos) := Character'Pos (C); Pos := Pos + 1;
      end loop;
      for C of Holder_ID loop
         Page (Pos) := Character'Pos (C); Pos := Pos + 1;
      end loop;
      if TCnt = 1 then
         Page (Pos)     := 23; --  tls.svc role
         Page (Pos + 1) := 0;
         Page (Pos + 2) := 0;
         Page (Pos + 3) := 0;
         Page (Pos + 4) := Unsigned_8 (Port and 16#FF#);
         Page (Pos + 5) := Unsigned_8 (Shift_Right (Port, 8) and 16#FF#);
         Page (Pos + 6) := Unsigned_8 (Peer'Length);
         Pos := Pos + 7;
         for C of Peer loop
            Page (Pos) := Character'Pos (C); Pos := Pos + 1;
         end loop;
      end if;
   end Put_Entry_V2;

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

   --  2. Write-only List_Metadata_Operation v2 page decoding (SEC-029.3).
   declare
      Page    : Byte_Page := [others => 0];
      Pos     : Natural := 4;
      Entries : Secret_Entry_Array;
      Count   : Entry_Count;
      OK      : Boolean;
   begin
      Page (0) := 16#02#;
      Page (1) := 16#CB#;
      Page (2) := 2;
      Page (3) := 0;
      Put_Entry_V2 (Page, Pos, "mail/acc-1", "com.cubit-os.mail", 0, "imap.fastmail.com", 993);
      Put_Entry_V2 (Page, Pos, "api/anthropic", "com.cubit.llm", 1);
      Decode_Metadata_Page (Page, Pos, Entries, Count, OK);
      Check (OK and then Count = 2, "Decode_Metadata_Page parses 2 valid v2 entries");
      Check (Entries (1).Name (1 .. Entries (1).Name_Len) = "mail/acc-1"
             and then Entries (1).Holder_ID (1 .. Entries (1).Holder_Len) = "com.cubit-os.mail"
             and then Entries (1).Target_Count = 1
             and then Entries (1).Targets_Summary (1 .. Entries (1).Summary_Len) = "imap.fastmail.com:993"
             and then not Entries (1).Use_Revoked,
             "Entry 1 decodes mail/acc-1 held by com.cubit-os.mail pinned to imap.fastmail.com:993");
      Check (Entries (2).Name (1 .. Entries (2).Name_Len) = "api/anthropic"
             and then Entries (2).Holder_ID (1 .. Entries (2).Holder_Len) = "com.cubit.llm"
             and then Entries (2).Use_Revoked,
             "Entry 2 decodes api/anthropic held by com.cubit.llm (revoked)");

      --  Truncated buffer fails cleanly with Count = 0.
      Decode_Metadata_Page (Page, Pos - 3, Entries, Count, OK);
      Check (not OK and then Count = 0, "Truncated metadata page rejected safely");

      --  Empty list (0 entries) succeeds cleanly.
      Page (2) := 0;
      Page (3) := 0;
      Decode_Metadata_Page (Page, 4, Entries, Count, OK);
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

   --  5. Passphrase strength indicator (SEC-029.6 Wave 5).
   Check (Evaluate_Passphrase_Strength ("short") = Pass_Too_Short,
          "Passphrase < 8 chars is Pass_Too_Short");
   Check (Evaluate_Passphrase_Strength ("abcdefgh") = Pass_Weak,
          "8-char lowercase passphrase is Pass_Weak");
   Check (Evaluate_Passphrase_Strength ("Secret2026") = Pass_Fair,
          "10-char mixed passphrase is Pass_Fair");
   Check (Evaluate_Passphrase_Strength ("CuBit-Vault!2026") = Pass_Strong,
          "16-char multi-class passphrase is Pass_Strong");
   Check (Strength_Label (Pass_Strong)'Length > 0, "Strength_Label returns human text");

   Ada.Text_IO.Put_Line
     ("secrets-app:" & Natural'Image (Checks) & " checks," & Natural'Image (Failures) & " failed");
   if Failures > 0 then
      raise Program_Error;
   end if;
end Main;
