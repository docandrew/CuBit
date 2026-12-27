------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  IPC protocol between guest-tools.svc and desktop.svc for VM host<->guest
--  clipboard exchange under Clipboard_Domain_Policy.
--
--  @description
--  - Op_Host_Push_Text: guest-tools pushes ordinary UTF-8 text received from
--    the VM host into Desktop_Clipboard (tagged From_Host => True, Ordinary,
--    unranked). Apps still require a live hardware Ctrl+V gesture to paste it.
--  - Op_Host_Poll_Guest: guest-tools polls for newly copied ordinary, unranked
--    guest-originated UTF-8 text (used ONLY when guest.clipboard-mode is
--    "bidirectional"). Desktop_Clipboard unconditionally refuses Sensitive
--    entries, Owner_Rank > 0 entries, and From_Host entries.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Guest_Clipboard_Protocol with Pure, SPARK_Mode => On is

   Op_Host_Push_Text  : constant Unsigned_32 := 16#0450#;
   Op_Host_Poll_Guest : constant Unsigned_32 := 16#0451#;

   Reply_OK          : constant Unsigned_32 := 16#F000#;
   Reply_Nothing_New : constant Unsigned_32 := 16#F020#;
   Reply_Denied      : constant Unsigned_32 := 16#F007#;
   Reply_Err         : constant Unsigned_32 := 16#F001#;

   Max_Text_Bytes : constant := 65_536;
   Loan_Pages     : constant := 16;          --  64 KiB

   type Clipboard_Mode is (Disabled, Host_To_Guest, Bidirectional);

   Setting_Key : constant String := "guest.clipboard-mode";

   function Parse_Mode (Text : String) return Clipboard_Mode is
     (if Text = "disabled" then Disabled
      elsif Text = "bidirectional" then Bidirectional
      else Host_To_Guest);

   function Mode_Text (Mode : Clipboard_Mode) return String is
     (case Mode is
         when Disabled      => "disabled",
         when Host_To_Guest => "host-to-guest",
         when Bidirectional => "bidirectional");

end CuBit.Guest_Clipboard_Protocol;
