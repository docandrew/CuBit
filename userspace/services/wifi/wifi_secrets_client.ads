------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Encrypted secrets.svc client for wifi.svc (SEC-029).
--
--  @description
--  Replaces plaintext config.svc storage (wifi.secret.*) with encrypted
--  secrets.svc Tier_System storage under Scope.Secrets [Read Write_Only]
--  "wifi/*", supporting late introduction via CuBit.Introductions.In_Background
--  and volatile CuBit.Secure_Zero wiping of all lent IPC pages.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with CuBit.Wifi_Control;

package Wifi_Secrets_Client is

   package H renames CuBit.Handles;
   package C renames CuBit.Wifi_Control;

   type Secret_Outcome is (Done, Not_Found, Unavailable);

   --  Bind Startup.Secrets if already present, else await late introduction
   --  from devmgr/procmgr in the background.
   procedure Initialize
     (Present  : Boolean;
      Endpoint : H.Endpoint);

   function Available return Boolean;

   --  True once right after secrets.svc arrives via late introduction, so
   --  wifi.svc can invalidate any pre-secrets Remembered_Cache entries.
   function Consume_Just_Arrived return Boolean;

   procedure Store_Passphrase
     (S          : in  C.SSID;
      Passphrase : in  String;
      Outcome    : out Secret_Outcome)
   with Pre => S.Length in 1 .. C.Maximum_SSID
               and then Passphrase'Length in C.Passphrase_Length;

   procedure Read_Passphrase
     (S          : in  C.SSID;
      Buffer     : out String;
      Length     : out Natural;
      Outcome    : out Secret_Outcome)
   with Pre => S.Length in 1 .. C.Maximum_SSID
               and then Buffer'Length >= C.Passphrase_Length'Last;

   procedure Has_Passphrase
     (S       : in  C.SSID;
      Present : out Boolean;
      Outcome : out Secret_Outcome)
   with Pre => S.Length in 1 .. C.Maximum_SSID;

   procedure Forget_Passphrase
     (S       : in  C.SSID;
      Outcome : out Secret_Outcome)
   with Pre => S.Length in 1 .. C.Maximum_SSID;

   --  Close and securely wipe any held secrets.svc loan page on service stop.
   procedure Close;

end Wifi_Secrets_Client;
