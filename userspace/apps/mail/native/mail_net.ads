------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Non-blocking background IMAPS (993) + SMTPS (465) client over tls.svc
--  (SPARKTLS) using CuBit.UI.Async_Worker. Runs all TLS handshakes and mail
--  I/O off the UI thread with 0% idle CPU and wakes CuBit.UI.App on completion.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with Mail_Model;

package Mail_Net is

   type Job_Kind is (Job_None, Job_Sync_Inbox, Job_Send_SMTP);

   type Net_Result is record
      Kind        : Job_Kind := Job_None;
      Account_Idx : Mail_Model.Account_Index := 1;
      OK          : Boolean := False;
      Fetched     : Natural := 0;
      Summary     : String (1 .. 128) := [others => ' '];
      Summary_Len : Natural range 0 .. 128 := 0;
   end record;

   --  Start the async background mail worker (idempotent).
   --  SEC-029.7: lends untouched TLS connections to the manifest-confined
   --  com.cubit-os.login-helper.mail@1 Login Helper; plaintext account
   --  credentials never enter mail.app.
   procedure Start
     (TLS_Endpoint     : CuBit.Handles.Endpoint;
      Procmgr_Endpoint : CuBit.Handles.Endpoint;
      Started          : out Boolean);

   --  Stop the background mail worker cleanly on exit.
   procedure Stop;

   --  Queue an asynchronous IMAPS INBOX sync for Acc (non-blocking).
   procedure Request_Sync
     (Account_Idx : Mail_Model.Account_Index;
      Acc         : Mail_Model.Account_Info;
      Accepted    : out Boolean);

   --  Queue an asynchronous SMTPS send for Acc (non-blocking).
   procedure Request_Send
     (Account_Idx : Mail_Model.Account_Index;
      Acc         : Mail_Model.Account_Info;
      To_Addr     : String;
      Subject     : String;
      Body_Text   : String;
      Accepted    : out Boolean);

   --  Drain one completed job result (called on UI thread in On_Activity).
   procedure Poll_Result (Result : out Net_Result; Available : out Boolean);

   --  Drain one fetched raw RFC 5322 message from the last sync batch.
   procedure Drain_Synced_Message
     (Account_Idx : out Mail_Model.Account_Index;
      Server_UID  : out Mail_Model.IMAP_UID;
      Unread      : out Boolean;
      Raw_Out     : out String;
      Raw_Len     : out Natural;
      Available   : out Boolean);

   function Is_Busy return Boolean;

end Mail_Net;
