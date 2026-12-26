------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native entry point for CuBit Mail & Contacts (mail.app, APP-010.16).
--  Zero-exec sandbox (no may_launch), scoped IMAPS (993) + SMTPS (465) over
--  tls.svc (SPARKTLS), secrets.svc credential storage, AES-256-GCM encrypted
--  @home/Mail/ persistence, isolated Per_Caller docs.app attachment previews,
--  real Desktop Clipboard copy/paste, and 0% idle CPU (`Activity_Wait => True`).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Deadlines;
with CuBit.Desktop_Protocol;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Interface_Activation;
with CuBit.Interface_Client;
with CuBit.Kernel_ABI;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Mail;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Models_IPC;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Secrets.Client;
with CuBit.Secrets_Protocol;
with CuBit.Secrets_Enroll_Protocol;
with CuBit.Login_Helper_Protocol;
with CuBit.TLS_Protocol;
with CuBit.Secure_Zero;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with CuBit.Zone_Storage;
with Mail_CCL;
with Mail_Model;
with Mail_Net;
with Mail_View;
with Startup;

procedure Main is
   use ASCII;
   package MM   renames Mail_Model;
   package MV   renames Mail_View;
   package CM   renames CuBit.Mail;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package ABI  renames CuBit.Kernel_ABI;
   package SP    renames CuBit.Secrets_Protocol;
   package Sec   renames CuBit.Secrets.Client;
   package FCS   renames CuBit.Foundation.Contracts.Secrets;
   package SEP_E renames CuBit.Secrets_Enroll_Protocol;
   package LHP   renames CuBit.Login_Helper_Protocol;
   package TP   renames CuBit.TLS_Protocol;
   package ZS   renames CuBit.Zone_Storage;
   package CB   renames CuBit.UI.Clipboard;
   package TT   renames CuBit.UI.Tooltips;
   use type CuBit.Streams.StreamId, MV.Host_Action, MV.Focus_Field, CuBit.UI.App.Open_Result,
            IA.Activation_Status, CuBit.Keys.Key, CB.Outcome,
            MM.Account_Count_Type, MM.Email_Count;

   OP_DOCS_RENDER_PREVIEW : constant Unsigned_32 := 16#0250#;
   FAULT_PROBE_MAGIC      : constant Unsigned_64 := 16#DEAD_FA17#;
   WORKER_LOAN_PAGES      : constant Unsigned_64 := 4; --  16 KiB
   WORKER_LOAN_BYTES      : constant Natural := 16_384;
   DOCS_RENDER_CONTRACT   : constant String := "com.cubit-os.docs.render@1";
   SAMPLE_ATTACHMENT      : constant String :=
     "# Q4 Architecture Review" & LF & LF
     & "Zero-cap Per_Caller worker rendering attachment bytes strictly over lent RAM." & LF;

   INITIAL_WIDTH  : constant Positive := 1020;
   INITIAL_HEIGHT : constant Positive := 660;
   MIN_WIDTH      : constant Positive := 780;
   MIN_HEIGHT     : constant Positive := 500;

   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named
       ("mail-app.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : MV.View_State;

   Events_Outlet  : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Todos_Outlet   : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   Pending_Action : MV.Host_Action := MV.Action_None;

   Procmgr_EP     : H.Endpoint := H.No_Endpoint;
   FS_EP          : H.Endpoint := H.No_Endpoint;
   Secrets_EP     : H.Endpoint := H.No_Endpoint;
   TLS_EP         : H.Endpoint := H.No_Endpoint;
   Models_EP      : H.Endpoint := H.No_Endpoint;
   Models_Ready   : Boolean := False;
   Docs_EP        : H.Endpoint := H.No_Endpoint;
   Docs_PID       : Unsigned_64 := 0;
   Docs_Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Secrets_Loan   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Net_Ready      : Boolean := False;
   Nonce_Counter  : Natural := 1;
   Last_Sync_Ms   : Unsigned_64 := 0;

   --  Reusable off-stack I/O buffers (zero stack bloat)
   Storage_Buf : String (1 .. ZS.Max_File_Bytes) := [others => ' '];
   Vault_Blob  : CM.Octet_Array (1 .. ZS.Max_File_Bytes) := [others => 0];
   Vault_Key   : CM.Vault_Key := MM.Derive_Zone_Vault_Key ("cubit-mail-zone-default-v1");

   ---------------------------------------------------------------------------
   --  secrets.svc helpers (FIPS 140-3 encrypted Safe Deposit Box)
   ---------------------------------------------------------------------------
   procedure Ensure_Secrets_Loan (Ready : out Boolean) is
   begin
      if CuBit.Memory_Loans.Ready (Secrets_Loan) then
         Ready := True;
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Secrets_Loan, Ready);
   end Ensure_Secrets_Loan;

   procedure Wipe_Secrets_Loan is
   begin
      if CuBit.Memory_Loans.Ready (Secrets_Loan) then
         CuBit.Secure_Zero.Wipe_Span (Secrets_Loan.Base, 4_096);
      end if;
   end Wipe_Secrets_Loan;

   --  SEC-029.2: Check whether an account's delegated secret ("mail/acc-*")
   --  is enrolled in secrets.svc without ever requesting or reading its value.
   procedure Check_Secret_Enrolled (Name_Str : String; Enrolled : out Boolean) is
      Ready   : Boolean := False;
      Reply_W : MessageWords;
      Out_S   : Sec.Call_Outcome;
   begin
      Enrolled := False;
      if not H.Valid (Secrets_EP) or else not SP.Valid_Name (Name_Str) then
         return;
      end if;
      Ensure_Secrets_Loan (Ready);
      if not Ready then
         return;
      end if;
      Wipe_Secrets_Loan;
      declare
         Page : String (1 .. 4_096) with Import, Address => Secrets_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
      end;
      Sec.Call_Contract
        (Target      => Secrets_EP,
         Op          => FCS.Op_Status,
         Words       => [SP.Tier_Default, 0, Unsigned_64 (Name_Str'Length), 0],
         Word_Count  => 4,
         Loan        => Secrets_Loan,
         Reply_Words => Reply_W,
         Outcome     => Out_S,
         Deadline_Ms => 2_000,
         Wipe_After  => True);
      Wipe_Secrets_Loan;
      Enrolled := Sec.Succeeded (Out_S) and then Reply_W (0) = 1;
   end Check_Secret_Enrolled;

   procedure Fetch_Secret (Name_Str : String; Val_Out : out String; Val_Len : out Natural; OK : out Boolean) is
      Ready   : Boolean := False;
      Reply_W : MessageWords;
      Out_S   : Sec.Call_Outcome;
   begin
      Val_Out := [others => ' '];
      Val_Len := 0;
      OK := False;
      if not H.Valid (Secrets_EP) or else not SP.Valid_Name (Name_Str) then
         return;
      end if;
      Ensure_Secrets_Loan (Ready);
      if not Ready then
         return;
      end if;
      Wipe_Secrets_Loan;
      declare
         Page : String (1 .. 4_096) with Import, Address => Secrets_Loan.Base;
      begin
         Page (1 .. Name_Str'Length) := Name_Str;
      end;
      Sec.Call_Contract
        (Target      => Secrets_EP,
         Op          => FCS.Op_Use,
         Words       => [SP.Tier_Default, 0, Unsigned_64 (Name_Str'Length), 0],
         Word_Count  => 4,
         Loan        => Secrets_Loan,
         Reply_Words => Reply_W,
         Outcome     => Out_S,
         Deadline_Ms => 2_000,
         Wipe_After  => False);
      if Sec.Succeeded (Out_S) then
         declare
            N    : constant Natural :=
              Natural'Min (Val_Out'Length, Natural (Unsigned_64'Min (Reply_W (0), 256)));
            Page : String (1 .. 4_096) with Import, Address => Secrets_Loan.Base;
         begin
            if N > 0 then
               Val_Out (Val_Out'First .. Val_Out'First + N - 1) := Page (1 .. N);
               Val_Len := N;
               OK := True;
            end if;
         end;
      end if;
      Wipe_Secrets_Loan;
   end Fetch_Secret;

   ---------------------------------------------------------------------------
   --  @home/Mail/ Zone Storage Persistence (AES-256-GCM encrypted cache)
   ---------------------------------------------------------------------------
   procedure Save_Zone_State is
      Len   : Natural := 0;
      OK    : Boolean := False;
      Nonce : CM.Vault_Nonce;
   begin
      if not H.Valid (FS_EP) then
         return;
      end if;
      ZS.Ensure_Dir (FS_EP, "@home/Mail");

      --  1. Non-secret account config (credentials stay in secrets.svc!)
      MM.Format_Accounts_Config (View.Model, Storage_Buf, Len);
      if Len > 0 then
         ZS.Write_Text_File (FS_EP, "@home/Mail/accounts.cfg", Storage_Buf (1 .. Len), OK);
      end if;

      --  2. RFC 6350 vCard 4.0 contacts
      MM.Format_Contacts_VCard (View.Model, Storage_Buf, Len);
      ZS.Write_Text_File (FS_EP, "@home/Mail/contacts.vcf", Storage_Buf (1 .. Len), OK);

      --  3. FIPS 140-3 AES-256-GCM sealed mail cache
      Nonce_Counter := Nonce_Counter + 1;
      Nonce := MM.Make_Nonce (CuBit.Monotonic.Microseconds, Nonce_Counter);
      MM.Seal_Cache_Blob (View.Model, Vault_Key, Nonce, Vault_Blob, Len, OK);
      if OK and then Len > 0 and then Len <= Storage_Buf'Length then
         for I in 1 .. Len loop
            Storage_Buf (I) := Character'Val (Natural (Vault_Blob (I)));
         end loop;
         ZS.Write_Text_File (FS_EP, "@home/Mail/cache.enc", Storage_Buf (1 .. Len), OK);
         if OK then
            View.Model.Vault_Sealed := True;
         end if;
      end if;
   end Save_Zone_State;

   procedure Load_Zone_State is
      Len : Natural := 0;
      OK  : Boolean := False;
      Sec_Val : String (1 .. 256);
      Sec_Len : Natural := 0;
   begin
      --  Derive per-zone cache vault key from secrets.svc (mail/cache-key scope)
      Fetch_Secret ("mail/cache-key", Sec_Val, Sec_Len, OK);
      if OK and then Sec_Len > 0 then
         Vault_Key := MM.Derive_Zone_Vault_Key (Sec_Val (1 .. Sec_Len));
         CuBit.Secure_Zero.Wipe_String (Sec_Val);
      end if;

      if not H.Valid (FS_EP) then
         return;
      end if;

      ZS.Read_Text_File (FS_EP, "@home/Mail/accounts.cfg", Storage_Buf, Len, OK);
      if OK and then Len > 0 then
         MM.Parse_Accounts_Config (View.Model, Storage_Buf (1 .. Len));
         for I in 1 .. View.Model.Account_Count loop
            declare
               Key_S    : constant String :=
                 View.Model.Accounts (I).Secret_Key (1 .. View.Model.Accounts (I).Secret_Len);
               Enrolled : Boolean := False;
            begin
               if Key_S'Length > 0 then
                  Check_Secret_Enrolled (Key_S, Enrolled);
                  MM.Set_Password_Enrolled (View.Model, I, Enrolled);
               end if;
            end;
         end loop;
      end if;

      ZS.Read_Text_File (FS_EP, "@home/Mail/contacts.vcf", Storage_Buf, Len, OK);
      if OK and then Len > 0 then
         MM.Parse_Contacts_VCard (View.Model, Storage_Buf (1 .. Len));
      end if;

      ZS.Read_Text_File (FS_EP, "@home/Mail/cache.enc", Storage_Buf, Len, OK);
      if OK and then Len > 32 and then Len <= Vault_Blob'Length then
         for I in 1 .. Len loop
            Vault_Blob (I) := Unsigned_8 (Character'Pos (Storage_Buf (I)));
         end loop;
         MM.Open_Cache_Blob (View.Model, Vault_Key, Vault_Blob (1 .. Len), OK);
         if OK then
            debugPrint ("mail-app: loaded" & MM.Email_Count'Image (View.Model.Thread_Count) &
                        " decrypted message(s) from @home/Mail/cache.enc" & LF);
         end if;
      end if;
   end Load_Zone_State;

   ---------------------------------------------------------------------------
   --  Isolated zero-cap Per_Caller docs.app attachment preview worker
   ---------------------------------------------------------------------------
   procedure Close_Docs_Worker_EP is
      Ign : HIPC.Close_Result;
      pragma Unreferenced (Ign);
   begin
      if H.Valid (Docs_EP) then
         Ign := HIPC.Close (Docs_EP);
         Docs_EP := H.No_Endpoint;
      end if;
      Docs_PID := 0;
   end Close_Docs_Worker_EP;

   procedure Ensure_Docs_Worker (Ready : out Boolean) is
      St : IA.Activation_Status := IA.Status_Not_Available;
   begin
      if H.Valid (Docs_EP) then
         Ready := True;
         return;
      end if;
      Ready := False;
      if not H.Valid (Procmgr_EP) then
         return;
      end if;
      CuBit.Interface_Client.Bind
        (Procmgr_EP   => Procmgr_EP,
         Contract     => DOCS_RENDER_CONTRACT,
         Timeout_Ms   => 3_500,
         Provider_EP  => Docs_EP,
         Provider_PID => Docs_PID,
         Status       => St);
      if St = IA.Status_OK and then H.Valid (Docs_EP) then
         Ready := True;
      else
         Close_Docs_Worker_EP;
      end if;
   end Ensure_Docs_Worker;

   procedure Call_Docs_Preview
     (Payload     : String;
      Fault_Probe : Boolean;
      Pages_Out   : out Natural;
      Bytes_Out   : out Natural;
      OK          : out Boolean)
   is
      Loan_OK : Boolean := False;
      Req     : Message := NULL_MESSAGE;
      Rep     : Message := NULL_MESSAGE;
      Call_OK : Boolean := False;
      In_Len  : constant Natural := Natural'Min (Payload'Length, WORKER_LOAN_BYTES);
   begin
      Pages_Out := 0;
      Bytes_Out := 0;
      OK := False;
      if not H.Valid (Docs_EP) then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Docs_Loan) then
         CuBit.Memory_Loans.Create_Mapped (WORKER_LOAN_PAGES, Docs_Loan, Loan_OK);
         if not Loan_OK then
            return;
         end if;
      end if;
      declare
         Buf : array (1 .. WORKER_LOAN_BYTES) of Unsigned_8
           with Import, Address => Docs_Loan.Base;
      begin
         for I in 1 .. In_Len loop
            Buf (I) := Unsigned_8 (Character'Pos (Payload (Payload'First + I - 1)));
         end loop;
      end;

      Req.tag := (label => OP_DOCS_RENDER_PREVIEW, length => 3,
                  protocol => 0, ipc => <>, reserved => 0);
      Req.words (0) := Unsigned_64 (In_Len);
      Req.words (1) := 0;
      Req.words (2) := (if Fault_Probe then FAULT_PROBE_MAGIC else 0);
      CuBit.Memory_Loans.Call_Lending
        (Target   => Docs_EP,
         Item     => Docs_Loan,
         Writable => True,
         Request  => Req,
         Reply    => Rep,
         OK       => Call_OK,
         Deadline => CuBit.Monotonic.Milliseconds + 1_500);
      CuBit.Memory_Loans.Revoke_Peers (Docs_Loan);

      if Call_OK and then Rep.tag.label = ABI.Reply_OK and then Rep.tag.length >= 2 then
         Bytes_Out := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (WORKER_LOAN_BYTES)));
         Pages_Out := Natural (Unsigned_64'Min (Rep.words (1), 1_000));
         OK := True;
      end if;
   end Call_Docs_Preview;

   procedure Run_Attachment_Preview (Payload : String; Title : String; Fault_Probe : Boolean) is
      Ready     : Boolean := False;
      Pages     : Natural := 0;
      Out_Bytes : Natural := 0;
      OK        : Boolean := False;
      Old_PID   : Unsigned_64 := 0;
   begin
      Ensure_Docs_Worker (Ready);
      if not Ready then
         MM.Set_Attachment_Preview (View.Model, Title, Payload);
         return;
      end if;
      Old_PID := Docs_PID;
      Call_Docs_Preview
        (Payload     => (if Fault_Probe then "%PDF-FAULT-PROBE" else Payload),
         Fault_Probe => Fault_Probe,
         Pages_Out   => Pages,
         Bytes_Out   => Out_Bytes,
         OK          => OK);
      if OK and then Out_Bytes > 0 then
         declare
            Buf    : array (1 .. WORKER_LOAN_BYTES) of Unsigned_8
              with Import, Address => Docs_Loan.Base;
            Show_N : constant Natural := Natural'Min (Out_Bytes, 1024);
            Text   : String (1 .. Show_N);
         begin
            for I in 1 .. Show_N loop
               Text (I) := Character'Val (Buf (I));
            end loop;
            MM.Set_Attachment_Preview (View.Model, Title, Text);
         end;
      else
         Close_Docs_Worker_EP;
         debugPrint ("mail-app: Per_Caller docs.app worker faulted (pid=" &
                     Unsigned_64'Image (Old_PID) & "); caller healthy" & LF);
         Ensure_Docs_Worker (Ready);
         if Ready then
            Call_Docs_Preview (Payload, False, Pages, Out_Bytes, OK);
            if OK and then Out_Bytes > 0 then
               declare
                  Buf    : array (1 .. WORKER_LOAN_BYTES) of Unsigned_8
                    with Import, Address => Docs_Loan.Base;
                  Show_N : constant Natural := Natural'Min (Out_Bytes, 1024);
                  Text   : String (1 .. Show_N);
               begin
                  for I in 1 .. Show_N loop
                     Text (I) := Character'Val (Buf (I));
                  end loop;
                  MM.Set_Attachment_Preview (View.Model, Title, Text);
               end;
            end if;
         end if;
      end if;
   end Run_Attachment_Preview;

   ---------------------------------------------------------------------------
   --  Async IMAPS Sync & SMTPS Send triggers
   ---------------------------------------------------------------------------
   procedure Trigger_Sync_All is
      Submitted : Natural := 0;
      Acc_OK    : Boolean := False;
   begin
      if View.Model.Account_Count = 0 then
         MV.Open_Account_Modal (View, MM.No_Account);
         return;
      end if;
      if not Net_Ready then
         MM.Set_Status (View.Model, "Network TLS service (tls.svc) unavailable");
         return;
      end if;
      for I in 1 .. View.Model.Account_Count loop
         if View.Model.Accounts (I).Password_Enrolled then
            Mail_Net.Request_Sync (I, View.Model.Accounts (I), Acc_OK);
            if Acc_OK then
               View.Model.Accounts (I).Syncing := True;
               Submitted := Submitted + 1;
            end if;
         end if;
      end loop;
      if Submitted > 0 then
         View.Model.Sync_In_Flight := True;
         MM.Set_Status (View.Model, "Syncing IMAPS inbox via zero-knowledge delegated TLS...");
      else
         MM.Set_Status (View.Model, "Enroll your App Password in Secrets to sync");
         MV.Open_Account_Modal (View, (if View.Model.Active_Account > 0 then View.Model.Active_Account else 1));
      end if;
   end Trigger_Sync_All;

   procedure Flush_Pending_Send is
      Item : MM.Pending_Send_Item;
      OK   : Boolean := False;
   begin
      MM.Consume_Pending_Send (View.Model, Item);
      if Item.Ready and then Net_Ready and then Item.Account_Idx in 1 .. View.Model.Account_Count then
         Mail_Net.Request_Send
           (Account_Idx => Item.Account_Idx,
            Acc         => View.Model.Accounts (Item.Account_Idx),
            To_Addr     => Item.To_Addr (1 .. Item.To_Len),
            Subject     => Item.Subject (1 .. Item.Subj_Len),
            Body_Text   => Item.Body_Text (1 .. Item.Body_Len),
            Accepted    => OK);
         if not OK then
            MM.Set_Status (View.Model, "SMTPS queue busy or password missing");
         end if;
      end if;
   end Flush_Pending_Send;

   procedure Flush_Desktop_Alerts is
      Alert : MM.Pending_Alert;
   begin
      MM.Consume_Pending_Alert (View.Model, Alert);
      if Alert.Ready then
         CuBit.UI.App.Post_Notification
           (Title  => Alert.Title (1 .. Alert.Title_Len),
            Detail => Alert.Detail (1 .. Alert.Detail_Len),
            Level  => CuBit.Desktop_Protocol.Notify_Normal);
      end if;
   end Flush_Desktop_Alerts;

   procedure Flush_Outlets is
      Todo_Buf : String (1 .. 192);
      Todo_Len : Natural := 0;
   begin
      if Events_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint
           (Events_Outlet, Mail_CCL.Events_Outlet_Payload (View.Model) & LF);
      end if;
      MM.Consume_Pending_Todo (View.Model, Todo_Buf, Todo_Len);
      if Todo_Len > 0 and then Todos_Outlet /= CuBit.Streams.NO_STREAM then
         CuBit.Streams.streamPrint (Todos_Outlet, Todo_Buf (1 .. Todo_Len) & LF);
      end if;
   end Flush_Outlets;

   procedure Run_AI_Triage_On_Thread (Idx : MM.Email_Index; Interactive : Boolean) is
      function Trim_N (V : Natural) return String is
         S : constant String := Natural'Image (V);
      begin
         return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
      end Trim_N;
   begin
      if Idx not in 1 .. View.Model.Thread_Count then
         return;
      end if;
      if not Models_Ready then
         if Interactive then
            MM.Set_Status (View.Model, "Built-in phishing guard active (models.svc not granted)");
         end if;
         return;
      end if;
      declare
         T      : MM.Thread_Item renames View.Model.Threads (Idx);
         Subj   : constant String := T.Parsed.Subject (1 .. T.Parsed.Subject_Len);
         From_A : constant String := T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len);
         Body_S : constant String := T.Parsed.Body_Text (1 .. T.Parsed.Body_Len);
         Spam   : CuBit.Models_IPC.Spam_Outcome;
         Urg    : CuBit.Models_IPC.Urgency_Outcome;
         use type CuBit.Models_IPC.Urgency_Level;
      begin
         CuBit.Models_IPC.Classify_Email (Subj, From_A, Body_S, Spam);
         if not Spam.Ok then
            if Interactive then
               MM.Set_Status (View.Model, "AI Triage: " & CuBit.Models_IPC.Img (Spam.Detail));
            end if;
            return;
         end if;

         if Spam.Is_Spam then
            MM.Apply_Local_Classification
              (View.Model, Idx, CM.Cat_Phishing_Risk,
               "AI Spam (" & Trim_N (Spam.Confidence) & "% · "
               & CuBit.Models_IPC.Img (Spam.Provider) & ")");
            if Interactive then
               MM.Set_Status
                 (View.Model,
                  "AI Triage: Spam (" & Trim_N (Spam.Confidence) & "%, "
                  & Trim_N (Spam.Elapsed_Ms) & " ms · "
                  & CuBit.Models_IPC.Img (Spam.Provider) & ")");
            end if;
         else
            --  Also try LLM urgency triage when a local GGUF model is loaded.
            CuBit.Models_IPC.Classify_Urgency (Subj, From_A, Body_S, Urg);
            if Urg.Ok then
               declare
                  Cat : constant CM.Triage_Category :=
                    (case Urg.Level is
                        when CuBit.Models_IPC.Urgency_Urgent => CM.Cat_Action_Required,
                        when CuBit.Models_IPC.Urgency_Low    => CM.Cat_Newsletter,
                        when CuBit.Models_IPC.Urgency_Normal => CM.Cat_Primary);
                  Lbl : constant String :=
                    (case Urg.Level is
                        when CuBit.Models_IPC.Urgency_Urgent => "Urgent",
                        when CuBit.Models_IPC.Urgency_Low    => "Low Priority",
                        when CuBit.Models_IPC.Urgency_Normal => "Normal");
               begin
                  MM.Apply_Local_Classification
                    (View.Model, Idx, Cat,
                     "AI " & Lbl & " (" & Trim_N (Urg.Confidence) & "% · "
                     & CuBit.Models_IPC.Img (Urg.Provider) & ")");
                  if Interactive then
                     MM.Set_Status
                       (View.Model,
                        "AI Triage: Clean / " & Lbl & " (" & Trim_N (Urg.Elapsed_Ms) & " ms)");
                  end if;
               end;
            else
               MM.Apply_Local_Classification
                 (View.Model, Idx, CM.Cat_Primary,
                  "AI Clean (" & Trim_N (Spam.Confidence) & "% · "
                  & CuBit.Models_IPC.Img (Spam.Provider) & ")");
               if Interactive then
                  MM.Set_Status
                    (View.Model,
                     "AI Triage: Clean (" & Trim_N (Spam.Confidence) & "%, "
                     & Trim_N (Spam.Elapsed_Ms) & " ms · "
                     & CuBit.Models_IPC.Img (Spam.Provider) & ")");
               end if;
            end if;
         end if;
      end;
   end Run_AI_Triage_On_Thread;

   procedure Execute_Action (Act : MV.Host_Action) is
   begin
      case Act is
         when MV.Action_None =>
            null;
         when MV.Action_State_Changed =>
            Flush_Desktop_Alerts;
            Flush_Outlets;
         when MV.Action_Save_State =>
            Save_Zone_State;
            Flush_Desktop_Alerts;
            Flush_Outlets;
         when MV.Action_Save_Account =>
            if View.Last_Saved_Slot in 1 .. View.Model.Account_Count then
               declare
                  A        : MM.Account_Info renames View.Model.Accounts (View.Last_Saved_Slot);
                  Enrolled : Boolean := False;
               begin
                  if A.Secret_Len > 0 then
                     Check_Secret_Enrolled (A.Secret_Key (1 .. A.Secret_Len), Enrolled);
                     MM.Set_Password_Enrolled (View.Model, View.Last_Saved_Slot, Enrolled);
                  end if;
               end;
            end if;
            Save_Zone_State;
            Trigger_Sync_All;
            Flush_Outlets;
         when MV.Action_Enroll_Password =>
            --  SEC-029.3: Bind com.cubit-os.secrets.enroll@1 (COMP-001) with
            --  ZERO may_launch in mail.app! secrets.app opens its compositor-
            --  verified Trusted Vault Enrollment Sheet and stores the password
            --  directly into secrets.svc with pinned IMAP/SMTP targets.
            declare
               Idx : constant MM.Account_Count_Type :=
                 (if View.Edit_Account_Idx in 1 .. View.Model.Account_Count
                  then View.Edit_Account_Idx
                  elsif View.Model.Active_Account in 1 .. View.Model.Account_Count
                  then View.Model.Active_Account
                  else MM.No_Account);
               Enroll_EP  : H.Endpoint := H.No_Endpoint;
               Enroll_PID : Unsigned_64 := 0;
               Bind_St    : IA.Activation_Status;
               Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
               Loan_OK    : Boolean := False;
               Msg        : Message := NULL_MESSAGE;
               Tag        : MessageTag;
               DL         : Unsigned_64;
               Enrolled   : Boolean := False;

               type Page_U8 is array (0 .. 4_095) of Unsigned_8;

               procedure Put_Target
                 (Buf   : in out Page_U8; Slot : Natural;
                  Host  : String; Port : MM.Port_Number;
                  Proto : LHP.Login_Protocol)
               is
                  Base : constant Natural := SEP_E.Off_Targets + Slot * SEP_E.Target_Stride;
                  R    : constant Unsigned_32 := Unsigned_32 (TP.Service_Role);
                  P16  : constant Unsigned_16 := Unsigned_16 (Port);
               begin
                  Buf (Base)     := Unsigned_8 (R and 16#FF#);
                  Buf (Base + 1) := Unsigned_8 (Shift_Right (R, 8) and 16#FF#);
                  Buf (Base + 2) := Unsigned_8 (Shift_Right (R, 16) and 16#FF#);
                  Buf (Base + 3) := Unsigned_8 (Shift_Right (R, 24) and 16#FF#);
                  Buf (Base + 4) := Unsigned_8 (P16 and 16#FF#);
                  Buf (Base + 5) := Unsigned_8 (Shift_Right (P16, 8) and 16#FF#);
                  Buf (Base + 6) := Unsigned_8 (Host'Length);
                  Buf (Base + 7) := Unsigned_8 (LHP.Protocol_Bit (Proto));
                  for I in 0 .. Host'Length - 1 loop
                     declare
                        Ch : constant Character := Host (Host'First + I);
                        Lo : constant Unsigned_8 :=
                          (if Ch in 'A' .. 'Z'
                           then Unsigned_8 (Character'Pos (Ch) + 32)
                           else Unsigned_8 (Character'Pos (Ch)));
                     begin
                        Buf (Base + 8 + I) := Lo;
                     end;
                  end loop;
               end Put_Target;
            begin
               if Idx = MM.No_Account then
                  MM.Set_Status (View.Model, "Save your account server settings first, then set password");
               elsif not H.Valid (Procmgr_EP) then
                  MM.Set_Status (View.Model, "Secrets enrollment service unavailable");
               else
                  CuBit.Interface_Client.Bind
                    (Procmgr_EP   => Procmgr_EP,
                     Contract     => SEP_E.Contract_Name,
                     Timeout_Ms   => 5_000,
                     Provider_EP  => Enroll_EP,
                     Provider_PID => Enroll_PID,
                     Status       => Bind_St);
                  if Bind_St /= IA.Status_OK or else not H.Valid (Enroll_EP) then
                     MM.Set_Status (View.Model, "Could not open Trusted Secrets Enrollment Sheet");
                  else
                     CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
                     if Loan_OK then
                        declare
                           A       : MM.Account_Info renames View.Model.Accounts (Idx);
                           Key_S   : constant String := A.Secret_Key (1 .. A.Secret_Len);
                           Purp_S  : constant String := "Mail password for " & A.Address (1 .. A.Addr_Len);
                           Purp_N  : constant Natural := Natural'Min (Purp_S'Length, 64);
                           Buf     : Page_U8 with Import, Address => Loan.Base;
                           T_Count : Natural := 0;
                        begin
                           Buf := [others => 0];
                           for I in 0 .. Key_S'Length - 1 loop
                              Buf (SEP_E.Off_Name + I) :=
                                Unsigned_8 (Character'Pos (Key_S (Key_S'First + I)));
                           end loop;
                           for I in 0 .. Purp_N - 1 loop
                              Buf (SEP_E.Off_Purpose + I) :=
                                Unsigned_8 (Character'Pos (Purp_S (Purp_S'First + I)));
                           end loop;
                           Buf (SEP_E.Off_Purpose_Len) := Unsigned_8 (Purp_N);
                           if A.IMAP_Len in 1 .. 64 then
                              Put_Target (Buf, T_Count, A.IMAP_Host (1 .. A.IMAP_Len), A.IMAP_Port,
                                          LHP.IMAP_Login);
                              T_Count := T_Count + 1;
                           end if;
                           if A.SMTP_Len in 1 .. 64 then
                              Put_Target (Buf, T_Count, A.SMTP_Host (1 .. A.SMTP_Len), A.SMTP_Port,
                                          LHP.SMTP_Auth_Plain);
                              T_Count := T_Count + 1;
                           end if;
                           Msg.tag := (label => SEP_E.Enroll_Request_Operation, length => 4,
                                       protocol => 0, ipc => <>, reserved => 0);
                           Msg.words :=
                             [Unsigned_64 (Key_S'Length), Unsigned_64 (T_Count), SP.Tier_Domain, 0];
                           DL := CuBit.Deadlines.Kernel_Word
                             (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 120_000));
                           Tag := CuBit.Memory_Loans.Call_Lending
                             (Enroll_EP, Msg, Loan, Writable => False, Deadline => DL);
                           CuBit.Memory_Loans.Revoke_Peers (Loan);
                           CuBit.Secure_Zero.Wipe_Span (Loan.Base, 4_096);
                           if Ending_Of (Tag) = Call_Answered and then Tag.label = SEP_E.Reply_Enrolled then
                              Check_Secret_Enrolled (Key_S, Enrolled);
                              MM.Set_Password_Enrolled (View.Model, Idx, Enrolled);
                              MM.Set_Status (View.Model, "Password sealed in Trusted Vault");
                           elsif Ending_Of (Tag) = Call_Answered and then Tag.label = SEP_E.Reply_Cancelled then
                              MM.Set_Status (View.Model, "Password enrollment cancelled");
                           else
                              MM.Set_Status (View.Model, "Trusted Vault enrollment failed or timed out");
                           end if;
                        end;
                        CuBit.Memory_Loans.Close (Loan);
                     end if;
                     declare
                        Ign : constant CuBit.Handles.IPC.Close_Result :=
                          CuBit.Handles.IPC.Close (Enroll_EP);
                        pragma Unreferenced (Ign);
                     begin
                        null;
                     end;
                  end if;
               end if;
            end;
         when MV.Action_Sync =>
            Trigger_Sync_All;
         when MV.Action_Send_Pending =>
            Flush_Pending_Send;
            Save_Zone_State;
            Flush_Outlets;
         when MV.Action_Copy_URL =>
            if View.Model.Copied_URL_Len > 0 then
               declare
                  Res : CB.Outcome;
               begin
                  CB.Copy_Text
                    (CuBit.UI.App.Surface_ID (Win),
                     View.Model.Copied_URL (1 .. View.Model.Copied_URL_Len),
                     CB.Ordinary, Res);
                  if Res = CB.Done then
                     MM.Set_Status (View.Model, "URL copied to Desktop clipboard");
                  end if;
               end;
            end if;
         when MV.Action_Preview_Attachment =>
            if View.Model.Selected_Thread in 1 .. View.Model.Thread_Count
              and then View.Preview_Attach_Idx in 1 .. View.Model.Threads (View.Model.Selected_Thread).Parsed.Attachment_Count
            then
               declare
                  T   : MM.Thread_Item renames View.Model.Threads (View.Model.Selected_Thread);
                  Att : CM.Attachment_Info renames T.Parsed.Attachments (View.Preview_Attach_Idx);
                  Pay : String (1 .. 2048);
                  PL  : Natural := 0;
               begin
                  MM.Extract_Attachment_Payload (T, View.Preview_Attach_Idx, Pay, PL);
                  Run_Attachment_Preview
                    (Payload     => (if PL > 0 then Pay (1 .. PL) else SAMPLE_ATTACHMENT),
                     Title       => Att.Name (1 .. Att.Name_Len),
                     Fault_Probe => False);
               end;
            end if;
         when MV.Action_AI_Triage =>
            if View.Model.Selected_Thread in 1 .. View.Model.Thread_Count then
               Run_AI_Triage_On_Thread (View.Model.Selected_Thread, Interactive => True);
               Save_Zone_State;
               Flush_Outlets;
            end if;
         when MV.Action_Close =>
            null;
      end case;
   end Execute_Action;

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      T0     : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Bounds : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : MV.Host_Action := MV.Action_None;
   begin
      if Last_Sync_Ms > 0 then
         View.Model.Synced_Secs_Ago :=
           Natural (Unsigned_64'Min ((CuBit.Monotonic.Milliseconds - Last_Sync_Ms) / 1000, 9999));
      end if;
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      MV.Render (View, C, UI_St, Controls, Bounds, Bounds, Colors, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= MV.Action_None then
         Pending_Action := Act;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - T0);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Changed : Boolean := False;
      Handled : Boolean := False;
      Act     : MV.Host_Action := MV.Action_None;
      Tip_Dmg : CuBit.UI.Rect := (others => 0);
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         TT.Dismiss (View.Tip, Tip_Dmg);
         if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then Changed := True; end if;
         declare
            Ch : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            --  Real Desktop Clipboard paste (Ctrl+V) & copy (Ctrl+C)
            if Ch.Modifiers (CuBit.Keys.Ctrl) and then not Ch.Modifiers (CuBit.Keys.Alt)
              and then Ch.Pressed = CuBit.Keys.V and then View.Focus /= MV.Focus_None
            then
               declare
                  Buf  : String (1 .. 512);
                  Last : Natural := 0;
                  Kind : CB.Sensitivity := CB.Ordinary;
                  Res  : CB.Outcome := CB.Empty;
                  Tgt  : constant CB.Sensitivity := CB.Ordinary;
               begin
                  CB.Paste_Text (CuBit.UI.App.Surface_ID (Win_Arg), Tgt, Buf, Last, Kind, Res);
                  pragma Unreferenced (Kind);
                  if Res = CB.Done and then Last > 0 then
                     MV.Paste_Text (View, Buf (1 .. Last), Handled);
                     Buf := [others => ' '];
                     if Handled then Changed := True; end if;
                  end if;
               end;
            elsif Ch.Modifiers (CuBit.Keys.Ctrl) and then not Ch.Modifiers (CuBit.Keys.Alt)
              and then Ch.Pressed = CuBit.Keys.C and then View.Focus = MV.Focus_None
            then
               MM.Copy_Selected_Link (View.Model);
               if View.Model.Copied_URL_Len > 0 then
                  declare
                     Res : CB.Outcome;
                  begin
                     CB.Copy_Text
                       (CuBit.UI.App.Surface_ID (Win_Arg),
                        View.Model.Copied_URL (1 .. View.Model.Copied_URL_Len),
                        CB.Ordinary, Res);
                     if Res = CB.Done then
                        MM.Set_Status (View.Model, "URL copied to Desktop clipboard");
                     end if;
                  end;
                  Changed := True;
               end if;
            elsif Ch.Modifiers (CuBit.Keys.Shift) and then Ch.Pressed = CuBit.Keys.F9 then
               Run_Attachment_Preview (SAMPLE_ATTACHMENT, "Fault Probe", Fault_Probe => True);
               Handled := True;
               Changed := True;
            else
               MV.Handle_Key (View, Ch.Pressed, Ch.Modifiers, Handled, Act);
               if Handled then
                  Changed := True;
               end if;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            MV.Handle_Text (View, Character'Val (Natural (Event.payload0)), Handled);
            if Handled then
               Changed := True;
            end if;
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         TT.Dismiss (View.Tip, Tip_Dmg);
         if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then Changed := True; end if;
         MV.Handle_Wheel
           (View,
            CuBit.UI.Input.Pointer_X (Event),
            CuBit.UI.Input.Pointer_Y (Event),
            CuBit.UI.Input.Pointer_Wheel_Delta (Event),
            Handled);
         if Handled then
            Changed := True;
         end if;
      elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                        | CuBit.UI.App.INPUT_POINTER_DOWN
                        | CuBit.UI.App.INPUT_POINTER_UP
      then
         declare
            X   : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y   : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Hit : constant CuBit.UI.Controls.Control_ID :=
              CuBit.UI.Controls.Hit (Controls, X, Y);
            PA  : constant CuBit.UI.Controls.Pointer_Action :=
              (case Event.kind is
                  when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                  when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                  when others                          => CuBit.UI.Controls.Pointer_Move);
         begin
            if Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               TT.Pointer_At (View.Tip, View.Tips, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            else
               TT.Dismiss (View.Tip, Tip_Dmg);
            end if;
            if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then
               Changed := True;
            end if;
            MV.Handle_Pointer (View, Controls, Hit, PA, X, Y, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      end if;

      if Act = MV.Action_Close then
         Running := False;
         return;
      elsif Act /= MV.Action_None then
         Execute_Action (Act);
         Changed := True;
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   procedure On_Activity
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Any_Update : Boolean := False;
      Need_Save  : Boolean := False;
   begin
      --  1. Drain fetched IMAPS messages into Mail_Model
      loop
         declare
            Acc_Idx : MM.Account_Index := 1;
            UID_V   : MM.IMAP_UID := 1;
            Unread  : Boolean := True;
            Raw_Buf : String (1 .. MM.Max_Raw_Len);
            Raw_Len : Natural := 0;
            Avail   : Boolean := False;
            Added   : Boolean := False;
         begin
            Mail_Net.Drain_Synced_Message (Acc_Idx, UID_V, Unread, Raw_Buf, Raw_Len, Avail);
            exit when not Avail;
            if Raw_Len > 0 then
               MM.Ingest_Synced_Message
                 (View.Model, Acc_Idx, MM.Box_Inbox, UID_V, Unread,
                  Raw_Buf (1 .. Raw_Len), Added);
               Any_Update := True;
               if Added then
                  Need_Save := True;
                  if Models_Ready and then View.Model.Thread_Count > 0 then
                     Run_AI_Triage_On_Thread (View.Model.Thread_Count, Interactive => False);
                  end if;
               end if;
            end if;
         end;
      end loop;

      --  2. Drain completed async Mail_Net jobs
      loop
         declare
            Res   : Mail_Net.Net_Result;
            Avail : Boolean := False;
         begin
            Mail_Net.Poll_Result (Res, Avail);
            exit when not Avail;
            Any_Update := True;
            if Res.Account_Idx in 1 .. View.Model.Account_Count then
               declare
                  A : MM.Account_Info renames View.Model.Accounts (Res.Account_Idx);
               begin
                  A.Syncing := False;
                  if Res.OK then
                     A.Connected := True;
                     A.Err_Len := 0;
                     Last_Sync_Ms := CuBit.Monotonic.Milliseconds;
                     View.Model.Synced_Secs_Ago := 0;
                     Need_Save := True;
                  else
                     declare
                        N : constant Natural := Natural'Min (A.Last_Error'Length, Res.Summary_Len);
                     begin
                        A.Last_Error := [others => ' '];
                        if N > 0 then
                           A.Last_Error (1 .. N) := Res.Summary (1 .. N);
                        end if;
                        A.Err_Len := N;
                     end;
                  end if;
               end;
            end if;
            MM.Set_Status (View.Model, Res.Summary (1 .. Res.Summary_Len));
         end;
      end loop;

      View.Model.Sync_In_Flight := Mail_Net.Is_Busy;

      if Need_Save then
         Save_Zone_State;
      end if;
      if Any_Update then
         Flush_Desktop_Alerts;
         Flush_Outlets;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Activity;

   function Next_Deadline return Unsigned_64 is
      Tip_DL : constant Unsigned_64 := TT.Next_Deadline (View.Tip);
   begin
      if Pending_Action /= MV.Action_None then
         return 1;
      elsif Tip_DL > 0 then
         return Tip_DL;
      else
         return 0;  --  0% idle CPU when waiting for user input or Mail_Net completion!
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Tip_Dmg : CuBit.UI.Rect := (others => 0);
   begin
      TT.Tick (View.Tip, View.Tips, CuBit.Monotonic.Milliseconds, Tip_Dmg);
      if Tip_Dmg.w > 0 and then Tip_Dmg.h > 0 then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Pending_Action = MV.Action_Close then
         Pending_Action := MV.Action_None;
         Running := False;
         return;
      elsif Pending_Action /= MV.Action_None then
         declare
            P : constant MV.Host_Action := Pending_Action;
         begin
            Pending_Action := MV.Action_None;
            Execute_Action (P);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      On_Activity   => On_Activity,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   HIPC.Accept_Handles (2);
   if Startup.Procmgr.Present then
      Procmgr_EP := CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr.Value);
   end if;
   if Startup.Filesystem.Present then
      FS_EP := Startup.Filesystem.Value;
   end if;
   if Startup.Secrets.Present then
      Secrets_EP := Startup.Secrets.Value;
   end if;
   if Startup.Tls.Present then
      TLS_EP := Startup.Tls.Value;
   end if;
   if Startup.Models.Present then
      Models_EP := Startup.Models.Value;
      CuBit.Models_IPC.Initialize (Models_EP, Models_Ready);
   end if;

   debugPrint ("mail-app: starting CuBit Mail (zero-exec sandbox, IMAPS/SMTPS over SPARKTLS)" & LF);
   CuBit.Logging.Announce ("mail-app: started", Announced, Startup.Logstore);

   MV.Initialize (View, Seed_Demo => False);
   Load_Zone_State;

   if H.Valid (TLS_EP) then
      Mail_Net.Start (TLS_EP, Procmgr_EP, Net_Ready);
   end if;

   Events_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.mail.events");
   Todos_Outlet  := CuBit.Streams.Open_Outlet ("com.cubit-os.notes.todos");
   Flush_Outlets;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      Title => "CuBit Mail",
      protected_frames => True,
      minimum_width => MIN_WIDTH,
      minimum_height => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      debugPrint ("mail-app: failed to open window" & LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   --  If accounts with vault-enrolled credentials loaded, sync on startup!
   if View.Model.Account_Count > 0 and then Net_Ready then
      for I in 1 .. View.Model.Account_Count loop
         if View.Model.Accounts (I).Password_Enrolled then
            Trigger_Sync_All;
            exit;
         end if;
      end loop;
   end if;

   Run_UI (Win);

   Save_Zone_State;
   Mail_Net.Stop;
   CuBit.Models_IPC.Close;
   Close_Docs_Worker_EP;
   CuBit.Memory_Loans.Close (Docs_Loan);
   if CuBit.Memory_Loans.Ready (Secrets_Loan) then
      Wipe_Secrets_Loan;
      CuBit.Memory_Loans.Close (Secrets_Loan);
   end if;
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
