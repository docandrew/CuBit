------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Mail_Model for CuBit Mail & Contacts (mail.app).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Mail_Model is
   use type CuBit.Mail.Security_Verdict;
   use type CuBit.Mail.Triage_Category;
   use type CuBit.Mail.Octet_Array;

   CRLF : constant String := ASCII.CR & ASCII.LF;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Haystack'Length < Needle'Length then
         return False;
      end if;
      for Pos in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (Pos + K)) /= To_Lower (Needle (Needle'First + K)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Set_Bounded (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Set_Bounded;

   procedure Set_Status (M : in out App_State; Text : String) is
   begin
      Set_Bounded (M.Status_Note, M.Status_Len, Text);
   end Set_Status;

   procedure Add_Account
     (M : in out App_State; Address, Proto : String)
   is
   begin
      if M.Account_Count = Max_Accounts then
         return;
      end if;
      M.Account_Count := M.Account_Count + 1;
      Set_Bounded (M.Accounts (M.Account_Count).Address,
                   M.Accounts (M.Account_Count).Addr_Len, Address);
      Set_Bounded (M.Accounts (M.Account_Count).Protocol,
                   M.Accounts (M.Account_Count).Proto_Len, Proto);
      M.Accounts (M.Account_Count).Connected := True;
   end Add_Account;

   procedure Add_VCard_Contact (M : in out App_State; VCard : String) is
      C  : CuBit.Mail.Contact_Record;
      OK : Boolean := False;
   begin
      if M.Contact_Count = Max_Contacts then
         return;
      end if;
      CuBit.Mail.Parse_VCard (VCard, C, OK);
      if OK then
         M.Contact_Count := M.Contact_Count + 1;
         M.Contacts (M.Contact_Count) := C;
      end if;
   end Add_VCard_Contact;

   procedure Seed_Thread
     (M           : in out App_State;
      Raw_RFC5322 : String;
      Box         : Mailbox_Kind;
      Unread      : Boolean;
      VIP         : Boolean;
      Account     : Positive := 1)
   is
   begin
      if M.Thread_Count = Max_Messages then
         return;
      end if;
      M.Thread_Count := M.Thread_Count + 1;
      declare
         T : Thread_Item renames M.Threads (M.Thread_Count);
      begin
         T := (others => <>);
         T.ID := M.Thread_Count;
         T.Mailbox := Box;
         T.Account_Idx := Account;
         T.Unread := Unread;
         T.Starred_VIP := VIP;
         Set_Bounded (T.Raw_Source, T.Raw_Len, Raw_RFC5322);
         CuBit.Mail.Parse_RFC5322 (Raw_RFC5322, T.Parsed);
         if VIP and then T.Parsed.Verdict /= CuBit.Mail.Verdict_Phishing then
            T.Parsed.Category := CuBit.Mail.Cat_VIP;
         end if;
      end;
   end Seed_Thread;

   procedure Verify_AES_GCM_Vault (Sealed : out Boolean) is
      Key   : constant CuBit.Mail.Vault_Key :=
        [16#41#, 16#6C#, 16#6C#, 16#6F#, 16#79#, 16#2D#, 16#4D#, 16#61#,
         16#69#, 16#6C#, 16#2D#, 16#4B#, 16#65#, 16#79#, 16#2D#, 16#31#,
         16#90#, 16#A2#, 16#B4#, 16#C6#, 16#D8#, 16#E0#, 16#F2#, 16#13#,
         16#24#, 16#35#, 16#46#, 16#57#, 16#68#, 16#79#, 16#8A#, 16#9B#];
      Nonce : constant CuBit.Mail.Vault_Nonce :=
        [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12];
      Plain : constant CuBit.Mail.Octet_Array (1 .. 16) :=
        [67, 117, 66, 105, 116, 45, 77, 97, 105, 108, 45, 86, 97, 117, 108, 116];
      Cipher : CuBit.Mail.Octet_Array (1 .. 16);
      Opened : CuBit.Mail.Octet_Array (1 .. 16);
      Tag    : CuBit.Mail.Vault_Tag;
      OK1, OK2 : Boolean := False;
   begin
      CuBit.Mail.Seal_Cache (Key, Nonce, "cubit-mail-vault-v1", Plain, Cipher, Tag, OK1);
      if OK1 then
         CuBit.Mail.Open_Cache (Key, Nonce, "cubit-mail-vault-v1", Cipher, Tag, Opened, OK2);
      end if;
      Sealed := OK1 and then OK2 and then Opened = Plain;
   end Verify_AES_GCM_Vault;

   procedure Initialize (M : out App_State; Seed_Demo : Boolean := False) is
      LF : constant Character := ASCII.LF;

      Msg_Maya : constant String :=
        "From: Maya Chen <maya@cubit-os.com>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Subject: Q4 Architecture Review & Invite" & CRLF &
        "Date: 2:14 PM" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass; dmarc=pass" & CRLF &
        "Content-Type: multipart/mixed; boundary=""mix1""" & CRLF &
        CRLF &
        "--mix1" & CRLF &
        "Content-Type: text/html; charset=utf-8" & CRLF &
        CRLF &
        "<p>Hi Doc,</p>" &
        "<p>Here is the agenda for the Q4 architecture review this Thursday. We'll walk through " &
        "the IPC sandbox boundaries, memory isolation overhead, and the new ML-KEM post-quantum " &
        "handshake benchmarks.</p>" &
        "<p>Draft spec: <a href=""https://docs.cubit-os.com/q4-review"">Q4 Review Notes</a>. " &
        "Let me know if the 10:00 AM slot works for your team.</p>" &
        "<img src=""https://track.example.net/open.gif"" width=""1"" height=""1"">" &
        "<img src=""https://analytics.example.net/pixel.png"">" & CRLF &
        "--mix1" & CRLF &
        "Content-Type: application/pdf; name=""arch-v3.pdf""" & CRLF &
        CRLF &
        "%PDF-1.7-placeholder-payload-for-size-preview..." & CRLF &
        "--mix1" & CRLF &
        "Content-Type: text/calendar; method=REQUEST; name=""review.ics""" & CRLF &
        CRLF &
        "BEGIN:VCALENDAR" & LF &
        "BEGIN:VEVENT" & LF &
        "SUMMARY:Q4 Architecture Review" & LF &
        "DTSTART:20261218T100000Z" & LF &
        "LOCATION:Bridge Room / CuBit Meet" & LF &
        "ORGANIZER:maya@cubit-os.com" & LF &
        "END:VEVENT" & LF &
        "END:VCALENDAR" & CRLF &
        "--mix1--" & CRLF;

      Msg_Phish : constant String :=
        "From: Security Alert <alert@paypa1-verify.net>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Reply-To: harvest@evil-drop.biz" & CRLF &
        "Subject: Urgent: Verify your account now" & CRLF &
        "Date: 1:48 PM" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=fail; dkim=fail; dmarc=fail" & CRLF &
        "Content-Type: text/html; charset=utf-8" & CRLF &
        CRLF &
        "<script>window.location='https://evil.invalid/steal'</script>" &
        "<p>Dear Customer,</p>" &
        "<p>Unusual activity was detected on your billing profile. Confirm your password immediately " &
        "using <a href=""https://paypa1-verify.net/login"">https://paypal.com/account</a> " &
        "or mirror <a href=""https://xn--pypal-4ve.com/verify"">Secure Portal</a>.</p>" &
        "<img src=""https://paypa1-verify.net/t.gif"">" & CRLF;

      Msg_Alex : constant String :=
        "From: Alex Rivera <alex@cubit-os.com>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Subject: SPARKTLS ML-KEM-1024 Benchmarks" & CRLF &
        "Date: 11:30 AM" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass; dmarc=pass" & CRLF &
        "Content-Type: multipart/signed; protocol=""application/pkcs7-signature""; boundary=""sig1""" & CRLF &
        CRLF &
        "--sig1" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF &
        "Quick update from the crypto bench:" & LF &
        "ML-KEM-1024 + P-384 hybrid handshake completed in 1.4 ms on bare metal with zero heap allocations. " &
        "Full report at https://bench.cubit-os.com/sparktls-mlkem" & CRLF &
        "--sig1--" & CRLF;

      Msg_Build : constant String :=
        "From: Build Bot <ci@cubit-os.com>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Subject: Nightly ISO build #412 passed" & CRLF &
        "Date: Yesterday" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF &
        "CuBit nightly build #412 succeeded (0 warnings, all SPARK proofs verified, 38 signed apps staged)." & LF &
        "Artifacts: https://ci.cubit-os.com/builds/412" & CRLF;

      Msg_Sarah : constant String :=
        "From: Sarah Jenkins <sarah@home.example>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Subject: Holiday cabin grocery list" & CRLF &
        "Date: Dec 15" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF &
        "Hey! Can you grab coffee beans, sourdough, firewood, and cider before we head up Friday afternoon?" & CRLF;

      Msg_Fastmail : constant String :=
        "From: Fastmail Status <status@fastmail.com>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Subject: Scheduled maintenance complete" & CRLF &
        "Date: Dec 14" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass; dmarc=pass" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF &
        "All JMAP and IMAP clusters in US-East completed TLS 1.3 key rotation with zero downtime." & CRLF;

      Msg_Quarantine : constant String :=
        "From: Prize Desk <winner@xn--g00gle-9za.net>" & CRLF &
        "To: doc@cubit-os.com" & CRLF &
        "Subject: Claim your $5000 gift card immediately" & CRLF &
        "Date: Dec 13" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=fail; dmarc=fail" & CRLF &
        "Content-Type: text/html; charset=utf-8" & CRLF &
        CRLF &
        "<p>Click <a href=""https://xn--g00gle-9za.net/claim"">https://google.com/rewards</a> now!</p>" & CRLF;

      Msg_Draft : constant String :=
        "From: Doc <doc@cubit-os.com>" & CRLF &
        "To: maya@cubit-os.com" & CRLF &
        "Subject: Re: Q4 Architecture Review & Invite" & CRLF &
        "Date: Draft" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF &
        "10:00 AM works great — let's also review the local LLM mail triage proposal." & CRLF;
   begin
      M := (others => <>);
      Verify_AES_GCM_Vault (M.Vault_Sealed);
      M.Alerts_Enabled := True;

      if not Seed_Demo then
         M.Synced_Secs_Ago := 0;
         Set_Status (M, "Links protected | Trackers blocked | Add an account to receive mail");
         Rebuild_Visible (M);
         return;
      end if;

      Add_Account (M, "doc@cubit-os.com", "JMAP");
      Add_Account (M, "work@acme.io", "IMAP");

      --  Seed RFC 6350 vCard 4.0 contacts directory.
      Add_VCard_Contact (M,
        "BEGIN:VCARD" & LF & "VERSION:4.0" & LF &
        "FN:Maya Chen" & LF & "EMAIL:maya@cubit-os.com" & LF &
        "ORG:CuBit Systems" & LF & "NOTE:Kernel & IPC Architect" & LF &
        "CATEGORIES:VIP" & LF & "END:VCARD" & LF);
      Add_VCard_Contact (M,
        "BEGIN:VCARD" & LF & "VERSION:4.0" & LF &
        "FN:Alex Rivera" & LF & "EMAIL:alex@cubit-os.com" & LF &
        "ORG:CuBit Cryptography" & LF & "NOTE:SPARKTLS & PQC Maintainer" & LF &
        "CATEGORIES:VIP" & LF & "END:VCARD" & LF);
      Add_VCard_Contact (M,
        "BEGIN:VCARD" & LF & "VERSION:4.0" & LF &
        "FN:Sarah Jenkins" & LF & "EMAIL:sarah@home.example" & LF &
        "ORG:Family" & LF & "NOTE:Holiday cabin & calendar sharing" & LF &
        "CATEGORIES:VIP" & LF & "END:VCARD" & LF);
      Add_VCard_Contact (M,
        "BEGIN:VCARD" & LF & "VERSION:4.0" & LF &
        "FN:Build Bot" & LF & "EMAIL:ci@cubit-os.com" & LF &
        "ORG:CuBit CI" & LF & "NOTE:Nightly signed ISO & SPARK proofs" & LF &
        "END:VCARD" & LF);
      Add_VCard_Contact (M,
        "BEGIN:VCARD" & LF & "VERSION:4.0" & LF &
        "FN:Fastmail Status" & LF & "EMAIL:status@fastmail.com" & LF &
        "ORG:Fastmail" & LF & "NOTE:JMAP / IMAP service alerts" & LF &
        "END:VCARD" & LF);
      if M.Contact_Count > 0 then
         M.Selected_Contact := 1;
      end if;

      --  Seed real RFC 5322 + MIME threads.
      Seed_Thread (M, Msg_Maya,       Box_Inbox,      Unread => True,  VIP => False, Account => 1);
      Seed_Thread (M, Msg_Phish,      Box_Inbox,      Unread => True,  VIP => False, Account => 2);
      Seed_Thread (M, Msg_Alex,       Box_Inbox,      Unread => True,  VIP => True,  Account => 1);
      Seed_Thread (M, Msg_Build,      Box_Inbox,      Unread => False, VIP => False, Account => 1);
      Seed_Thread (M, Msg_Sarah,      Box_Inbox,      Unread => True,  VIP => False, Account => 1);
      Seed_Thread (M, Msg_Fastmail,   Box_Inbox,      Unread => False, VIP => False, Account => 2);
      Seed_Thread (M, Msg_Quarantine, Box_Quarantine, Unread => True,  VIP => False, Account => 2);
      Seed_Thread (M, Msg_Draft,      Box_Drafts,     Unread => False, VIP => False, Account => 1);

      --  Give realistic attachment byte size on Maya's PDF for display clarity.
      if M.Thread_Count >= 1 and then M.Threads (1).Parsed.Attachment_Count >= 1 then
         M.Threads (1).Parsed.Attachments (1).Size_Bytes := 421_888;
      end if;

      Verify_AES_GCM_Vault (M.Vault_Sealed);
      M.Alerts_Enabled := True;
      Rebuild_Visible (M);
      if M.Visible_Count > 0 then
         M.Selected_Thread := M.Visible_IDs (1);
         if M.Threads (M.Selected_Thread).Parsed.Link_Count > 0 then
            M.Selected_Link := 1;
         end if;
      end if;
      Set_Status (M, "Links protected | Trackers blocked | Encrypted");
   end Initialize;

   function Matches_Mailbox (T : Thread_Item; Box : Mailbox_Kind) return Boolean is
   begin
      case Box is
         when Box_VIP =>
            return T.Starred_VIP and then T.Mailbox = Box_Inbox;
         when Box_Quarantine =>
            return T.Mailbox = Box_Quarantine
              or else T.Parsed.Verdict = CuBit.Mail.Verdict_Phishing;
         when others =>
            return T.Mailbox = Box;
      end case;
   end Matches_Mailbox;

   function Matches_Search (T : Thread_Item; Query : String) return Boolean is
   begin
      if Query'Length = 0 then
         return True;
      end if;
      if Contains_CI (Query, "unread") and then Query'Length <= 10 then
         return T.Unread;
      elsif Contains_CI (Query, "attachment") and then Query'Length <= 16 then
         return T.Parsed.Attachment_Count > 0;
      elsif Contains_CI (Query, "phish") and then Query'Length <= 10 then
         return T.Parsed.Verdict = CuBit.Mail.Verdict_Phishing;
      elsif Query'Length > 5 and then Contains_CI (Query (Query'First .. Query'First + 4), "from:") then
         declare
            Needle : constant String := Query (Query'First + 5 .. Query'Last);
         begin
            return Contains_CI (T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len), Needle)
              or else Contains_CI (T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len), Needle);
         end;
      else
         return Contains_CI (T.Parsed.Subject (1 .. T.Parsed.Subject_Len), Query)
           or else Contains_CI (T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len), Query)
           or else Contains_CI (T.Parsed.From_Addr (1 .. T.Parsed.From_Addr_Len), Query)
           or else Contains_CI (T.Parsed.Body_Text (1 .. T.Parsed.Body_Len), Query);
      end if;
   end Matches_Search;

   procedure Rebuild_Visible (M : in out App_State) is
      Q : constant String := M.Search_Text (1 .. M.Search_Len);
      Found_Sel : Boolean := False;
   begin
      M.Visible_Count := 0;
      for I in 1 .. M.Thread_Count loop
         if Matches_Mailbox (M.Threads (I), M.Active_Mailbox)
           and then Matches_Search (M.Threads (I), Q)
         then
            M.Visible_Count := M.Visible_Count + 1;
            M.Visible_IDs (M.Visible_Count) := I;
            if I = M.Selected_Thread then
               Found_Sel := True;
            end if;
         end if;
      end loop;
      if not Found_Sel then
         if M.Visible_Count > 0 then
            M.Selected_Thread := M.Visible_IDs (1);
         else
            M.Selected_Thread := 0;
         end if;
      end if;
      if M.Selected_Thread in 1 .. M.Thread_Count
        and then M.Threads (M.Selected_Thread).Parsed.Link_Count > 0
      then
         M.Selected_Link := 1;
      else
         M.Selected_Link := 0;
      end if;
   end Rebuild_Visible;

   function Mailbox_Label (Box : Mailbox_Kind) return String is
     (case Box is
         when Box_Inbox      => "Inbox",
         when Box_VIP        => "VIP",
         when Box_Sent       => "Sent",
         when Box_Drafts     => "Drafts",
         when Box_Archive    => "Archive",
         when Box_Quarantine => "Quarantine");

   function Mailbox_Count (M : App_State; Box : Mailbox_Kind) return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. M.Thread_Count loop
         if Matches_Mailbox (M.Threads (I), Box) then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Mailbox_Count;

   function Unread_Count (M : App_State; Box : Mailbox_Kind) return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. M.Thread_Count loop
         if Matches_Mailbox (M.Threads (I), Box) and then M.Threads (I).Unread then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Unread_Count;

   function Total_Unread (M : App_State) return Natural is
     (Unread_Count (M, Box_Inbox));

   procedure Select_Mailbox (M : in out App_State; Box : Mailbox_Kind) is
   begin
      M.Active_Mailbox := Box;
      M.Active_Mode := Mode_Mail;
      M.Show_Source := False;
      Rebuild_Visible (M);
   end Select_Mailbox;

   procedure Select_Thread (M : in out App_State; Idx : Positive) is
   begin
      if Idx <= M.Thread_Count then
         M.Selected_Thread := Idx;
         M.Threads (Idx).Unread := False;
         M.Show_Source := False;
         if M.Threads (Idx).Parsed.Link_Count > 0 then
            M.Selected_Link := 1;
         else
            M.Selected_Link := 0;
         end if;
      end if;
   end Select_Thread;

   procedure Step_Thread (M : in out App_State; Delta_Rows : Integer) is
      Pos : Natural := 0;
   begin
      if M.Visible_Count = 0 then
         return;
      end if;
      for I in 1 .. M.Visible_Count loop
         if M.Visible_IDs (I) = M.Selected_Thread then
            Pos := I;
            exit;
         end if;
      end loop;
      if Pos = 0 then
         Select_Thread (M, M.Visible_IDs (1));
         return;
      end if;
      declare
         Next : constant Integer :=
           Integer'Max (1, Integer'Min (M.Visible_Count, Integer (Pos) + Delta_Rows));
      begin
         Select_Thread (M, M.Visible_IDs (Next));
      end;
   end Step_Thread;

   procedure Set_Search (M : in out App_State; Query : String) is
   begin
      Set_Bounded (M.Search_Text, M.Search_Len, Query);
      Rebuild_Visible (M);
   end Set_Search;

   procedure Archive_Selected (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count then
         M.Threads (M.Selected_Thread).Mailbox := Box_Archive;
         M.Threads (M.Selected_Thread).Unread := False;
         Set_Status (M, "Archived thread");
         Rebuild_Visible (M);
      end if;
   end Archive_Selected;

   procedure Delete_Selected (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count then
         M.Threads (M.Selected_Thread).Mailbox := Box_Quarantine;
         M.Threads (M.Selected_Thread).Unread := False;
         Set_Status (M, "Moved thread to Quarantine");
         Rebuild_Visible (M);
      end if;
   end Delete_Selected;

   procedure Quarantine_Selected (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count then
         M.Threads (M.Selected_Thread).Mailbox := Box_Quarantine;
         M.Threads (M.Selected_Thread).Parsed.Verdict := CuBit.Mail.Verdict_Phishing;
         Set_Status (M, "Quarantined suspected phishing message");
         Rebuild_Visible (M);
      end if;
   end Quarantine_Selected;

   procedure Toggle_Source (M : in out App_State) is
   begin
      M.Show_Source := not M.Show_Source;
   end Toggle_Source;

   procedure Toggle_Alerts (M : in out App_State) is
   begin
      Set_Alerts (M, not M.Alerts_Enabled);
   end Toggle_Alerts;

   procedure Set_Alerts (M : in out App_State; Enabled : Boolean) is
   begin
      M.Alerts_Enabled := Enabled;
      Set_Status (M, (if Enabled then "Desktop mail alerts enabled (Phishing always suppressed)"
                      else "Desktop mail alerts muted"));
   end Set_Alerts;

   procedure Copy_Selected_Link (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count
        and then M.Selected_Link in 1 .. M.Threads (M.Selected_Thread).Parsed.Link_Count
      then
         declare
            L : CuBit.Mail.Inspected_Link renames
              M.Threads (M.Selected_Thread).Parsed.Links (M.Selected_Link);
         begin
            Set_Bounded (M.Copied_URL, M.Copied_URL_Len, L.Target (1 .. L.Target_Len));
            Set_Status (M, "URL copied to clipboard (zero-exec: mail.app cannot launch browsers)");
         end;
      end if;
   end Copy_Selected_Link;

   procedure Push_Selected_To_Notes (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count then
         declare
            T : Thread_Item renames M.Threads (M.Selected_Thread);
            Item : constant String :=
              "- [ ] Mail: " & T.Parsed.Subject (1 .. T.Parsed.Subject_Len) &
              " (" & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & ")";
         begin
            T.Todo_Pushed := True;
            Set_Bounded (M.Pending_Todo, M.Pending_Todo_Len, Item);
            Set_Status (M, "Pushed To-Do to notes.app via com.cubit-os.notes.todos");
         end;
      end if;
   end Push_Selected_To_Notes;

   procedure Accept_Selected_Invite (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count
        and then M.Threads (M.Selected_Thread).Parsed.Invite.Present
      then
         M.Threads (M.Selected_Thread).Invite_Added := True;
         Set_Status (M, "Accepted .ics invite -> synced to calendar.app");
      end if;
   end Accept_Selected_Invite;

   procedure Send_Quick_Reply (M : in out App_State; Text : String; Sent : out Boolean) is
   begin
      Sent := False;
      if Text'Length = 0 or else M.Selected_Thread not in 1 .. M.Thread_Count then
         return;
      end if;
      declare
         Orig : Thread_Item renames M.Threads (M.Selected_Thread);
         To_A : constant String := Orig.Parsed.From_Addr (1 .. Orig.Parsed.From_Addr_Len);
         Subj : constant String := "Re: " & Orig.Parsed.Subject (1 .. Orig.Parsed.Subject_Len);
      begin
         Send_Composed (M, To_A, Subj, Text, Sent);
         if Sent then
            M.Reply_Len := 0;
         end if;
      end;
   end Send_Quick_Reply;

   procedure Send_Composed
     (M       : in out App_State;
      To_Addr : String;
      Subject : String;
      Body_T  : String;
      Sent    : out Boolean)
   is
      Raw : constant String :=
        "From: Doc <doc@cubit-os.com>" & CRLF &
        "To: " & To_Addr & CRLF &
        "Subject: " & Subject & CRLF &
        "Date: Just now" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF & Body_T & CRLF;
   begin
      Sent := False;
      if To_Addr'Length = 0 or else Body_T'Length = 0 then
         Set_Status (M, "Enter a recipient and message body before sending");
         return;
      elsif M.Thread_Count = Max_Messages then
         Set_Status (M, "Mailbox capacity reached");
         return;
      end if;
      Seed_Thread (M, Raw, Box_Sent, Unread => False, VIP => False, Account => 1);
      Rebuild_Visible (M);
      M.Synced_Secs_Ago := 0;
      Set_Status (M, "Sent encrypted via SPARKTLS to " & To_Addr);
      Sent := True;
   end Send_Composed;

   procedure Ingest_Incoming
     (M           : in out App_State;
      Raw_RFC5322 : String;
      Account     : Positive := 1;
      Added_Idx   : out Natural)
   is
   begin
      Added_Idx := 0;
      if M.Thread_Count = Max_Messages then
         return;
      end if;
      Seed_Thread (M, Raw_RFC5322, Box_Inbox, Unread => True, VIP => False, Account => Account);
      Added_Idx := M.Thread_Count;
      declare
         T : Thread_Item renames M.Threads (Added_Idx);
      begin
         if T.Parsed.Verdict = CuBit.Mail.Verdict_Phishing then
            T.Mailbox := Box_Quarantine;
            Set_Status (M, "Quarantined incoming phishing mail (alert suppressed)");
         elsif M.Alerts_Enabled then
            M.Alert_Queue.Ready := True;
            Set_Bounded (M.Alert_Queue.Title, M.Alert_Queue.Title_Len,
                         "Mail: " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len));
            Set_Bounded (M.Alert_Queue.Detail, M.Alert_Queue.Detail_Len,
                         T.Parsed.Subject (1 .. T.Parsed.Subject_Len));
            Set_Status (M, "New mail from " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len));
         end if;
      end;
      Rebuild_Visible (M);
   end Ingest_Incoming;

   procedure Apply_Local_Classification
     (M          : in out App_State;
      Thread_Idx : Positive;
      Category   : CuBit.Mail.Triage_Category;
      Note       : String)
   is
   begin
      if Thread_Idx <= M.Thread_Count then
         M.Threads (Thread_Idx).Parsed.Category := Category;
         Set_Bounded (M.Threads (Thread_Idx).Parsed.LLM_Note,
                      M.Threads (Thread_Idx).Parsed.LLM_Note_Len, Note);
         if Category = CuBit.Mail.Cat_VIP then
            M.Threads (Thread_Idx).Starred_VIP := True;
         elsif Category = CuBit.Mail.Cat_Phishing_Risk then
            M.Threads (Thread_Idx).Mailbox := Box_Quarantine;
            M.Threads (Thread_Idx).Parsed.Verdict := CuBit.Mail.Verdict_Phishing;
         end if;
         Set_Status (M, "Local triage applied: " & CuBit.Mail.Category_Label (Category));
      end if;
   end Apply_Local_Classification;

   procedure Consume_Pending_Alert (M : in out App_State; Alert : out Pending_Alert) is
   begin
      Alert := M.Alert_Queue;
      M.Alert_Queue.Ready := False;
   end Consume_Pending_Alert;

   procedure Consume_Pending_Todo (M : in out App_State; Text : out String; Len : out Natural) is
   begin
      Set_Bounded (Text, Len, M.Pending_Todo (1 .. M.Pending_Todo_Len));
      M.Pending_Todo_Len := 0;
   end Consume_Pending_Todo;

end Mail_Model;
