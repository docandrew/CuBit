------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Mail_Model for CuBit Mail & Contacts (mail.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;

package body Mail_Model is
   use type CuBit.Mail.Security_Verdict;
   use type CuBit.Mail.Triage_Category;
   use type CuBit.Mail.Octet_Array;

   CRLF : constant String := ASCII.CR & ASCII.LF;
   LF   : constant Character := ASCII.LF;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Trim (S : String) return String is
      A : Natural := S'First;
      B : Natural := S'Last;
   begin
      while A <= B and then S (A) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         A := A + 1;
      end loop;
      while B >= A and then S (B) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         B := B - 1;
      end loop;
      return (if A <= B then S (A .. B) else "");
   end Trim;

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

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

   procedure Append_Str (Dst : in out String; Len : in out Natural; Src : String) is
      Room : constant Natural := (if Len < Dst'Length then Dst'Length - Len else 0);
      Take : constant Natural := Natural'Min (Room, Src'Length);
   begin
      if Take > 0 then
         Dst (Dst'First + Len .. Dst'First + Len + Take - 1) :=
           Src (Src'First .. Src'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append_Str;

   procedure Parse_Nat (S : String; Val : out Natural; OK : out Boolean) is
      T   : constant String := Trim (S);
      Acc : Natural := 0;
   begin
      Val := 0;
      OK := False;
      if T'Length = 0 then
         return;
      end if;
      for C of T loop
         if C not in '0' .. '9' or else Acc > 100_000_000 then
            return;
         end if;
         Acc := Acc * 10 + (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      Val := Acc;
      OK := True;
   end Parse_Nat;

   procedure Set_Status (M : in out App_State; Text : String) is
   begin
      Set_Bounded (M.Status_Note, M.Status_Len, Text);
   end Set_Status;

   function Provider_Label (P : Provider_Preset) return String is
     (case P is
         when Preset_Test_Server => "Local Test",
         when Preset_Fastmail    => "Fastmail",
         when Preset_Gmail       => "Gmail",
         when Preset_iCloud      => "iCloud",
         when Preset_Custom      => "Custom");

   function Short_Date (Raw_Date : String) return String is
      T   : constant String := Trim (Raw_Date);
      Pos : Natural := T'First;
   begin
      if T'Length = 0 then
         return "";
      end if;

      --  Skip optional RFC 5322 weekday prefix such as "Sat, "
      for I in T'Range loop
         if T (I) = ',' and then I - T'First in 2 .. 4 then
            Pos := I + 1;
            exit;
         end if;
      end loop;
      while Pos <= T'Last and then T (Pos) = ' ' loop
         Pos := Pos + 1;
      end loop;

      --  Match "<1..2 digits> <3 letters>" (e.g. "14 Nov 2026 ..." -> "14 Nov")
      declare
         D_Start : constant Natural := Pos;
         D_End   : Natural := Pos;
      begin
         while D_End <= T'Last and then T (D_End) in '0' .. '9' loop
            D_End := D_End + 1;
         end loop;
         if D_End > D_Start and then D_End - D_Start <= 2 then
            declare
               M_Start : Natural := D_End;
            begin
               while M_Start <= T'Last and then T (M_Start) = ' ' loop
                  M_Start := M_Start + 1;
               end loop;
               if M_Start + 2 <= T'Last
                 and then T (M_Start) in 'A' .. 'Z' | 'a' .. 'z'
                 and then T (M_Start + 1) in 'A' .. 'Z' | 'a' .. 'z'
                 and then T (M_Start + 2) in 'A' .. 'Z' | 'a' .. 'z'
               then
                  return T (D_Start .. D_End - 1) & " " & T (M_Start .. M_Start + 2);
               end if;
            end;
         end if;
      end;

      if T'Length <= 10 then
         return T;
      else
         return T (T'First .. T'First + 9);
      end if;
   end Short_Date;

   procedure Preset_Defaults
     (Preset    : Provider_Preset;
      IMAP_Host : out String; IMAP_Len : out Natural; IMAP_Port : out Port_Number;
      SMTP_Host : out String; SMTP_Len : out Natural; SMTP_Port : out Port_Number;
      Def_User  : out String; User_Len : out Natural;
      Def_Pass  : out String; Pass_Len : out Natural)
   is
   begin
      Set_Bounded (Def_User, User_Len, "");
      Set_Bounded (Def_Pass, Pass_Len, "");
      case Preset is
         when Preset_Test_Server =>
            Set_Bounded (IMAP_Host, IMAP_Len, "mail-test.cubit.internal");
            IMAP_Port := 1993;
            Set_Bounded (SMTP_Host, SMTP_Len, "mail-test.cubit.internal");
            SMTP_Port := 1465;
            Set_Bounded (Def_User, User_Len, "doc@cubit-test.local");
            Set_Bounded (Def_Pass, Pass_Len, "test-app-password");
         when Preset_Fastmail =>
            Set_Bounded (IMAP_Host, IMAP_Len, "imap.fastmail.com");
            IMAP_Port := 993;
            Set_Bounded (SMTP_Host, SMTP_Len, "smtp.fastmail.com");
            SMTP_Port := 465;
         when Preset_Gmail =>
            Set_Bounded (IMAP_Host, IMAP_Len, "imap.gmail.com");
            IMAP_Port := 993;
            Set_Bounded (SMTP_Host, SMTP_Len, "smtp.gmail.com");
            SMTP_Port := 465;
         when Preset_iCloud =>
            Set_Bounded (IMAP_Host, IMAP_Len, "imap.mail.me.com");
            IMAP_Port := 993;
            Set_Bounded (SMTP_Host, SMTP_Len, "smtp.mail.me.com");
            SMTP_Port := 465;
         when Preset_Custom =>
            Set_Bounded (IMAP_Host, IMAP_Len, "");
            IMAP_Port := 993;
            Set_Bounded (SMTP_Host, SMTP_Len, "");
            SMTP_Port := 465;
      end case;
   end Preset_Defaults;

   procedure Add_Account_Internal
     (M            : in out App_State;
      Display_Name : String;
      Address      : String;
      Proto        : String;
      IMAP_Host    : String := "";
      IMAP_Port    : Port_Number := 993;
      SMTP_Host    : String := "";
      SMTP_Port    : Port_Number := 465)
   is
   begin
      if M.Account_Count = Max_Accounts then
         return;
      end if;
      M.Account_Count := M.Account_Count + 1;
      declare
         A : Account_Info renames M.Accounts (M.Account_Count);
      begin
         A := (others => <>);
         Set_Bounded (A.Display_Name, A.Name_Len, Display_Name);
         Set_Bounded (A.Address, A.Addr_Len, Address);
         Set_Bounded (A.Username, A.User_Len, Address);
         Set_Bounded (A.Protocol, A.Proto_Len, Proto);
         Set_Bounded (A.IMAP_Host, A.IMAP_Len, IMAP_Host);
         A.IMAP_Port := IMAP_Port;
         Set_Bounded (A.SMTP_Host, A.SMTP_Len, SMTP_Host);
         A.SMTP_Port := SMTP_Port;
         Set_Bounded (A.Secret_Key, A.Secret_Len, "mail/acc-" & Trim_Img (Natural (M.Account_Count)));
         A.Connected := True;
      end;
      if M.Active_Account = No_Account then
         M.Active_Account := 1;
      end if;
   end Add_Account_Internal;

   procedure Add_Or_Update_Account
     (M            : in out App_State;
      Edit_Idx     : Account_Count_Type;
      Display_Name : String;
      Address      : String;
      Username     : String;
      IMAP_Host    : String;
      IMAP_Port    : Port_Number;
      SMTP_Host    : String;
      SMTP_Port    : Port_Number;
      Password     : String;
      Slot_Out     : out Account_Count_Type;
      OK           : out Boolean)
   is
      Clean_Addr : constant String := Trim (Address);
      Clean_IMAP : constant String := Trim (IMAP_Host);
      Clean_SMTP : constant String := Trim (SMTP_Host);
      Clean_User : constant String :=
        (if Trim (Username)'Length > 0 then Trim (Username) else Clean_Addr);
      Clean_Name : constant String :=
        (if Trim (Display_Name)'Length > 0 then Trim (Display_Name) else Clean_Addr);
      Slot       : Account_Index := 1;
   begin
      Slot_Out := No_Account;
      OK := False;
      if Clean_Addr'Length = 0 or else Clean_IMAP'Length = 0 then
         Set_Status (M, "Enter an email address and IMAP host");
         return;
      end if;

      if Edit_Idx in 1 .. M.Account_Count then
         Slot := Edit_Idx;
      else
         if M.Account_Count = Max_Accounts then
            Set_Status (M, "Maximum of 4 accounts reached");
            return;
         end if;
         M.Account_Count := M.Account_Count + 1;
         Slot := M.Account_Count;
      end if;

      declare
         A : Account_Info renames M.Accounts (Slot);
         Prev_Pass     : constant String := A.Password;
         Prev_Pass_Len : constant Natural := A.Pass_Len;
      begin
         Set_Bounded (A.Display_Name, A.Name_Len, Clean_Name);
         Set_Bounded (A.Address, A.Addr_Len, Clean_Addr);
         Set_Bounded (A.Username, A.User_Len, Clean_User);
         Set_Bounded (A.IMAP_Host, A.IMAP_Len, Clean_IMAP);
         A.IMAP_Port := IMAP_Port;
         Set_Bounded (A.SMTP_Host, A.SMTP_Len, Clean_SMTP);
         A.SMTP_Port := SMTP_Port;
         Set_Bounded (A.Protocol, A.Proto_Len, "IMAPS");
         Set_Bounded (A.Secret_Key, A.Secret_Len, "mail/acc-" & Trim_Img (Natural (Slot)));
         if Password'Length > 0 then
            Set_Bounded (A.Password, A.Pass_Len, Password);
         elsif Edit_Idx = Slot and then Prev_Pass_Len > 0 then
            Set_Bounded (A.Password, A.Pass_Len, Prev_Pass (1 .. Prev_Pass_Len));
         else
            A.Password := [others => ' '];
            A.Pass_Len := 0;
         end if;
         A.Connected := False;
         A.Err_Len := 0;
      end;

      M.Active_Account := Slot;
      Slot_Out := Slot;
      OK := True;
      Set_Status (M, "Saved account " & Clean_Addr & " (IMAPS " & Trim_Img (Natural (IMAP_Port)) & ")");
   end Add_Or_Update_Account;

   procedure Remove_Account (M : in out App_State; Idx : Account_Index) is
   begin
      if Idx > M.Account_Count then
         return;
      end if;
      M.Accounts (Idx).Password := [others => ' '];
      M.Accounts (Idx).Pass_Len := 0;
      for I in Idx .. M.Account_Count - 1 loop
         M.Accounts (I) := M.Accounts (I + 1);
         Set_Bounded (M.Accounts (I).Secret_Key, M.Accounts (I).Secret_Len,
                      "mail/acc-" & Trim_Img (Natural (I)));
      end loop;
      M.Accounts (M.Account_Count) := (others => <>);
      M.Account_Count := M.Account_Count - 1;
      if M.Active_Account > M.Account_Count then
         M.Active_Account := M.Account_Count;
      end if;
      Set_Status (M, "Removed mail account");
   end Remove_Account;

   procedure Set_Account_Password (M : in out App_State; Idx : Account_Index; Password : String) is
   begin
      if Idx <= M.Account_Count then
         Set_Bounded (M.Accounts (Idx).Password, M.Accounts (Idx).Pass_Len, Password);
      end if;
   end Set_Account_Password;

   procedure Wipe_Passwords (M : in out App_State) is
   begin
      for I in Account_Index loop
         M.Accounts (I).Password := [others => ' '];
         M.Accounts (I).Pass_Len := 0;
      end loop;
   end Wipe_Passwords;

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

   procedure Add_Contact
     (M      : in out App_State;
      Name   : String;
      Email  : String;
      Org    : String;
      Note   : String;
      Is_VIP : Boolean;
      Added  : out Boolean)
   is
      Clean_Name  : constant String := Trim (Name);
      Clean_Email : constant String := Trim (Email);
   begin
      Added := False;
      if Clean_Name'Length = 0 or else Clean_Email'Length = 0 then
         Set_Status (M, "Enter a contact name and email address");
         return;
      elsif M.Contact_Count = Max_Contacts then
         Set_Status (M, "Contacts directory is full");
         return;
      end if;
      M.Contact_Count := M.Contact_Count + 1;
      declare
         C : CuBit.Mail.Contact_Record renames M.Contacts (M.Contact_Count);
      begin
         C := (others => <>);
         Set_Bounded (C.Name, C.Name_Len, Clean_Name);
         Set_Bounded (C.Email, C.Email_Len, Clean_Email);
         Set_Bounded (C.Org, C.Org_Len, Trim (Org));
         Set_Bounded (C.Note, C.Note_Len, Trim (Note));
         C.Is_VIP := Is_VIP;
      end;
      M.Selected_Contact := M.Contact_Count;
      Added := True;
      Set_Status (M, "Added contact " & Clean_Name);
   end Add_Contact;

   procedure Delete_Selected_Contact (M : in out App_State) is
   begin
      if M.Selected_Contact not in 1 .. M.Contact_Count then
         return;
      end if;
      for I in M.Selected_Contact .. M.Contact_Count - 1 loop
         M.Contacts (I) := M.Contacts (I + 1);
      end loop;
      M.Contacts (M.Contact_Count) := (others => <>);
      M.Contact_Count := M.Contact_Count - 1;
      if M.Selected_Contact > M.Contact_Count then
         M.Selected_Contact := M.Contact_Count;
      end if;
      Set_Status (M, "Removed contact");
   end Delete_Selected_Contact;

   procedure Seed_Thread
     (M           : in out App_State;
      Raw_RFC5322 : String;
      Box         : Mailbox_Kind;
      Unread      : Boolean;
      VIP         : Boolean;
      Account     : Account_Index := 1;
      Server_UID  : IMAP_UID := 0)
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
         T.Server_UID := Server_UID;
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
        Derive_Zone_Vault_Key ("cubit-mail-self-test-v1");
      Nonce : constant CuBit.Mail.Vault_Nonce := Make_Nonce (16#0102_0304_0506_0708#, 1);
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
        "# Q4 Architecture Spec (v3)" & LF &
        "Zero-cap Per_Caller worker rendering attachment bytes strictly over lent RAM." & CRLF &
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
        "All IMAPS and SMTPS clusters completed TLS 1.3 key rotation with zero downtime." & CRLF;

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
        "10:00 AM works great -- let's also review the local LLM mail triage proposal." & CRLF;
   begin
      M := (others => <>);
      Verify_AES_GCM_Vault (M.Vault_Sealed);
      M.Alerts_Enabled := True;

      if not Seed_Demo then
         M.Synced_Secs_Ago := 0;
         Set_Status (M, "Ready");
         Rebuild_Visible (M);
         return;
      end if;

      Add_Account_Internal (M, "Doc", "doc@cubit-os.com", "IMAPS",
                            "imap.fastmail.com", 993, "smtp.fastmail.com", 465);
      Add_Account_Internal (M, "Work", "work@acme.io", "IMAPS",
                            "imap.gmail.com", 993, "smtp.gmail.com", 465);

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
        "ORG:Fastmail" & LF & "NOTE:IMAPS / SMTPS service alerts" & LF &
        "END:VCARD" & LF);
      if M.Contact_Count > 0 then
         M.Selected_Contact := 1;
      end if;

      Seed_Thread (M, Msg_Maya,       Box_Inbox,      Unread => True,  VIP => False, Account => 1);
      Seed_Thread (M, Msg_Phish,      Box_Inbox,      Unread => True,  VIP => False, Account => 2);
      Seed_Thread (M, Msg_Alex,       Box_Inbox,      Unread => True,  VIP => True,  Account => 1);
      Seed_Thread (M, Msg_Build,      Box_Inbox,      Unread => False, VIP => False, Account => 1);
      Seed_Thread (M, Msg_Sarah,      Box_Inbox,      Unread => True,  VIP => False, Account => 1);
      Seed_Thread (M, Msg_Fastmail,   Box_Inbox,      Unread => False, VIP => False, Account => 2);
      Seed_Thread (M, Msg_Quarantine, Box_Quarantine, Unread => True,  VIP => False, Account => 2);
      Seed_Thread (M, Msg_Draft,      Box_Drafts,     Unread => False, VIP => False, Account => 1);

      if M.Thread_Count >= 1 and then M.Threads (1).Parsed.Attachment_Count >= 1 then
         M.Threads (1).Parsed.Attachments (1).Size_Bytes := 421_888;
      end if;

      Rebuild_Visible (M);
      if M.Visible_Count > 0 then
         M.Selected_Thread := M.Visible_IDs (1);
         if M.Threads (M.Selected_Thread).Parsed.Link_Count > 0 then
            M.Selected_Link := 1;
         end if;
      end if;
      Set_Status (M, "Ready");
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
            M.Selected_Thread := No_Email;
         end if;
      end if;
      if M.Selected_Thread in 1 .. M.Thread_Count
        and then M.Threads (M.Selected_Thread).Parsed.Link_Count > 0
      then
         M.Selected_Link := 1;
      else
         M.Selected_Link := No_Link;
      end if;
   end Rebuild_Visible;

   function Mailbox_Label (Box : Mailbox_Kind) return String is
     (case Box is
         when Box_Inbox      => "Inbox",
         when Box_VIP        => "VIP",
         when Box_Sent       => "Sent",
         when Box_Drafts     => "Drafts",
         when Box_Archive    => "Archive",
         when Box_Trash      => "Trash",
         when Box_Quarantine => "Quarantine");

   function Mailbox_Count (M : App_State; Box : Mailbox_Kind) return Email_Count is
      N : Email_Count := 0;
   begin
      for I in 1 .. M.Thread_Count loop
         if Matches_Mailbox (M.Threads (I), Box) then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Mailbox_Count;

   function Unread_Count (M : App_State; Box : Mailbox_Kind) return Email_Count is
      N : Email_Count := 0;
   begin
      for I in 1 .. M.Thread_Count loop
         if Matches_Mailbox (M.Threads (I), Box) and then M.Threads (I).Unread then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Unread_Count;

   function Total_Unread (M : App_State) return Email_Count is
     (Unread_Count (M, Box_Inbox));

   procedure Select_Mailbox (M : in out App_State; Box : Mailbox_Kind) is
   begin
      M.Active_Mailbox := Box;
      M.Active_Mode := Mode_Mail;
      M.Show_Source := False;
      M.Preview_Open := False;
      Rebuild_Visible (M);
   end Select_Mailbox;

   procedure Select_Thread (M : in out App_State; Idx : Email_Index) is
   begin
      if Idx <= M.Thread_Count then
         M.Selected_Thread := Idx;
         M.Threads (Idx).Unread := False;
         M.Show_Source := False;
         M.Preview_Open := False;
         if M.Threads (Idx).Parsed.Link_Count > 0 then
            M.Selected_Link := 1;
         else
            M.Selected_Link := No_Link;
         end if;
      end if;
   end Select_Thread;

   procedure Step_Thread (M : in out App_State; Delta_Rows : Integer) is
      Pos : Visible_Count_Type := 0;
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
         if M.Visible_IDs (1) in 1 .. M.Thread_Count then
            Select_Thread (M, M.Visible_IDs (1));
         end if;
         return;
      end if;
      declare
         Next : constant Visible_Index :=
           Visible_Index
             (Integer'Max (1, Integer'Min (Integer (M.Visible_Count), Integer (Pos) + Delta_Rows)));
      begin
         if M.Visible_IDs (Next) in 1 .. M.Thread_Count then
            Select_Thread (M, M.Visible_IDs (Next));
         end if;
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
         if M.Threads (M.Selected_Thread).Mailbox = Box_Trash then
            --  Permanently remove message already in Trash
            for I in M.Selected_Thread .. M.Thread_Count - 1 loop
               M.Threads (I) := M.Threads (I + 1);
               M.Threads (I).ID := I;
            end loop;
            M.Threads (M.Thread_Count) := (others => <>);
            M.Thread_Count := M.Thread_Count - 1;
            M.Selected_Thread := No_Email;
            Set_Status (M, "Deleted message permanently");
         else
            M.Threads (M.Selected_Thread).Mailbox := Box_Trash;
            M.Threads (M.Selected_Thread).Unread := False;
            Set_Status (M, "Moved message to Trash");
         end if;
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

   procedure Toggle_Star_Selected (M : in out App_State) is
   begin
      if M.Selected_Thread in 1 .. M.Thread_Count then
         M.Threads (M.Selected_Thread).Starred_VIP :=
           not M.Threads (M.Selected_Thread).Starred_VIP;
         Set_Status
           (M,
            (if M.Threads (M.Selected_Thread).Starred_VIP
             then "Marked thread as VIP" else "Removed VIP star"));
         Rebuild_Visible (M);
      end if;
   end Toggle_Star_Selected;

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
        and then M.Selected_Link in 1 .. Link_Count_Type (M.Threads (M.Selected_Thread).Parsed.Link_Count)
      then
         declare
            L : CuBit.Mail.Inspected_Link renames
              M.Threads (M.Selected_Thread).Parsed.Links (Positive (M.Selected_Link));
         begin
            Set_Bounded (M.Copied_URL, M.Copied_URL_Len, L.Target (1 .. L.Target_Len));
            Set_Status (M, "Copied URL to clipboard");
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

   function Active_From_Header (M : App_State) return String is
   begin
      if M.Active_Account in 1 .. M.Account_Count then
         declare
            A : Account_Info renames M.Accounts (M.Active_Account);
         begin
            if A.Name_Len > 0 then
               return A.Display_Name (1 .. A.Name_Len) & " <" & A.Address (1 .. A.Addr_Len) & ">";
            else
               return A.Address (1 .. A.Addr_Len);
            end if;
         end;
      end if;
      return "Doc <doc@cubit-os.com>";
   end Active_From_Header;

   procedure Save_Draft
     (M       : in out App_State;
      To_Addr : String;
      Subject : String;
      Body_T  : String;
      Saved   : out Boolean)
   is
      Raw : constant String :=
        "From: " & Active_From_Header (M) & CRLF &
        "To: " & Trim (To_Addr) & CRLF &
        "Subject: " & (if Trim (Subject)'Length > 0 then Trim (Subject) else "(No Subject)") & CRLF &
        "Date: Draft" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF & Body_T & CRLF;
   begin
      Saved := False;
      if M.Thread_Count = Max_Messages then
         Set_Status (M, "Mailbox capacity reached");
         return;
      end if;
      Seed_Thread
        (M, Raw, Box_Drafts, Unread => False, VIP => False,
         Account => (if M.Active_Account > 0 then M.Active_Account else 1));
      Rebuild_Visible (M);
      Set_Status (M, "Saved message to Drafts");
      Saved := True;
   end Save_Draft;

   function Reply_Recipient (M : App_State; Reply_All : Boolean) return String is
   begin
      if M.Selected_Thread not in 1 .. M.Thread_Count then
         return "";
      end if;
      declare
         P       : CuBit.Mail.Parsed_Message renames M.Threads (M.Selected_Thread).Parsed;
         Primary : constant String :=
           (if P.Reply_To_Len > 0 then Trim (P.Reply_To (1 .. P.Reply_To_Len))
            else Trim (P.From_Addr (1 .. P.From_Addr_Len)));
         To_List : constant String := Trim (P.To_Addr (1 .. P.To_Addr_Len));
         Self_A  : constant String :=
           (if M.Active_Account in 1 .. M.Account_Count
            then Trim (M.Accounts (M.Active_Account).Address (1 .. M.Accounts (M.Active_Account).Addr_Len))
            else "");
      begin
         if not Reply_All or else To_List'Length = 0 then
            return Primary;
         end if;
         if Contains_CI (Primary, To_List) or else (Self_A'Length > 0 and then Contains_CI (Self_A, To_List)) then
            return Primary;
         end if;
         if Primary'Length = 0 then
            return To_List;
         end if;
         return Primary & ", " & To_List;
      end;
   end Reply_Recipient;

   procedure Send_Quick_Reply (M : in out App_State; Text : String; Sent : out Boolean) is
   begin
      Sent := False;
      if Text'Length = 0 or else M.Selected_Thread not in 1 .. M.Thread_Count then
         return;
      end if;
      declare
         Orig : Thread_Item renames M.Threads (M.Selected_Thread);
         To_A : constant String := Reply_Recipient (M, Reply_All => False);
         Subj : constant String :=
           (if Orig.Parsed.Subject_Len >= 3
              and then (Orig.Parsed.Subject (1 .. 3) = "Re:" or else Orig.Parsed.Subject (1 .. 3) = "RE:")
            then Orig.Parsed.Subject (1 .. Orig.Parsed.Subject_Len)
            else "Re: " & Orig.Parsed.Subject (1 .. Orig.Parsed.Subject_Len));
      begin
         Send_Composed (M, To_A, Subj, Text, Sent);
      end;
   end Send_Quick_Reply;

   procedure Send_Composed
     (M       : in out App_State;
      To_Addr : String;
      Subject : String;
      Body_T  : String;
      Sent    : out Boolean)
   is
      Clean_To   : constant String := Trim (To_Addr);
      Clean_Subj : constant String :=
        (if Trim (Subject)'Length > 0 then Trim (Subject) else "(No Subject)");
      Acc_Idx    : constant Account_Index :=
        (if M.Active_Account in 1 .. M.Account_Count then M.Active_Account else 1);
      Has_Live_SMTP : constant Boolean :=
        M.Account_Count > 0
        and then M.Accounts (Acc_Idx).SMTP_Len > 0
        and then M.Accounts (Acc_Idx).Pass_Len > 0;
      Raw : constant String :=
        "From: " & Active_From_Header (M) & CRLF &
        "To: " & Clean_To & CRLF &
        "Subject: " & Clean_Subj & CRLF &
        "Date: Just now" & CRLF &
        "Authentication-Results: mx.cubit-os.com; spf=pass; dkim=pass" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF & Body_T & CRLF;
   begin
      Sent := False;
      if Clean_To'Length = 0 or else Body_T'Length = 0 then
         Set_Status (M, "Enter a recipient and message body before sending");
         return;
      elsif M.Thread_Count = Max_Messages then
         Set_Status (M, "Mailbox capacity reached");
         return;
      end if;

      Seed_Thread (M, Raw, Box_Sent, Unread => False, VIP => False, Account => Acc_Idx);
      Rebuild_Visible (M);
      M.Synced_Secs_Ago := 0;

      if Has_Live_SMTP then
         M.Outbound_Queue.Ready := True;
         M.Outbound_Queue.Account_Idx := Acc_Idx;
         Set_Bounded (M.Outbound_Queue.To_Addr, M.Outbound_Queue.To_Len, Clean_To);
         Set_Bounded (M.Outbound_Queue.Subject, M.Outbound_Queue.Subj_Len, Clean_Subj);
         Set_Bounded (M.Outbound_Queue.Body_Text, M.Outbound_Queue.Body_Len, Body_T);
         Set_Status (M, "Sending to " & Clean_To & "...");
      else
         Set_Status (M, "Saved to Sent (configure an account password to send)");
      end if;
      Sent := True;
   end Send_Composed;

   procedure Ingest_Incoming
     (M           : in out App_State;
      Raw_RFC5322 : String;
      Account     : Account_Index := 1;
      Added_Idx   : out Email_Count)
   is
   begin
      Added_Idx := No_Email;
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

   procedure Ingest_Synced_Message
     (M           : in out App_State;
      Account     : Account_Index;
      Box         : Mailbox_Kind;
      Server_UID  : IMAP_UID;
      Unread      : Boolean;
      Raw_RFC5322 : String;
      Added_New   : out Boolean)
   is
   begin
      Added_New := False;
      --  Deduplicate by (Account, Server_UID)
      for I in 1 .. M.Thread_Count loop
         if M.Threads (I).Account_Idx = Account
           and then M.Threads (I).Server_UID = Server_UID
         then
            M.Threads (I).Unread := Unread;
            return;
         end if;
      end loop;

      if M.Thread_Count = Max_Messages then
         return;
      end if;

      Seed_Thread
        (M, Raw_RFC5322, Box, Unread => Unread, VIP => False,
         Account => Account, Server_UID => Server_UID);
      Added_New := True;

      declare
         T : Thread_Item renames M.Threads (M.Thread_Count);
      begin
         if Box = Box_Inbox and then T.Parsed.Verdict = CuBit.Mail.Verdict_Phishing then
            T.Mailbox := Box_Quarantine;
         elsif Box = Box_Inbox and then Unread and then M.Alerts_Enabled then
            M.Alert_Queue.Ready := True;
            Set_Bounded (M.Alert_Queue.Title, M.Alert_Queue.Title_Len,
                         "Mail: " & T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len));
            Set_Bounded (M.Alert_Queue.Detail, M.Alert_Queue.Detail_Len,
                         T.Parsed.Subject (1 .. T.Parsed.Subject_Len));
         end if;
      end;
      Rebuild_Visible (M);
   end Ingest_Synced_Message;

   procedure Extract_Attachment_Payload
     (T       : Thread_Item;
      Att_Idx : Positive;
      Payload : out String;
      Pay_Len : out Natural)
   is
      Raw  : constant String := T.Raw_Source (1 .. T.Raw_Len);
      Name : constant String :=
        (if Att_Idx <= T.Parsed.Attachment_Count
         then T.Parsed.Attachments (Att_Idx).Name (1 .. T.Parsed.Attachments (Att_Idx).Name_Len)
         else "");
      Pos  : Natural := 0;
   begin
      Payload := [others => ' '];
      Pay_Len := 0;
      if Name'Length > 0 and then Raw'Length > 0 then
         --  Find the MIME part header mentioning Name, then slice until next "--" boundary.
         for I in Raw'First .. Raw'Last - Name'Length + 1 loop
            if Raw (I .. I + Name'Length - 1) = Name then
               Pos := I + Name'Length;
               exit;
            end if;
         end loop;
         if Pos > 0 then
            --  Skip to blank line separating part headers from body
            declare
               Body_S : Natural := 0;
            begin
               for I in Pos .. Raw'Last - 1 loop
                  if Raw (I) = LF and then I + 1 <= Raw'Last
                    and then (Raw (I + 1) = LF
                              or else (Raw (I + 1) = ASCII.CR and then I + 2 <= Raw'Last
                                       and then Raw (I + 2) = LF))
                  then
                     Body_S := (if Raw (I + 1) = LF then I + 2 else I + 3);
                     exit;
                  end if;
               end loop;
               if Body_S > 0 and then Body_S <= Raw'Last then
                  declare
                     Body_E : Natural := Raw'Last;
                  begin
                     for I in Body_S .. Raw'Last - 2 loop
                        if Raw (I) = LF and then Raw (I + 1) = '-' and then Raw (I + 2) = '-' then
                           Body_E := (if I > Body_S and then Raw (I - 1) = ASCII.CR
                                      then I - 2 else I - 1);
                           exit;
                        end if;
                     end loop;
                     if Body_E >= Body_S then
                        Set_Bounded (Payload, Pay_Len, Raw (Body_S .. Body_E));
                        return;
                     end if;
                  end;
               end if;
            end;
         end if;
      end if;

      if Att_Idx <= T.Parsed.Attachment_Count then
         declare
            Att : CuBit.Mail.Attachment_Info renames T.Parsed.Attachments (Att_Idx);
         begin
            Set_Bounded
              (Payload, Pay_Len,
               "# Attachment: " & Att.Name (1 .. Att.Name_Len) & LF &
               "MIME-Type: " & Att.Mime_Type (1 .. Att.Mime_Len) & LF &
               "Size: " & Trim_Img (Att.Size_Bytes) & " bytes" & LF);
         end;
      end if;
   end Extract_Attachment_Payload;

   procedure Set_Attachment_Preview
     (M     : in out App_State;
      Title : String;
      Text  : String)
   is
   begin
      Set_Bounded (M.Preview_Title, M.Preview_T_Len, Title);
      Set_Bounded (M.Preview_Text, M.Preview_Len, Text);
      M.Preview_Open := True;
      Set_Status (M, "Rendered attachment in isolated zero-cap docs.app worker");
   end Set_Attachment_Preview;

   procedure Close_Attachment_Preview (M : in out App_State) is
   begin
      M.Preview_Open := False;
   end Close_Attachment_Preview;

   procedure Apply_Local_Classification
     (M          : in out App_State;
      Thread_Idx : Email_Index;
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

   procedure Consume_Pending_Send (M : in out App_State; Item : out Pending_Send_Item) is
   begin
      Item := M.Outbound_Queue;
      M.Outbound_Queue.Ready := False;
   end Consume_Pending_Send;

   ---------------------------------------------------------------------------
   --  Persistence: accounts.cfg (no plaintext passwords!), contacts.vcf,
   --  and AES-256-GCM sealed cache.enc
   ---------------------------------------------------------------------------
   procedure Format_Accounts_Config (M : App_State; Out_Buf : out String; Out_Len : out Natural) is
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      Append_Str (Out_Buf, Out_Len, "# CuBit Mail Accounts v1 (credentials stored in secrets.svc)" & LF);
      for I in 1 .. M.Account_Count loop
         declare
            A : Account_Info renames M.Accounts (I);
         begin
            Append_Str (Out_Buf, Out_Len,
                        A.Display_Name (1 .. A.Name_Len) & "|" &
                        A.Address (1 .. A.Addr_Len) & "|" &
                        A.Username (1 .. A.User_Len) & "|" &
                        A.IMAP_Host (1 .. A.IMAP_Len) & "|" &
                        Trim_Img (Natural (A.IMAP_Port)) & "|" &
                        A.SMTP_Host (1 .. A.SMTP_Len) & "|" &
                        Trim_Img (Natural (A.SMTP_Port)) & "|" &
                        A.Secret_Key (1 .. A.Secret_Len) & LF);
         end;
      end loop;
   end Format_Accounts_Config;

   procedure Parse_Accounts_Config (M : in out App_State; Data : String) is
      Pos : Natural := Data'First;
   begin
      M.Account_Count := 0;
      M.Active_Account := 0;
      while Pos <= Data'Last and then M.Account_Count < Max_Accounts loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Data'Last and then Data (EOL) /= LF loop
               EOL := EOL + 1;
            end loop;
            declare
               Line : constant String := Trim (Data (Pos .. EOL - 1));
               Bars : array (1 .. 7) of Natural := [others => 0];
               BCnt : Natural := 0;
            begin
               if Line'Length > 0 and then Line (Line'First) /= '#' then
                  for K in Line'Range loop
                     if Line (K) = '|' and then BCnt < 7 then
                        BCnt := BCnt + 1;
                        Bars (BCnt) := K;
                     end if;
                  end loop;
                  if BCnt >= 6 then
                     declare
                        D_Name : constant String := Line (Line'First .. Bars (1) - 1);
                        Addr   : constant String := Line (Bars (1) + 1 .. Bars (2) - 1);
                        User   : constant String := Line (Bars (2) + 1 .. Bars (3) - 1);
                        I_Host : constant String := Line (Bars (3) + 1 .. Bars (4) - 1);
                        I_PS   : constant String := Line (Bars (4) + 1 .. Bars (5) - 1);
                        S_Host : constant String := Line (Bars (5) + 1 .. Bars (6) - 1);
                        S_PS   : constant String :=
                          (if BCnt >= 7 then Line (Bars (6) + 1 .. Bars (7) - 1)
                           else Line (Bars (6) + 1 .. Line'Last));
                        IP_Val, SP_Val : Natural := 0;
                        IP_OK, SP_OK   : Boolean := False;
                        Slot           : Account_Count_Type := No_Account;
                        Added_OK       : Boolean := False;
                     begin
                        Parse_Nat (I_PS, IP_Val, IP_OK);
                        Parse_Nat (S_PS, SP_Val, SP_OK);
                        if not IP_OK or else IP_Val not in 1 .. 65535 then IP_Val := 993; end if;
                        if not SP_OK or else SP_Val not in 1 .. 65535 then SP_Val := 465; end if;
                        Add_Or_Update_Account
                          (M            => M,
                           Edit_Idx     => No_Account,
                           Display_Name => D_Name,
                           Address      => Addr,
                           Username     => User,
                           IMAP_Host    => I_Host,
                           IMAP_Port    => Port_Number (IP_Val),
                           SMTP_Host    => S_Host,
                           SMTP_Port    => Port_Number (SP_Val),
                           Password     => "",
                           Slot_Out     => Slot,
                           OK           => Added_OK);
                        if Added_OK and then BCnt >= 7 and then Slot in 1 .. M.Account_Count then
                           Set_Bounded (M.Accounts (Slot).Secret_Key, M.Accounts (Slot).Secret_Len,
                                        Line (Bars (7) + 1 .. Line'Last));
                        end if;
                     end;
                  end if;
               end if;
            end;
            exit when EOL >= Data'Last;
            Pos := EOL + 1;
         end;
      end loop;
   end Parse_Accounts_Config;

   procedure Format_Contacts_VCard (M : App_State; Out_Buf : out String; Out_Len : out Natural) is
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      for I in 1 .. M.Contact_Count loop
         Append_Str (Out_Buf, Out_Len, CuBit.Mail.Format_VCard (M.Contacts (I)));
      end loop;
   end Format_Contacts_VCard;

   procedure Parse_Contacts_VCard (M : in out App_State; Data : String) is
      Pos : Natural := Data'First;
   begin
      M.Contact_Count := 0;
      M.Selected_Contact := 0;
      while Pos <= Data'Last and then M.Contact_Count < Max_Contacts loop
         declare
            End_Pos : Natural := 0;
            Marker  : constant String := "END:VCARD";
         begin
            if Data'Last - Pos + 1 >= Marker'Length then
               for I in Pos .. Data'Last - Marker'Length + 1 loop
                  if Data (I .. I + Marker'Length - 1) = Marker then
                     End_Pos := I + Marker'Length - 1;
                     exit;
                  end if;
               end loop;
            end if;
            exit when End_Pos = 0;
            Add_VCard_Contact (M, Data (Pos .. End_Pos));
            Pos := End_Pos + 1;
         end;
      end loop;
      if M.Contact_Count > 0 then
         M.Selected_Contact := 1;
      end if;
   end Parse_Contacts_VCard;

   function Derive_Zone_Vault_Key (Seed : String) return CuBit.Mail.Vault_Key is
      Input_B : SPARKNaCl.Byte_Seq (0 .. (if Seed'Length > 0 then Seed'Length - 1 else 0)) := [others => 0];
      Digest  : SPARKTLSCrypto.Hashing.SHA384.Digest;
      Result  : CuBit.Mail.Vault_Key := [others => 0];
   begin
      for I in 0 .. Seed'Length - 1 loop
         Input_B (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Character'Pos (Seed (Seed'First + I)));
      end loop;
      SPARKTLSCrypto.Hashing.SHA384.Hash (Digest, Input_B);
      for I in 0 .. 31 loop
         Result (I + 1) := Unsigned_8 (Digest (SPARKNaCl.I32 (I)));
      end loop;
      SPARKNaCl.Sanitize (Input_B);
      SPARKNaCl.Sanitize (Digest);
      return Result;
   end Derive_Zone_Vault_Key;

   function Make_Nonce (Stamp : Unsigned_64; Counter : Natural) return CuBit.Mail.Vault_Nonce is
      N : CuBit.Mail.Vault_Nonce := [others => 0];
      S : Unsigned_64 := Stamp;
      C : Unsigned_32 := Unsigned_32 (Counter);
   begin
      for I in 1 .. 8 loop
         N (I) := Unsigned_8 (S and 16#FF#);
         S := Shift_Right (S, 8);
      end loop;
      for I in 9 .. 12 loop
         N (I) := Unsigned_8 (C and 16#FF#);
         C := Shift_Right (C, 8);
      end loop;
      return N;
   end Make_Nonce;

   --  Blob wire layout: "CMVB" (4) || Nonce (12) || Tag (16) || Ciphertext (N)
   --  Plaintext layout: repeated "===MSG|box|acc|uid|unread|vip|len===\n<raw>\n"
   procedure Seal_Cache_Blob
     (M       : App_State;
      Key     : CuBit.Mail.Vault_Key;
      Nonce   : CuBit.Mail.Vault_Nonce;
      Out_Buf : out CuBit.Mail.Octet_Array;
      Out_Len : out Natural;
      OK      : out Boolean)
   is
      Hdr_Bytes : constant Natural := 4 + 12 + 16;
      Max_Plain : constant Natural :=
        (if Out_Buf'Length > Hdr_Bytes then Out_Buf'Length - Hdr_Bytes else 0);
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      OK := False;
      if Max_Plain < 32 then
         return;
      end if;

      declare
         Plain_Str : String (1 .. Max_Plain) := [others => ' '];
         P_Len     : Natural := 0;
      begin
         for I in 1 .. M.Thread_Count loop
            declare
               T   : Thread_Item renames M.Threads (I);
               Hdr : constant String :=
                 "===MSG|" & Trim_Img (Mailbox_Kind'Pos (T.Mailbox)) & "|" &
                 Trim_Img (Natural (T.Account_Idx)) & "|" &
                 Trim_Img (Natural (T.Server_UID)) & "|" &
                 (if T.Unread then "1" else "0") & "|" &
                 (if T.Starred_VIP then "1" else "0") & "|" &
                 Trim_Img (T.Raw_Len) & "===" & LF;
            begin
               exit when P_Len + Hdr'Length + T.Raw_Len + 1 > Max_Plain;
               Append_Str (Plain_Str, P_Len, Hdr);
               Append_Str (Plain_Str, P_Len, T.Raw_Source (1 .. T.Raw_Len));
               Append_Str (Plain_Str, P_Len, [1 => LF]);
            end;
         end loop;
         if P_Len = 0 then
            Append_Str (Plain_Str, P_Len, "===EMPTY===" & LF);
         end if;

         declare
            P_Oct : CuBit.Mail.Octet_Array (1 .. P_Len);
            C_Oct : CuBit.Mail.Octet_Array (1 .. P_Len);
            Tag   : CuBit.Mail.Vault_Tag;
            S_OK  : Boolean := False;
         begin
            for I in 1 .. P_Len loop
               P_Oct (I) := Unsigned_8 (Character'Pos (Plain_Str (I)));
            end loop;
            CuBit.Mail.Seal_Cache (Key, Nonce, "cubit-mail-cache-v1", P_Oct, C_Oct, Tag, S_OK);
            if not S_OK then
               return;
            end if;
            Out_Buf (Out_Buf'First + 0) := Character'Pos ('C');
            Out_Buf (Out_Buf'First + 1) := Character'Pos ('M');
            Out_Buf (Out_Buf'First + 2) := Character'Pos ('V');
            Out_Buf (Out_Buf'First + 3) := Character'Pos ('B');
            for I in 1 .. 12 loop
               Out_Buf (Out_Buf'First + 3 + I) := Nonce (I);
            end loop;
            for I in 1 .. 16 loop
               Out_Buf (Out_Buf'First + 15 + I) := Tag (I);
            end loop;
            for I in 1 .. P_Len loop
               Out_Buf (Out_Buf'First + Hdr_Bytes - 1 + I) := C_Oct (I);
            end loop;
            Out_Len := Hdr_Bytes + P_Len;
            OK := True;
         end;
      end;
   end Seal_Cache_Blob;

   procedure Open_Cache_Blob
     (M    : in out App_State;
      Key  : CuBit.Mail.Vault_Key;
      Blob : CuBit.Mail.Octet_Array;
      OK   : out Boolean)
   is
      Hdr_Bytes : constant Natural := 4 + 12 + 16;
   begin
      OK := False;
      if Blob'Length <= Hdr_Bytes then
         return;
      end if;
      if Blob (Blob'First + 0) /= Character'Pos ('C')
        or else Blob (Blob'First + 1) /= Character'Pos ('M')
        or else Blob (Blob'First + 2) /= Character'Pos ('V')
        or else Blob (Blob'First + 3) /= Character'Pos ('B')
      then
         return;
      end if;

      declare
         P_Len : constant Natural := Blob'Length - Hdr_Bytes;
         Nonce : CuBit.Mail.Vault_Nonce;
         Tag   : CuBit.Mail.Vault_Tag;
         C_Oct : CuBit.Mail.Octet_Array (1 .. P_Len);
         P_Oct : CuBit.Mail.Octet_Array (1 .. P_Len);
         D_OK  : Boolean := False;
      begin
         for I in 1 .. 12 loop
            Nonce (I) := Blob (Blob'First + 3 + I);
         end loop;
         for I in 1 .. 16 loop
            Tag (I) := Blob (Blob'First + 15 + I);
         end loop;
         for I in 1 .. P_Len loop
            C_Oct (I) := Blob (Blob'First + Hdr_Bytes - 1 + I);
         end loop;

         CuBit.Mail.Open_Cache (Key, Nonce, "cubit-mail-cache-v1", C_Oct, Tag, P_Oct, D_OK);
         if not D_OK then
            return;
         end if;

         declare
            Plain : String (1 .. P_Len);
            Pos   : Natural := 1;
         begin
            for I in 1 .. P_Len loop
               Plain (I) := Character'Val (Natural (P_Oct (I)));
            end loop;
            M.Thread_Count := 0;
            while Pos <= P_Len and then M.Thread_Count < Max_Messages loop
               declare
                  EOL : Natural := Pos;
               begin
                  while EOL <= P_Len and then Plain (EOL) /= LF loop
                     EOL := EOL + 1;
                  end loop;
                  declare
                     Hdr  : constant String := Plain (Pos .. EOL - 1);
                     Bars : array (1 .. 6) of Natural := [others => 0];
                     BCnt : Natural := 0;
                  begin
                     Pos := (if EOL <= P_Len then EOL + 1 else P_Len + 1);
                     if Hdr'Length >= 14
                       and then Hdr (Hdr'First .. Hdr'First + 6) = "===MSG|"
                       and then Hdr (Hdr'Last - 2 .. Hdr'Last) = "==="
                     then
                        for K in Hdr'First .. Hdr'Last - 3 loop
                           if Hdr (K) = '|' and then BCnt < 6 then
                              BCnt := BCnt + 1;
                              Bars (BCnt) := K;
                           end if;
                        end loop;
                        if BCnt = 6 then
                           declare
                              Box_V, Acc_V, UID_V, Unr_V, VIP_V, Len_V : Natural := 0;
                              B_OK, A_OK, U_OK, R_OK, V_OK, L_OK       : Boolean := False;
                           begin
                              Parse_Nat (Hdr (Bars (1) + 1 .. Bars (2) - 1), Box_V, B_OK);
                              Parse_Nat (Hdr (Bars (2) + 1 .. Bars (3) - 1), Acc_V, A_OK);
                              Parse_Nat (Hdr (Bars (3) + 1 .. Bars (4) - 1), UID_V, U_OK);
                              Parse_Nat (Hdr (Bars (4) + 1 .. Bars (5) - 1), Unr_V, R_OK);
                              Parse_Nat (Hdr (Bars (5) + 1 .. Bars (6) - 1), VIP_V, V_OK);
                              Parse_Nat (Hdr (Bars (6) + 1 .. Hdr'Last - 3), Len_V, L_OK);
                              if B_OK and then A_OK and then U_OK and then R_OK and then V_OK and then L_OK
                                and then Box_V <= Mailbox_Kind'Pos (Mailbox_Kind'Last)
                                and then Pos + Len_V - 1 <= P_Len
                              then
                                 Seed_Thread
                                   (M           => M,
                                    Raw_RFC5322 => Plain (Pos .. Pos + Len_V - 1),
                                    Box         => Mailbox_Kind'Val (Box_V),
                                    Unread      => (Unr_V /= 0),
                                    VIP         => (VIP_V /= 0),
                                    Account     => (if Acc_V in 1 .. Max_Accounts then Account_Index (Acc_V) else 1),
                                    Server_UID  => IMAP_UID (UID_V));
                                 Pos := Pos + Len_V;
                                 if Pos <= P_Len and then Plain (Pos) = LF then
                                    Pos := Pos + 1;
                                 end if;
                              end if;
                           end;
                        end if;
                     end if;
                  end;
               end;
            end loop;
            Rebuild_Visible (M);
            M.Vault_Sealed := True;
            OK := True;
         end;
      end;
   end Open_Cache_Blob;

end Mail_Model;
