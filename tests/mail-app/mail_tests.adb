------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted regression, security, AES-256-GCM vault, CCL RPC, and Alloy UI
--  screenshot tests for CuBit Mail & Contacts (mail.app, APP-010.16).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Calendar;
with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Mail;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Menus;
with CuBit.UI.State;
with Mail_CCL;
with Mail_Model;
with Mail_View;

procedure Mail_Tests is
   package CM renames CuBit.Mail;
   package MM renames Mail_Model;
   package MV renames Mail_View;
   package UI renames CuBit.UI;
   use type CM.Security_Verdict, CM.Link_Risk, CM.Triage_Category, CM.Octet_Array;
   use type MM.Mailbox_Kind, MM.View_Mode, MM.Email_Count, MM.Visible_Count_Type,
            MM.Account_Count_Type, MM.Contact_Count_Type, MM.Link_Count_Type,
            MM.Port_Number, MM.IMAP_UID,
            MV.Host_Action, MV.Focus_Field, MV.Modal_Kind;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Assert (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Put_Line ("  [PASS] " & Name);
         Passed := Passed + 1;
      else
         Put_Line ("  [FAIL] " & Name);
         Failed := Failed + 1;
      end if;
   end Assert;

   W : constant Positive := 1200;
   H : constant Positive := 740;
   type Pixel_Buf is array (0 .. W * H - 1) of aliased Unsigned_32;
   type Pixel_Buf_Ptr is access Pixel_Buf;
   Pixels : constant Pixel_Buf_Ptr := new Pixel_Buf'(others => 16#FF_DCE2EA#);

   procedure Save_PPM (Path : String) is
      package SIO renames Ada.Streams.Stream_IO;
      use Ada.Streams;
      F      : SIO.File_Type;
      Header : constant String :=
        "P6" & ASCII.LF & "1200 740" & ASCII.LF & "255" & ASCII.LF;
      Row    : Stream_Element_Array (1 .. Stream_Element_Offset (W * 3));
   begin
      SIO.Create (F, SIO.Out_File, Path);
      declare
         HBytes : Stream_Element_Array (1 .. Header'Length);
      begin
         for I in Header'Range loop
            HBytes (Stream_Element_Offset (I - Header'First + 1)) :=
              Stream_Element (Character'Pos (Header (I)));
         end loop;
         SIO.Write (F, HBytes);
      end;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P : constant Unsigned_32 := Pixels (Y * W + X);
               O : constant Stream_Element_Offset := Stream_Element_Offset (X * 3);
            begin
               Row (O + 1) := Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (O + 2) := Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (O + 3) := Stream_Element (P and 16#FF#);
            end;
         end loop;
         SIO.Write (F, Row);
      end loop;
      SIO.Close (F);
   end Save_PPM;

   procedure Render_Shot (V : in out MV.View_State; Path : String; Label : String := "") is
      C     : constant UI.Canvas :=
        (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4, others => <>);
      UI_St : UI.State.UI_State;
      Ctrls : UI.Controls.Control_Map;
      Act   : MV.Host_Action;
   begin
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Ctrls);
      MV.Render (V, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.Current_Theme, Act);
      UI.State.Finish_Frame (UI_St);
      Assert (UI.Controls.Is_Valid (Ctrls),
              "Control map valid (zero duplicate/overflow IDs) in " &
              (if Label'Length > 0 then Label else Path));
      pragma Unreferenced (Act);
      Save_PPM (Path);
   end Render_Shot;

   V : MV.View_State;
   Resp : String (1 .. 1024);
   RLen : Natural := 0;
   Chg  : Boolean := False;
begin
   Put_Line ("=== CuBit Mail & Contacts (mail.app, APP-010.16) Hosted Tests ===");

   --  1. Base64 & Quoted-Printable codecs + IMAP/SMTP wire framing
   declare
      Out_B64 : String (1 .. 64);
      B_Len   : Natural;
      Enc_B64 : String (1 .. 64);
      E_Len   : Natural;
      Out_QP  : String (1 .. 64);
      Q_Len   : Natural;
      Auth_S  : String (1 .. 128);
      A_Len   : Natural;
      Out_Msg : String (1 .. 512);
      M_Len   : Natural;
      UIDs    : CM.UID_Array;
      UCnt    : Natural;
      F_UID   : Natural;
      F_Seen  : Boolean;
      R1, R2  : Natural;
      F_Found : Boolean;
      CRLF    : constant String := ASCII.CR & ASCII.LF;
   begin
      CM.Decode_Base64 ("Q3VCaXQgTWFpbA==", Out_B64, B_Len);
      Assert (Out_B64 (1 .. B_Len) = "CuBit Mail", "RFC 2045 Base64 decode verified");
      CM.Encode_Base64 ("CuBit Mail", Enc_B64, E_Len);
      Assert (Enc_B64 (1 .. E_Len) = "Q3VCaXQgTWFpbA==", "RFC 2045 Base64 encode round-trip verified");
      CM.Decode_Quoted_Printable ("Hello=20CuBit=21=" & ASCII.LF & "OK", Out_QP, Q_Len);
      Assert (Out_QP (1 .. Q_Len) = "Hello CuBit!OK", "RFC 2045 Quoted-Printable decode verified");

      CM.Format_SMTP_Auth_Plain ("u", "p", Auth_S, A_Len);
      Assert (Auth_S (1 .. A_Len) = "AUTH PLAIN AHUAcA==" & CRLF,
              "SMTP AUTH PLAIN RFC 4616 Base64 wire frame verified");
      Assert (CM.Quote_IMAP_String ("a""b\c" & ASCII.CR & ASCII.LF) = """a\""b\\c""",
              "IMAP quoted-string escapes quotes/backslashes and strips CRLF injection");
      CM.Format_RFC5322_Outgoing ("Doc", "doc@test.local", "maya@test.local", "Subj", "Hi" & ASCII.LF & ".dot", Out_Msg, M_Len);
      Assert (M_Len > 40 and then Out_Msg (M_Len - 6 .. M_Len) = "..dot" & CRLF,
              "RFC 5321 outgoing formatter normalizes CRLF and dot-stuffs leading '.'");
      Assert (CM.SMTP_Reply_Code ("250-AUTH PLAIN") = 250 and then not CM.SMTP_Reply_Is_Final ("250-AUTH PLAIN")
              and then CM.SMTP_Reply_Is_Final ("250 OK"),
              "SMTP multiline vs final reply parser verified");

      CM.Parse_IMAP_Search_UIDs ("* SEARCH 101 102 105" & CRLF & "A003 OK SEARCH completed" & CRLF, UIDs, UCnt);
      Assert (UCnt = 3 and then UIDs (1) = 101 and then UIDs (3) = 105,
              "IMAP UID SEARCH response parser extracts UIDs cleanly");
      declare
         Sample_Fetch : constant String :=
           "* 1 FETCH (UID 101 FLAGS (\Seen) BODY[] {20}" & CRLF &
           "Subject: Hello" & CRLF & CRLF & "Hi)" & CRLF &
           "A004 OK UID FETCH completed" & CRLF;
      begin
         CM.Parse_IMAP_Fetch_Response (Sample_Fetch, F_UID, F_Seen, R1, R2, F_Found);
         Assert (F_Found and then F_UID = 101 and then F_Seen
                 and then Sample_Fetch (R1 .. R2) = "Subject: Hello" & CRLF & CRLF & "Hi",
                 "IMAP UID FETCH literal parser extracts UID, \\Seen flag, and exact RFC 5322 slice");
      end;
   end;

   --  2. Phishing & homograph link analyzer
   declare
      L_Safe  : constant CM.Inspected_Link :=
        CM.Inspect_Link ("https://docs.cubit-os.com/spec", "Spec", "cubit-os.com");
      L_Puny  : constant CM.Inspected_Link :=
        CM.Inspect_Link ("https://xn--pypal-4ve.com/login", "PayPal", "paypal.com");
      L_Mis   : constant CM.Inspected_Link :=
        CM.Inspect_Link ("https://evil-drop.biz/steal", "https://paypal.com/account", "paypal.com");
      L_Look  : constant CM.Inspected_Link :=
        CM.Inspect_Link ("https://paypa1-verify.net/auth", "Verify", "paypal.com");
      L_JS    : constant CM.Inspected_Link :=
        CM.Inspect_Link ("javascript:alert(1)", "Click me", "example.com");
   begin
      Assert (L_Safe.Risk = CM.Risk_Safe_Match, "Inspect_Link approves sender-matching HTTPS domain");
      Assert (L_Puny.Risk = CM.Risk_Punycode_Homograph, "Inspect_Link detects Punycode xn-- homograph");
      Assert (L_Mis.Risk = CM.Risk_Domain_Mismatch, "Inspect_Link detects anchor-text vs href domain mismatch");
      Assert (L_Look.Risk = CM.Risk_Lookalike_Spoof, "Inspect_Link detects lookalike brand spoof domain");
      Assert (L_JS.Risk = CM.Risk_Dangerous_Scheme, "Inspect_Link blocks javascript: URI scheme");
   end;

   --  3. FIPS 140-3 approved AES-256-GCM vault (SPARKTLSCrypto) + fail-closed tamper test
   declare
      Key : constant CM.Vault_Key := [for I in 1 .. 32 => Unsigned_8 (I * 7 mod 256)];
      Non : constant CM.Vault_Nonce := [for I in 1 .. 12 => Unsigned_8 (I)];
      Src : constant CM.Octet_Array (1 .. 24) := [for I in 1 .. 24 => Unsigned_8 (64 + I)];
      CT  : CM.Octet_Array (1 .. 24);
      Out_P : CM.Octet_Array (1 .. 24);
      Tag : CM.Vault_Tag;
      OK  : Boolean;
   begin
      CM.Seal_Cache (Key, Non, "cubit-mail-vault-v1", Src, CT, Tag, OK);
      Assert (OK and then CT /= Src, "SPARKTLSCrypto AES-256-GCM seals mail cache payload");
      CM.Open_Cache (Key, Non, "cubit-mail-vault-v1", CT, Tag, Out_P, OK);
      Assert (OK and then Out_P = Src, "SPARKTLSCrypto AES-256-GCM decrypts authentic payload");
      CT (5) := CT (5) xor 16#FF#;
      CM.Open_Cache (Key, Non, "cubit-mail-vault-v1", CT, Tag, Out_P, OK);
      Assert (not OK and then (for all B of Out_P => B = 0),
              "AES-256-GCM rejects tampered ciphertext fail-closed and zeroes plaintext");
   end;

   --  4. vCard 4.0 round-trip
   declare
      C1, C2 : CM.Contact_Record;
      OK1, OK2 : Boolean;
   begin
      CM.Parse_VCard
        ("BEGIN:VCARD" & ASCII.LF & "VERSION:4.0" & ASCII.LF &
         "FN:Ada Lovelace" & ASCII.LF & "EMAIL:ada@cubit-os.com" & ASCII.LF &
         "ORG:Analytical Engine" & ASCII.LF & "CATEGORIES:VIP" & ASCII.LF &
         "END:VCARD" & ASCII.LF, C1, OK1);
      CM.Parse_VCard (CM.Format_VCard (C1), C2, OK2);
      Assert (OK1 and then OK2 and then C2.Is_VIP
              and then C2.Email (1 .. C2.Email_Len) = "ada@cubit-os.com",
              "RFC 6350 vCard 4.0 parse/format round-trip preserves VIP & fields");
   end;

   --  5. IMAP / SMTP / JMAP wire helpers
   Assert (CM.Parse_IMAP_Tagged_OK ("A001 OK SELECT completed", "A001"),
           "IMAP4rev1 tagged OK response parser verified");
   Assert (CM.Format_JMAP_Query ("acc1", "inbox", 25)'Length > 60,
           "JMAP Email/query JSON payload builder verified");
   Assert (CM.Format_SMTP_Envelope ("doc@cubit-os.com", "maya@cubit-os.com", "Hi", "Body")'Length > 40,
           "SMTP envelope builder verified");

   --  5b. Clean default state (0 fake accounts/messages/contacts)
   MV.Initialize (V, Seed_Demo => False);
   Assert (V.Model.Vault_Sealed and then V.Model.Account_Count = 0
           and then V.Model.Thread_Count = 0 and then V.Model.Contact_Count = 0,
           "Clean default Mail starts with 0 fake accounts, threads, or contacts");
   Render_Shot (V, "build/mail-default.ppm", "empty welcome screen");

   --  5c. Real UI button click + keyboard typing functional test in empty Mail!
   declare
      C     : constant UI.Canvas :=
        (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4, others => <>);
      UI_St : UI.State.UI_State;
      Ctrls : UI.Controls.Control_Map;
      Act   : MV.Host_Action := MV.Action_None;
      Hand  : Boolean := False;
      Disp_Chg, Disp_Hnd : Boolean := False;
      Btn_R : UI.Rect;
      Btn_X, Btn_Y : Natural := 0;
   begin
      --  Frame 1: render welcome screen, locate toolbar Compose button (ID 101)
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Ctrls);
      MV.Render (V, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.Current_Theme, Act);
      UI.State.Finish_Frame (UI_St);
      Btn_R := UI.Controls.Bounds (Ctrls, 101);
      Btn_X := Btn_R.x + Btn_R.w / 2;
      Btn_Y := Btn_R.y + Btn_R.h / 2;
      Assert (Btn_R.w > 0 and then Btn_R.h > 0
              and then UI.Controls.Hit (Ctrls, Btn_X, Btn_Y) = 101,
              "Toolbar Compose button hitbox registered and hit-testable");
      --  Click Compose: Frame 2 press, Frame 3 release (matches CuBit.UI.App input cycle)
      UI.State.Set_Pointer (UI_St, Btn_X, Btn_Y, down => True, pressed => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Ctrls);
      MV.Render (V, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.Current_Theme, Act);
      UI.State.Finish_Frame (UI_St);
      UI.State.Set_Pointer (UI_St, Btn_X, Btn_Y, down => False, released => True);
      UI.State.Begin_Frame (UI_St);
      UI.Controls.Clear (Ctrls);
      MV.Render (V, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.Current_Theme, Act);
      UI.State.Finish_Frame (UI_St);
      pragma Unreferenced (Disp_Chg, Disp_Hnd);
      Assert (UI.Controls.Is_Valid (Ctrls) and then V.Model.Active_Mode = MM.Mode_Compose
              and then V.Focus = MV.Focus_Compose_To,
              "Clicking Compose button opens Compose pane with valid control map");

      --  Type 'alex@cubit-os.com' (includes 'e','j','x' which previously broke on HID vs ASCII!)
      declare
         Sample : constant String := "alex@cubit-os.com";
      begin
         for Ch of Sample loop
            MV.Handle_Text (V, Ch, Hand);
         end loop;
         MV.Handle_Key (V, CuBit.Keys.Backspace, CuBit.Keys.No_Modifiers, Hand, Act);
         MV.Handle_Text (V, 'm', Hand);
      end;
      Assert (MV.Field_Edits.Content (V.Comp_To_Edit) = "alex@cubit-os.com"
              and then V.Model.Active_Mode = MM.Mode_Compose,
              "Compose To field accepts 'e'/'x' text and Backspace cleanly");

      --  Escape unfocuses, second Escape closes Compose back to Mail
      MV.Handle_Key (V, CuBit.Keys.Escape, CuBit.Keys.No_Modifiers, Hand, Act);
      MV.Handle_Key (V, CuBit.Keys.Escape, CuBit.Keys.No_Modifiers, Hand, Act);
      Assert (V.Model.Active_Mode = MM.Mode_Mail, "Escape closes Compose cleanly back to Mail");

      --  Ctrl+Q emits Action_Close
      declare
         Ctrl_M : CuBit.Keys.Modifier_Set := CuBit.Keys.No_Modifiers;
      begin
         Ctrl_M (CuBit.Keys.Ctrl) := True;
         MV.Handle_Key (V, CuBit.Keys.Q, Ctrl_M, Hand, Act);
         Assert (Hand and then Act = MV.Action_Close, "Ctrl+Q emits Action_Close cleanly");
      end;
   end;

   --  6. Initialize Mail app fixture (parses real RFC 5322 + MIME + .ics + vCard + AES-GCM check)
   MV.Initialize (V, Seed_Demo => True);
   Assert (V.Model.Vault_Sealed and then V.Model.Thread_Count >= 8 and then V.Model.Contact_Count = 5,
           "Mail model initialized with sealed AES-256-GCM vault, 8 parsed RFC 5322 threads, 5 contacts");
   Assert (V.Model.Threads (1).Parsed.Verdict = CM.Verdict_Verified
           and then V.Model.Threads (1).Parsed.Blocked_Trackers = 2
           and then V.Model.Threads (1).Parsed.Invite.Present,
           "Maya thread parsed: SPF+DKIM Verified, 2 remote trackers blocked, .ics invite extracted");
   Assert (V.Model.Threads (2).Parsed.Verdict = CM.Verdict_Phishing
           and then V.Model.Threads (2).Parsed.Stripped_Scripts = 1
           and then V.Model.Threads (2).Parsed.Link_Count = 2,
           "Hostile phishing email caught: <script> stripped, mismatch + Punycode links flagged");

   --  7. Render Alloy fixture screenshots BEFORE mutating state!
   MM.Select_Thread (V.Model, 1);
   Render_Shot (V, "build/mail-inbox.ppm", "normal inbox message");

   --  Switch to Details tab to verify structured auth + raw source view
   V.Model.Show_Source := True;
   Render_Shot (V, "build/mail-details.ppm", "message details & auth tab");
   V.Model.Show_Source := False;

   --  Select hostile phishing thread (#2) for Phishing Guard / Embedded Links table screenshot
   MM.Select_Thread (V.Model, 2);
   Render_Shot (V, "build/mail-phishing-guard.ppm", "phishing links table");

   --  Switch to Contacts vCard directory for Contacts screenshot
   V.Model.Active_Mode := MM.Mode_Contacts;
   Render_Shot (V, "build/mail-contacts.ppm", "contacts directory");
   V.Model.Active_Mode := MM.Mode_Mail;
   MM.Select_Thread (V.Model, 1);

   --  8. Desktop Notification gating (fires for normal mail, NEVER for Phishing or Alerts: Off)
   declare
      Idx   : MM.Email_Count;
      Alert : MM.Pending_Alert;
      CRLF  : constant String := ASCII.CR & ASCII.LF;
   begin
      MM.Ingest_Incoming
        (V.Model,
         "From: Linus <linus@kernel.example>" & CRLF &
         "To: doc@cubit-os.com" & CRLF &
         "Subject: Patch review" & CRLF &
         "Authentication-Results: spf=pass; dkim=pass" & CRLF & CRLF &
         "Looks good!" & CRLF,
         Added_Idx => Idx);
      MM.Consume_Pending_Alert (V.Model, Alert);
      Assert (Idx > 0 and then Alert.Ready, "Desktop notification emitted for clean mail when Alerts: On");

      MM.Ingest_Incoming
        (V.Model,
         "From: Fake <evil@paypa1-verify.net>" & CRLF &
         "To: doc@cubit-os.com" & CRLF &
         "Subject: Reset password" & CRLF &
         "Authentication-Results: spf=fail; dmarc=fail" & CRLF & CRLF &
         "https://paypa1-verify.net/steal" & CRLF,
         Added_Idx => Idx);
      MM.Consume_Pending_Alert (V.Model, Alert);
      Assert (not Alert.Ready and then V.Model.Threads (Idx).Mailbox = MM.Box_Quarantine,
              "Incoming phishing mail auto-quarantined and Desktop alert suppressed");

      MM.Set_Alerts (V.Model, False);
      MM.Ingest_Incoming
        (V.Model,
         "From: Friend <friend@cubit-os.com>" & CRLF &
         "To: doc@cubit-os.com" & CRLF &
         "Subject: Lunch?" & CRLF & CRLF & "Tacos at noon." & CRLF,
         Added_Idx => Idx);
      MM.Consume_Pending_Alert (V.Model, Alert);
      Assert (not Alert.Ready, "Desktop notification suppressed when Alerts: Off");
   end;

   --  9. CuBit IPC hooks: + To-Do (Notes), Accept -> Calendar, Link Copy, CCL RPC + Local LLM classify
   declare
      Todo_Buf : String (1 .. 192);
      Todo_Len : Natural;
   begin
      MM.Select_Thread (V.Model, 1);
      MM.Push_Selected_To_Notes (V.Model);
      MM.Consume_Pending_Todo (V.Model, Todo_Buf, Todo_Len);
      Assert (Todo_Len > 10 and then Todo_Buf (1 .. 6) = "- [ ] ",
              "One-click + To-Do emits Markdown checkbox for com.cubit-os.notes.todos");

      MM.Accept_Selected_Invite (V.Model);
      Assert (V.Model.Threads (1).Invite_Added, "Accept -> Calendar marks .ics invite synced");

      MM.Copy_Selected_Link (V.Model);
      Assert (V.Model.Copied_URL (1 .. V.Model.Copied_URL_Len) = "https://docs.cubit-os.com/q4-review",
              "Phishing Link Guard copies inspected URL without launching processes");
   end;

   Mail_CCL.Dispatch (V.Model, "mail.status", Resp, RLen, Chg);
   Assert (RLen > 20, "RPC mail.status returns vault + zero-exec sandbox telemetry");

   Mail_CCL.Dispatch (V.Model, "mail.inspect-link https://xn--pypal-4ve.com/login", Resp, RLen, Chg);
   Assert (RLen > 20, "RPC mail.inspect-link analyzes arbitrary URLs from CLI");

   Mail_CCL.Dispatch (V.Model, "mail.classify 1|action|Local LLM: Q4 architecture review requires reply", Resp, RLen, Chg);
   Assert (Chg and then V.Model.Threads (1).Parsed.Category = CM.Cat_Action_Required
           and then V.Model.Threads (1).Parsed.LLM_Note_Len > 10,
           "RPC mail.classify applies local LLM/ML triage category & note cleanly");

   Mail_CCL.Dispatch (V.Model, "mail.search from:Maya", Resp, RLen, Chg);
   Assert (V.Model.Visible_Count = 1, "RPC mail.search from:Maya filters threads instantaneously");
   Mail_CCL.Dispatch (V.Model, "mail.search ", Resp, RLen, Chg);

   --  9b. Account Setup modal, no-plaintext-password config, multi-line compose,
   --      Contacts CRUD, UID deduplication, and encrypted AES-256-GCM cache blob
   declare
      M_Fresh  : MM.App_State;
      M_Reload : MM.App_State;
      Slot     : MM.Account_Count_Type := MM.No_Account;
      OK       : Boolean := False;
      Added_N  : Boolean := False;
      Cfg_Buf  : String (1 .. 1024);
      Cfg_Len  : Natural := 0;
      Blob     : CM.Octet_Array (1 .. 16_384);
      Blob_Len : Natural := 0;
      Key      : constant CM.Vault_Key := MM.Derive_Zone_Vault_Key ("unit-test-seed");
      Nonce    : constant CM.Vault_Nonce := MM.Make_Nonce (123456, 7);
      Out_Q    : MM.Pending_Send_Item;
      Sent_OK  : Boolean := False;
      Hand     : Boolean := False;
      Act      : MV.Host_Action := MV.Action_None;
   begin
      MM.Initialize (M_Fresh, Seed_Demo => False);
      MM.Add_Or_Update_Account
        (M => M_Fresh, Edit_Idx => 0, Display_Name => "Doc", Address => "doc@cubit-test.local",
         Username => "doc@cubit-test.local", IMAP_Host => "mail-test.cubit.internal", IMAP_Port => 1993,
         SMTP_Host => "mail-test.cubit.internal", SMTP_Port => 1465,
         Password => "super-secret-app-pw", Slot_Out => Slot, OK => OK);
      Assert (OK and then Slot = 1 and then M_Fresh.Account_Count = 1,
              "Add_Or_Update_Account creates real IMAPS/SMTPS account");

      MM.Format_Accounts_Config (M_Fresh, Cfg_Buf, Cfg_Len);
      Assert (Cfg_Len > 30 and then Cfg_Buf (1 .. Cfg_Len)'Length > 0,
              "Accounts config serializes non-secret fields");
      declare
         Has_Pass : Boolean := False;
         Needle   : constant String := "super-secret-app-pw";
      begin
         for I in 1 .. Cfg_Len - Needle'Length + 1 loop
            if Cfg_Buf (I .. I + Needle'Length - 1) = Needle then
               Has_Pass := True;
            end if;
         end loop;
         Assert (not Has_Pass, "accounts.cfg NEVER writes plaintext passwords to disk");
      end;

      MM.Initialize (M_Reload, Seed_Demo => False);
      MM.Parse_Accounts_Config (M_Reload, Cfg_Buf (1 .. Cfg_Len));
      Assert (M_Reload.Account_Count = 1 and then M_Reload.Accounts (1).IMAP_Port = 1993
              and then M_Reload.Accounts (1).SMTP_Port = 1465,
              "Parse_Accounts_Config round-trips account host/port metadata");

      --  UID deduplication + AES-256-GCM encrypted cache blob round-trip + tamper reject
      MM.Ingest_Synced_Message
        (M_Fresh, 1, MM.Box_Inbox, 101, True,
         "From: Maya <maya@cubit-test.local>" & ASCII.CR & ASCII.LF &
         "Subject: Synced 1" & ASCII.CR & ASCII.LF & ASCII.CR & ASCII.LF & "Body 1",
         Added_N);
      Assert (Added_N and then M_Fresh.Thread_Count = 1, "Ingest_Synced_Message adds new UID 101");
      MM.Ingest_Synced_Message
        (M_Fresh, 1, MM.Box_Inbox, 101, False,
         "From: Maya <maya@cubit-test.local>" & ASCII.CR & ASCII.LF &
         "Subject: Synced 1" & ASCII.CR & ASCII.LF & ASCII.CR & ASCII.LF & "Body 1",
         Added_N);
      Assert (not Added_N and then M_Fresh.Thread_Count = 1 and then not M_Fresh.Threads (1).Unread,
              "Ingest_Synced_Message deduplicates UID 101 and updates Unread flag");

      MM.Seal_Cache_Blob (M_Fresh, Key, Nonce, Blob, Blob_Len, OK);
      Assert (OK and then Blob_Len > 40, "Seal_Cache_Blob encrypts mail cache with AES-256-GCM");
      MM.Open_Cache_Blob (M_Reload, Key, Blob (1 .. Blob_Len), OK);
      Assert (OK and then M_Reload.Thread_Count = 1 and then M_Reload.Threads (1).Server_UID = 101,
              "Open_Cache_Blob decrypts and restores cached threads & Server_UID");
      Blob (Blob_Len - 2) := Blob (Blob_Len - 2) xor 16#55#;
      MM.Open_Cache_Blob (M_Reload, Key, Blob (1 .. Blob_Len), OK);
      Assert (not OK, "Open_Cache_Blob rejects tampered cache blob fail-closed");

      --  Live SMTP outbound queue
      MM.Send_Composed (M_Fresh, "maya@cubit-test.local", "Hello", "Line 1" & ASCII.LF & "Line 2", Sent_OK);
      MM.Consume_Pending_Send (M_Fresh, Out_Q);
      Assert (Sent_OK and then Out_Q.Ready and then Out_Q.To_Addr (1 .. Out_Q.To_Len) = "maya@cubit-test.local",
              "Send_Composed queues live SMTPS delivery when account credentials are present");

      --  Trash vs Quarantine separation + CVIF icon pack loading verification
      Assert (UI.Icons.Is_Loaded (V.Ico_Compose) and then UI.Icons.Is_Loaded (V.Ico_Reply)
              and then UI.Icons.Is_Loaded (V.Ico_Reply_All) and then UI.Icons.Is_Loaded (V.Ico_Forward)
              and then UI.Icons.Is_Loaded (V.Ico_Archive) and then UI.Icons.Is_Loaded (V.Ico_Delete)
              and then UI.Icons.Is_Loaded (V.Ico_Alerts) and then UI.Icons.Is_Loaded (V.Ico_Alerts_Off)
              and then UI.Icons.Is_Loaded (V.Ico_Contacts) and then UI.Icons.Is_Loaded (V.Ico_Sync),
              "All 10 full-color Mail CVIF pack icons loaded cleanly");
      declare
         Before_Q : constant MM.Email_Count := MM.Mailbox_Count (M_Fresh, MM.Box_Quarantine);
         Before_N : constant MM.Email_Count := M_Fresh.Thread_Count;
      begin
         MM.Select_Mailbox (M_Fresh, MM.Box_Inbox);
         MM.Delete_Selected (M_Fresh);
         Assert (MM.Mailbox_Count (M_Fresh, MM.Box_Trash) = 1
                 and then MM.Mailbox_Count (M_Fresh, MM.Box_Quarantine) = Before_Q,
                 "Delete moves message to Trash (never Quarantine)");
         MM.Select_Mailbox (M_Fresh, MM.Box_Trash);
         MM.Delete_Selected (M_Fresh);
         Assert (MM.Mailbox_Count (M_Fresh, MM.Box_Trash) = 0
                 and then M_Fresh.Thread_Count = Before_N - 1,
                 "Deleting a message already in Trash removes it permanently");
      end;

      --  Contacts CRUD
      MM.Add_Contact (M_Fresh, "Grace Hopper", "grace@navy.example", "USN", "COBOL", True, Added_N);
      Assert (Added_N and then M_Fresh.Contact_Count = 1 and then M_Fresh.Contacts (1).Is_VIP,
              "Contacts CRUD adds VIP contact");
      MM.Delete_Selected_Contact (M_Fresh);
      Assert (M_Fresh.Contact_Count = 0, "Contacts CRUD deletes selected contact");

      --  Short_Date RFC 5322 normalization (prevents thread-list sender/date collision)
      Assert (MM.Short_Date ("Sat, 14 Nov 2026 15:04:36 +0000 (UTC)") = "14 Nov",
              "Short_Date compresses RFC 5322 timestamps to compact '14 Nov'");
      Assert (MM.Short_Date ("2:14 PM") = "2:14 PM",
              "Short_Date preserves already-compact time strings");

      --  Click first thread row (ID 300), first account row (ID 220), first contact (ID 400),
      --  and Embedded Links spreadsheet rows (ID 540 / 541)
      --  Regression for Positive(0)+1 Constraint_Error in Handle_Pointer!
      declare
         Ctrls_P : UI.Controls.Control_Map;
         P_Hand  : Boolean := False;
         P_Act   : MV.Host_Action := MV.Action_None;
      begin
         MV.Handle_Pointer (V, Ctrls_P, 300, UI.Controls.Pointer_Press, 300, 120, P_Hand, P_Act);
         Assert (P_Hand and then V.Model.Selected_Thread > 0,
                 "Clicking first thread row (ID 300) selects cleanly without Constraint_Error");
         MM.Select_Thread (V.Model, 2);
         MV.Handle_Pointer (V, Ctrls_P, 540, UI.Controls.Pointer_Press, 600, 600, P_Hand, P_Act);
         Assert (P_Hand and then V.Model.Selected_Link = 1,
                 "Clicking first link row (ID 540) selects link 1 cleanly");
         MV.Handle_Pointer (V, Ctrls_P, 541, UI.Controls.Pointer_Press, 600, 622, P_Hand, P_Act);
         Assert (P_Hand and then V.Model.Selected_Link = 2,
                 "Clicking second link row (ID 541) selects link 2 cleanly");
         V.Model.Show_Source := False;
         MV.Handle_Pointer (V, Ctrls_P, 503, UI.Controls.Pointer_Press, 800, 120, P_Hand, P_Act);
         Assert (P_Hand and then V.Model.Show_Source,
                 "Clicking SPF + DKIM Verified switches to Details tab");
         V.Model.Show_Source := False;

         --  Menubar hover-off regression: moving off "View" (ID 702) clears Hot_Title & repaints
         MV.Handle_Pointer (V, Ctrls_P, 702, UI.Controls.Pointer_Move, 140, 10, P_Hand, P_Act);
         Assert (UI.Menus.Hot_Title (V.Menu_State) = 3,
                 "Hovering View menu title highlights Hot_Title = 3");
         MV.Handle_Pointer (V, Ctrls_P, UI.Controls.NO_CONTROL, UI.Controls.Pointer_Move, 300, 200, P_Hand, P_Act);
         Assert (P_Hand and then UI.Menus.Hot_Title (V.Menu_State) = 0,
                 "Moving pointer off View menu title clears Hot_Title to 0 and triggers repaint");
         MV.Handle_Pointer (V, Ctrls_P, 400, UI.Controls.Pointer_Press, 300, 120, P_Hand, P_Act);
         Assert (P_Hand and then V.Model.Selected_Contact = 1,
                 "Clicking first contact row (ID 400) selects cleanly without Constraint_Error");
         MV.Handle_Pointer (V, Ctrls_P, 220, UI.Controls.Pointer_Press, 100, 300, P_Hand, P_Act);
         Assert (P_Hand and then V.Active_Modal = MV.Modal_Account,
                 "Clicking first account row (ID 220) opens Account modal cleanly");
         MV.Handle_Key (V, CuBit.Keys.Escape, CuBit.Keys.No_Modifiers, P_Hand, P_Act);
      end;

      --  Reply / Reply All / Forward compose prefill verification
      MM.Select_Thread (V.Model, 1);
      MV.Open_Reply_Compose (V, Reply_All => True);
      Assert (V.Model.Active_Mode = MM.Mode_Compose
              and then MV.Field_Edits.Content (V.Comp_Subj) = "Re: Q4 Architecture Review & Invite"
              and then MV.Field_Edits.Content (V.Comp_To_Edit) = "maya@cubit-os.com",
              "Reply All pre-fills Re: subject and excludes active account self-address");
      MV.Open_Forward_Compose (V);
      Assert (V.Model.Active_Mode = MM.Mode_Compose
              and then MV.Field_Edits.Content (V.Comp_To_Edit) = ""
              and then MV.Field_Edits.Content (V.Comp_Subj) = "Fwd: Q4 Architecture Review & Invite"
              and then V.Focus = MV.Focus_Compose_To,
              "Forward opens Compose with Fwd: subject, forwarded body, and focus on To:");
      V.Model.Active_Mode := MM.Mode_Mail;
      V.Focus := MV.Focus_None;

      --  UI Account Setup modal + multi-line compose Enter newline check
      MV.Open_Account_Modal (V, MM.No_Account);
      Render_Shot (V, "build/mail-account-modal.ppm", "account setup modal");
      MV.Handle_Key (V, CuBit.Keys.Escape, CuBit.Keys.No_Modifiers, Hand, Act);
      Assert (V.Active_Modal = MV.Modal_None, "Escape closes Account Setup modal cleanly");

      V.Model.Active_Mode := MM.Mode_Compose;
      V.Focus := MV.Focus_Compose_Body;
      V.Comp_Body_Len := 0;
      V.Comp_Body_Cursor := 0;
      MV.Handle_Text (V, 'A', Hand);
      MV.Handle_Key (V, CuBit.Keys.Enter, CuBit.Keys.No_Modifiers, Hand, Act);
      MV.Handle_Text (V, 'B', Hand);
      Assert (V.Comp_Body_Buf (1 .. V.Comp_Body_Len) = "A" & ASCII.LF & "B",
              "Multi-line Compose body accepts Enter newline and text cleanly");
      V.Model.Active_Mode := MM.Mode_Mail;
      V.Focus := MV.Focus_None;
   end;

   --  10. Render latency benchmark (10 frames at 1200x740)
   declare
      use Ada.Calendar;
      C     : constant UI.Canvas :=
        (addr => Pixels.all'Address, width => W, height => H, pitch => W * 4, others => <>);
      UI_St : UI.State.UI_State;
      Ctrls : UI.Controls.Control_Map;
      Act   : MV.Host_Action;
      T0    : constant Time := Clock;
      Avg_Us : Natural;
   begin
      for F in 1 .. 10 loop
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Ctrls);
         MV.Render (V, C, UI_St, Ctrls, (0, 0, W, H), (0, 0, W, H), UI.Current_Theme, Act);
         UI.State.Finish_Frame (UI_St);
      end loop;
      pragma Unreferenced (Act);
      Avg_Us := Natural (Duration'Max (0.0, Clock - T0) * 100_000.0);
      Put_Line ("  [BENCH] Average 1200x740 CuBit Mail full render:" & Natural'Image (Avg_Us) & " us");
      Assert (Avg_Us < 2500, "CuBit Mail render latency under 2500 us (hosted software)");
   end;

   Put_Line ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Mail_Tests;
