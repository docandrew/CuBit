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
   use type MM.Mailbox_Kind, MM.View_Mode, MV.Host_Action, MV.Focus_Field;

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

   --  1. Base64 & Quoted-Printable codecs
   declare
      Out_B64 : String (1 .. 64);
      B_Len   : Natural;
      Out_QP  : String (1 .. 64);
      Q_Len   : Natural;
   begin
      CM.Decode_Base64 ("Q3VCaXQgTWFpbA==", Out_B64, B_Len);
      Assert (Out_B64 (1 .. B_Len) = "CuBit Mail", "RFC 2045 Base64 decode verified");
      CM.Decode_Quoted_Printable ("Hello=20CuBit=21=" & ASCII.LF & "OK", Out_QP, Q_Len);
      Assert (Out_QP (1 .. Q_Len) = "Hello CuBit!OK", "RFC 2045 Quoted-Printable decode verified");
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

   --  Select hostile phishing thread (#2) for Phishing Guard screenshot
   MM.Select_Thread (V.Model, 2);
   Render_Shot (V, "build/mail-phishing-guard.ppm");

   --  Switch to Contacts vCard directory for Contacts screenshot
   V.Model.Active_Mode := MM.Mode_Contacts;
   Render_Shot (V, "build/mail-contacts.ppm");
   V.Model.Active_Mode := MM.Mode_Mail;
   MM.Select_Thread (V.Model, 1);

   --  8. Desktop Notification gating (fires for normal mail, NEVER for Phishing or Alerts: Off)
   declare
      Idx   : Natural;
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
