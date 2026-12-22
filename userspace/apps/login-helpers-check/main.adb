------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  End-to-end live 4-CPU KVM check for per-protocol Login Helpers
--  (imap-login.app, smtp-login.app, http-auth.app) via CuBit.Login_Helper_Client.
--
--  @description
--  Holds ZERO Secret_Right.Read and ZERO Secret_Right.Admin. Exercises the
--  complete 4-process live wire flow over OpenSSL TLSv1.3:
--    1. Write-only Store_Operation seeds e2e/imap, e2e/smtp, e2e/http.
--    2. Plaintext Use_Operation on e2e/imap is REFUSED (Not_Granted).
--    3. IMAPS (18470): Authenticate_IMAP -> imap-login.app -> post-auth A002 NOOP.
--    4. SMTPS (18471): Authenticate_SMTP_Plain -> smtp-login.app -> post-auth NOOP.
--    5. HTTPS (18472): Authenticate_HTTP_Bearer -> http-auth.app -> 200 OK body.
--    6. Cross-protocol refusal: e2e/imap (IMAP_Login scope only) via
--       Authenticate_SMTP_Plain is REFUSED (Secret_Denied).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Deadlines;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Login_Helper_Client;
with CuBit.Login_Helper_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Secure_Zero;
with CuBit.Secrets_Protocol;
with CuBit.TLS_Protocol;
with Startup;

procedure Main is
   use ASCII;
   package H   renames CuBit.Handles;
   package LHC renames CuBit.Login_Helper_Client;
   package LHP renames CuBit.Login_Helper_Protocol;
   package SP  renames CuBit.Secrets_Protocol;
   package TP  renames CuBit.TLS_Protocol;

   use type LHP.Login_Outcome;
   use type LHC.SSH_Byte_Array;

   TLS_EP     : constant H.Endpoint := Startup.Tls;
   Secrets_EP : constant H.Endpoint := Startup.Secrets;
   Procmgr_EP : constant H.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr);

   Buf_Size : constant := 4_096;
   TLS_Buf  : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Sec_Buf  : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   TLS_OK   : Boolean := False;
   Sec_OK   : Boolean := False;
   Passed   : Boolean := True;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Deadlines.Kernel_Word
        (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + Delta_Ms)));

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if not Cond then
         Passed := False;
      end if;
      debugPrint ("login-helpers-check: " & Label &
                  (if Cond then " PASS" else " FAIL") & LF);
   end Check;

   function Store_Write_Only (Name, Val : String) return Boolean is
      Page : String (1 .. Buf_Size) with Import, Address => Sec_Buf.Base;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      Page := [others => Character'Val (0)];
      Page (1 .. Name'Length) := Name;
      Page (Name'Length + 1 .. Name'Length + Val'Length) := Val;
      Msg.tag := (label => SP.Store_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [SP.Tier_System, 0, Unsigned_64 (Name'Length), Unsigned_64 (Val'Length)];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_EP, Msg, Sec_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
      CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, Buf_Size);
      return Ending_Of (Tag) = Call_Answered and then Tag.label = SP.Reply_OK;
   end Store_Write_Only;

   function Plaintext_Use_Refused (Name : String) return Boolean is
      Page : String (1 .. Buf_Size) with Import, Address => Sec_Buf.Base;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      Page := [others => Character'Val (0)];
      Page (1 .. Name'Length) := Name;
      Msg.tag := (label => SP.Use_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [SP.Tier_System, 0, Unsigned_64 (Name'Length), 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_EP, Msg, Sec_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
      CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, Buf_Size);
      return Ending_Of (Tag) = Call_Answered and then Tag.label = SP.Reply_Error;
   end Plaintext_Use_Refused;

   procedure Open_TLS (Target : String; Channel : out Unsigned_64; OK : out Boolean) is
      Page  : String (1 .. Buf_Size) with Import, Address => TLS_Buf.Base;
      Msg   : Message := NULL_MESSAGE;
      Tag   : MessageTag;
      Start : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      Channel := 0;
      OK      := False;
      Page := [others => Character'Val (0)];
      Page (1 .. Target'Length) := Target;
      Msg.tag := (label => TP.Open_Operation, length => Unsigned_8 (Target'Length),
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0, Buf_Size, 0, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (TLS_EP, Msg, TLS_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
      if Ending_Of (Tag) /= Call_Answered or else Tag.label /= TP.Reply_OK then
         return;
      end if;
      Channel := Msg.words (0);

      --  Poll Info_Operation until WebPKI TLSv1.3 handshake completes.
      while CuBit.Monotonic.Milliseconds - Start < 8_000 loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => TP.Info_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Channel, 0, 0, 0];
         Tag := capCall (TLS_EP, Msg, Deadline_Ms (2_000));
         if Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK then
            OK := True;
            return;
         elsif Ending_Of (Tag) = Call_Answered
           and then Tag.label = TP.Reply_Error
           and then Msg.words (0) = Unsigned_64 (TP.Failure'Enum_Rep (TP.Busy))
         then
            null;
         else
            return;
         end if;
      end loop;
   end Open_TLS;

   procedure Close_TLS (Channel : Unsigned_64) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if Channel /= 0 then
         Msg.tag := (label => TP.Shut_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Channel, 0, 0, 0];
         Tag := capCall (TLS_EP, Msg, Deadline_Ms (2_000));
      end if;
   end Close_TLS;

   function TLS_Write (Channel : Unsigned_64; Data : String) return Boolean is
      Page : String (1 .. Buf_Size) with Import, Address => TLS_Buf.Base;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      Page (1 .. Data'Length) := Data;
      Msg.tag := (label => TP.Write_Operation, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Channel, 0, Unsigned_64 (Data'Length), 0];
      Tag := capCall (TLS_EP, Msg, Deadline_Ms (4_000));
      return Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK
        and then Msg.words (0) = Unsigned_64 (Data'Length);
   end TLS_Write;

   procedure TLS_Read_Some (Channel : Unsigned_64; Out_Buf : out String; Out_Len : out Natural) is
      Page  : String (1 .. Buf_Size) with Import, Address => TLS_Buf.Base;
      Msg   : Message := NULL_MESSAGE;
      Tag   : MessageTag;
      Start : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Want  : constant Natural := Natural'Min (Out_Buf'Length, Buf_Size);
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      while CuBit.Monotonic.Milliseconds - Start < 5_000 and then Out_Len < Want loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => TP.Read_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Channel, 0, Unsigned_64 (Want - Out_Len), Start + 5_000];
         Tag := capCall (TLS_EP, Msg, Deadline_Ms (5_000));
         if Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK
           and then Msg.words (0) > 0
         then
            declare
               Got : constant Natural := Natural'Min (Natural (Msg.words (0)), Want - Out_Len);
            begin
               Out_Buf (Out_Buf'First + Out_Len .. Out_Buf'First + Out_Len + Got - 1) :=
                 Page (1 .. Got);
               Out_Len := Out_Len + Got;
               if Out_Len >= 6 then
                  return;
               end if;
            end;
         elsif Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_EOF then
            return;
         else
            return;
         end if;
      end loop;
   end TLS_Read_Some;

   function Contains (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Haystack'Length < Needle'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         if Haystack (I .. I + Needle'Length - 1) = Needle then
            return True;
         end if;
      end loop;
      return False;
   end Contains;

   Chan    : Unsigned_64 := 0;
   OK      : Boolean := False;
   Outcome : LHP.Login_Outcome := LHP.Helper_Unavailable;
   Rx      : String (1 .. 512) := [others => ' '];
   Rx_Len  : Natural := 0;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Memory_Loans.Create_Mapped (1, TLS_Buf, TLS_OK);
   CuBit.Memory_Loans.Create_Mapped (1, Sec_Buf, Sec_OK);
   Check (TLS_OK and then Sec_OK, "loan buffer allocation");
   if not (TLS_OK and then Sec_OK) then
      debugPrint ("TEST: FAIL login-helpers-e2e" & LF);
      return;
   end if;

   --  1. Write-only seed of the 3 secrets (zero Read right!)
   Check (Store_Write_Only ("e2e/imap", "s3cr3t""im\ap")
          and then Store_Write_Only ("e2e/smtp", "smtp-pass-99")
          and then Store_Write_Only ("e2e/http", "b3ar3r-tok-77"),
          "write-only seed of e2e/imap, e2e/smtp, e2e/http");
   Check (Plaintext_Use_Refused ("e2e/imap"),
          "plaintext Use_Operation refused on Login_Helper-only secret");

   --  2. IMAPS end-to-end via imap-login.app
   Open_TLS ("tls-test.cubit.internal:18470", Chan, OK);
   Check (OK, "IMAPS TLSv1.3 open");
   if OK then
      LHC.Authenticate_IMAP
        (Procmgr_EP  => Procmgr_EP,
         TLS_EP      => TLS_EP,
         Connection  => LHP.Connection_ID (Chan),
         Secret_Name => "e2e/imap",
         Username    => "alice@cubit.test",
         IMAP_Tag    => "A001",
         Outcome     => Outcome);
      Check (Outcome = LHP.Authenticated, "IMAPS Authenticate_IMAP via imap-login.app");
      if Outcome = LHP.Authenticated then
         Check (TLS_Write (Chan, "A002 NOOP" & CR & LF), "IMAPS post-auth NOOP write");
         TLS_Read_Some (Chan, Rx, Rx_Len);
         Check (Contains (Rx (1 .. Rx_Len), "A002 OK NOOP completed"),
                "IMAPS post-auth A002 OK reply on returned connection");
      end if;
      Close_TLS (Chan);
   end if;

   --  3. SMTPS end-to-end via smtp-login.app
   Open_TLS ("tls-test.cubit.internal:18471", Chan, OK);
   Check (OK, "SMTPS TLSv1.3 open");
   if OK then
      LHC.Authenticate_SMTP_Plain
        (Procmgr_EP  => Procmgr_EP,
         TLS_EP      => TLS_EP,
         Connection  => LHP.Connection_ID (Chan),
         Secret_Name => "e2e/smtp",
         Username    => "alice@cubit.test",
         Outcome     => Outcome);
      Check (Outcome = LHP.Authenticated, "SMTPS Authenticate_SMTP_Plain via smtp-login.app");
      if Outcome = LHP.Authenticated then
         Check (TLS_Write (Chan, "NOOP" & CR & LF), "SMTPS post-auth NOOP write");
         TLS_Read_Some (Chan, Rx, Rx_Len);
         Check (Contains (Rx (1 .. Rx_Len), "250 OK"),
                "SMTPS post-auth 250 OK reply on returned connection");
      end if;
      Close_TLS (Chan);
   end if;

   --  4. HTTPS Bearer end-to-end via http-auth.app
   Open_TLS ("tls-test.cubit.internal:18472", Chan, OK);
   Check (OK, "HTTPS TLSv1.3 open");
   if OK then
      LHC.Authenticate_HTTP_Bearer
        (Procmgr_EP    => Procmgr_EP,
         TLS_EP        => TLS_EP,
         Connection    => LHP.Connection_ID (Chan),
         Secret_Name   => "e2e/http",
         Method        => LHP.HTTP_GET,
         Path          => "/v1/secret-check",
         Extra_Headers => "x-trace: e2e-42" & CR & LF,
         Outcome       => Outcome);
      Check (Outcome = LHP.Authenticated, "HTTPS Authenticate_HTTP_Bearer via http-auth.app");
      if Outcome = LHP.Authenticated then
         TLS_Read_Some (Chan, Rx, Rx_Len);
         declare
            Full : String (1 .. 512) := [others => ' '];
            FLen : Natural := Rx_Len;
            More : String (1 .. 512);
            MLen : Natural := 0;
         begin
            Full (1 .. Rx_Len) := Rx (1 .. Rx_Len);
            if not Contains (Full (1 .. FLen), "HTTP-AUTH-E2E-OK") then
               TLS_Read_Some (Chan, More, MLen);
               if MLen > 0 and then FLen + MLen <= Full'Length then
                  Full (FLen + 1 .. FLen + MLen) := More (1 .. MLen);
                  FLen := FLen + MLen;
               end if;
            end if;
            Check (Contains (Full (1 .. FLen), "200 OK")
                   and then Contains (Full (1 .. FLen), "HTTP-AUTH-E2E-OK"),
                   "HTTPS 200 OK + body received on returned connection");
         end;
      end if;
      Close_TLS (Chan);
   end if;

   --  5. Cross-protocol refusal: e2e/imap (IMAP_Login only) refused on smtp-login.app!
   Open_TLS ("tls-test.cubit.internal:18471", Chan, OK);
   Check (OK, "SMTPS negative-test TLSv1.3 open");
   if OK then
      LHC.Authenticate_SMTP_Plain
        (Procmgr_EP  => Procmgr_EP,
         TLS_EP      => TLS_EP,
         Connection  => LHP.Connection_ID (Chan),
         Secret_Name => "e2e/imap",
         Username    => "alice@cubit.test",
         Outcome     => Outcome);
      Check (Outcome = LHP.Secret_Denied,
             "cross-protocol e2e/imap REFUSED on smtp-login.app (Secret_Denied)");
      Close_TLS (Chan);
   end if;

   --  6. Zero-exposure SSH Ed25519 signing end-to-end via ssh-sign.app
   --     (RFC 8032 Section 7.1 TEST 1 keypair + RFC 4252 Section 7 To_Sign)
   declare
      RFC8032_Seed_Hex : constant String :=
        "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60";
      Expected_PK : constant LHC.SSH_Public_Key_Bytes :=
        [16#D7#, 16#5A#, 16#98#, 16#01#, 16#82#, 16#B1#, 16#0A#, 16#B7#,
         16#D5#, 16#4B#, 16#FE#, 16#D3#, 16#C9#, 16#64#, 16#07#, 16#3A#,
         16#0E#, 16#E1#, 16#72#, 16#F3#, 16#DA#, 16#A6#, 16#23#, 16#25#,
         16#AF#, 16#02#, 16#1A#, 16#68#, 16#F7#, 16#07#, 16#51#, 16#1A#];
      PK_Out      : LHC.SSH_Public_Key_Bytes := [others => 0];
      Sig_Out     : LHC.SSH_Signature_Bytes := [others => 0];
      To_Sign     : LHC.SSH_Byte_Array (0 .. 255) := [others => 0];
      Pos         : Natural := 0;
      Nonzero_Sig : Boolean := False;

      procedure Put_U32 (V : Unsigned_32) is
      begin
         To_Sign (Pos)     := Unsigned_8 (Shift_Right (V, 24) and 16#FF#);
         To_Sign (Pos + 1) := Unsigned_8 (Shift_Right (V, 16) and 16#FF#);
         To_Sign (Pos + 2) := Unsigned_8 (Shift_Right (V, 8) and 16#FF#);
         To_Sign (Pos + 3) := Unsigned_8 (V and 16#FF#);
         Pos := Pos + 4;
      end Put_U32;

      procedure Put_Str (S : String) is
      begin
         Put_U32 (Unsigned_32 (S'Length));
         for I in S'Range loop
            To_Sign (Pos) := Unsigned_8 (Character'Pos (S (I)));
            Pos := Pos + 1;
         end loop;
      end Put_Str;
   begin
      Check (Store_Write_Only ("e2e/ssh", RFC8032_Seed_Hex),
             "write-only seed of e2e/ssh (RFC 8032 Ed25519 key)");
      Check (Plaintext_Use_Refused ("e2e/ssh"),
             "plaintext Use_Operation refused on e2e/ssh");

      LHC.SSH_Get_Public_Key (Procmgr_EP, "e2e/ssh", PK_Out, Outcome);
      Check (Outcome = LHP.Authenticated and then PK_Out = Expected_PK,
             "SSH_Get_Public_Key via ssh-sign.app derives exact RFC 8032 public key");

      --  Build valid RFC 4252 Section 7 To_Sign for Expected_PK
      Put_U32 (32);
      for I in 0 .. 31 loop
         To_Sign (Pos) := Unsigned_8 (16#10# + I);
         Pos := Pos + 1;
      end loop;
      To_Sign (Pos) := 50; --  SSH_MSG_USERAUTH_REQUEST
      Pos := Pos + 1;
      Put_Str ("alice");
      Put_Str ("ssh-connection");
      Put_Str ("publickey");
      To_Sign (Pos) := 1;
      Pos := Pos + 1;
      Put_Str ("ssh-ed25519");
      Put_U32 (51);
      Put_Str ("ssh-ed25519");
      Put_U32 (32);
      for I in 0 .. 31 loop
         To_Sign (Pos) := Expected_PK (I);
         Pos := Pos + 1;
      end loop;

      LHC.SSH_Sign_Userauth (Procmgr_EP, "e2e/ssh", To_Sign (0 .. Pos - 1), Sig_Out, Outcome);
      for I in Sig_Out'Range loop
         if Sig_Out (I) /= 0 then
            Nonzero_Sig := True;
         end if;
      end loop;
      Check (Outcome = LHP.Authenticated and then Nonzero_Sig,
             "SSH_Sign_Userauth via ssh-sign.app signs valid RFC 4252 To_Sign");

      --  Adversarial 1: arbitrary non-RFC-4252 signing oracle attempt MUST fail!
      To_Sign (36) := 99;
      LHC.SSH_Sign_Userauth (Procmgr_EP, "e2e/ssh", To_Sign (0 .. Pos - 1), Sig_Out, Outcome);
      Check (Outcome = LHP.Protocol_Error,
             "SSH_Sign_Userauth REFUSES tampered non-RFC-4252 payload (Protocol_Error)");

      --  Adversarial 2: cross-protocol secret theft (e2e/imap is IMAP_Login ONLY!)
      LHC.SSH_Get_Public_Key (Procmgr_EP, "e2e/imap", PK_Out, Outcome);
      Check (Outcome = LHP.Secret_Denied,
             "cross-protocol e2e/imap REFUSED on ssh-sign.app (Secret_Denied)");
   end;

   CuBit.Memory_Loans.Close (TLS_Buf);
   CuBit.Memory_Loans.Close (Sec_Buf);
   debugPrint ((if Passed then "TEST: PASS login-helpers-e2e"
                else "TEST: FAIL login-helpers-e2e") & LF);
end Main;
