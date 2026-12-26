------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit SMTP Login Helper (smtp-login.app, SEC-029.7).
--
--  @description
--  Single-protocol first-class CCL Login_Helper (com.cubit-os.login-helper.smtp@1):
--    - ZERO filesystem, ZERO desktop/UI, ZERO outbound TLS Open, ZERO may_launch
--    - ZERO IMAP or non-SMTP protocol code in this binary
--    - Compiled with -fstrub=all and -fzero-call-used-regs=used + CuBit.Secure_Zero
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Service;
with CuBit.Handles;
with CuBit.Handles.Services;
with CuBit.Interface_Client;
with CuBit.Log;
with CuBit.Logging;
with CuBit.Login_Helper_Protocol;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Secure_Zero;
with Login_Helper_Auth_Codec;
with Login_Helper_Session;
with SMTP_Login_Protocol;
with Startup;

procedure Main is
   package H   renames CuBit.Handles;
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC   renames Login_Helper_Auth_Codec;
   package LHS  renames Login_Helper_Session;
   package SLP  renames SMTP_Login_Protocol;

   Procmgr_EP : constant H.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr);
   TLS_EP     : constant H.Endpoint := Startup.Tls;
   Secrets_EP : constant H.Endpoint := Startup.Secrets;

   procedure Read_SMTP_Reply
     (Sess : LHS.Session_State;
      Code : out Natural;
      OK   : out Boolean)
   is
      Line       : AC.Byte_Array (0 .. LHS.Max_Line_Bytes - 1) := [others => 0];
      LLen       : Natural := 0;
      R_OK       : Boolean := False;
      Info       : SLP.SMTP_Reply_Line;
      First_Code : Natural := 0;
      Have_Code  : Boolean := False;
   begin
      Code := 0;
      OK   := False;
      for Step in 1 .. LHS.Max_Response_Lines loop
         pragma Unreferenced (Step);
         LHS.TLS_Read_Line (TLS_EP, Sess, Line, LLen, R_OK);
         if not R_OK then
            CuBit.Secure_Zero.Wipe_Span (Line'Address, Line'Length);
            return;
         end if;
         Info := SLP.Parse_SMTP_Line (Line, LLen);
         CuBit.Secure_Zero.Wipe_Span (Line'Address, Line'Length);
         if not Info.Valid then
            return;
         end if;
         --  SEC-029.7 H5: All continuation/final lines MUST carry the same code.
         if not Have_Code then
            First_Code := Info.Code;
            Have_Code  := True;
         elsif Info.Code /= First_Code then
            return;
         end if;
         if not Info.Continuation then
            Code := Info.Code;
            OK   := True;
            return;
         end if;
      end loop;
   end Read_SMTP_Reply;

   procedure Handle_Authenticate (Caller : Process_ID; Req_Msg : Message) is
      Auth_Req   : AC.Decoded_Auth_Request;
      Sess       : LHS.Session_State;
      OK         : Boolean := False;
      Secret_Raw : AC.Secret_Buffer := [others => 0];
      Secret_Len : AC.Secret_Len_Type := 0;
      Cmd_Buf    : AC.Command_Buffer := [others => 0];
      Cmd_Len    : AC.Command_Len := 0;
      SMTP_Code  : Natural := 0;
      Outcome    : LHP.Login_Outcome := LHP.Protocol_Error;

      Ehlo_Cmd   : constant AC.Byte_Array (0 .. 22) :=
        [Character'Pos ('E'), Character'Pos ('H'), Character'Pos ('L'), Character'Pos ('O'),
         Character'Pos (' '), Character'Pos ('c'), Character'Pos ('u'), Character'Pos ('b'),
         Character'Pos ('i'), Character'Pos ('t'), Character'Pos ('-'), Character'Pos ('m'),
         Character'Pos ('a'), Character'Pos ('i'), Character'Pos ('l'), Character'Pos ('.'),
         Character'Pos ('l'), Character'Pos ('o'), Character'Pos ('c'), Character'Pos ('a'),
         Character'Pos ('l'), 13, 10];

      procedure Cleanup_And_Reply (Res : LHP.Login_Outcome) is
      begin
         CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
         CuBit.Secure_Zero.Wipe_Span (Cmd_Buf'Address, Cmd_Buf'Length);
         LHS.Finish_And_Reply (Caller, TLS_EP, Sess, Auth_Req, Res);
      end Cleanup_And_Reply;
   begin
      LHS.Receive_And_Borrow (Caller, Req_Msg, LHP.SMTP_Auth_Plain, TLS_EP, Auth_Req, Sess, OK);
      if not OK then
         return;
      end if;

      --  1. Read SMTP 220 greeting & run fixed EHLO BEFORE touching any secret.
      Read_SMTP_Reply (Sess, SMTP_Code, OK);
      if not OK or else SMTP_Code /= 220 then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      LHS.TLS_Write_Exact (TLS_EP, Sess, Ehlo_Cmd, Ehlo_Cmd'Length, OK);
      if not OK then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      Read_SMTP_Reply (Sess, SMTP_Code, OK);
      if not OK or else SMTP_Code /= 250 then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  2. Fetch SMTP-pinned secret using tls.svc HMAC-SHA384 Loan Attestation Ticket.
      LHS.Fetch_Secret
        (Secrets_EP, Sess, Auth_Req, LHP.SMTP_Auth_Plain, Secret_Raw, Secret_Len, OK);
      if not OK then
         Cleanup_And_Reply (LHP.Secret_Denied);
         return;
      end if;

      --  3. Format SMTP AUTH PLAIN command in SPARK & immediately wipe raw secret.
      SLP.Format_SMTP_Auth_Plain (Auth_Req, Secret_Raw, Secret_Len, Cmd_Buf, Cmd_Len, OK);
      CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
      if not OK or else Cmd_Len = 0 then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  4. Send AUTH PLAIN command & immediately wipe Cmd_Buf.
      LHS.TLS_Write_Exact (TLS_EP, Sess, Cmd_Buf, Cmd_Len, OK);
      CuBit.Secure_Zero.Wipe_Span (Cmd_Buf'Address, Cmd_Buf'Length);
      if not OK then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  5. Verify 235 Authentication Succeeded reply.
      Read_SMTP_Reply (Sess, SMTP_Code, OK);
      if not OK then
         Outcome := LHP.Protocol_Error;
      elsif SMTP_Code = 235 then
         Outcome := LHP.Authenticated;
      else
         Outcome := LHP.Auth_Rejected;
      end if;

      Cleanup_And_Reply (Outcome);
   end Handle_Authenticate;

   procedure Init_Helper (OK : out Boolean) is
      Announced : Boolean := False;
      Strip_Net : Boolean := False;
      Ready_OK  : Boolean := False;
      Buf_OK    : Boolean := False;
   begin
      OK := False;
      if Startup.Logstore.Present then
         CuBit.Logging.Announce ("smtp-login: started", Announced, Startup.Logstore.Value);
      end if;

      LHS.Init_Buffers (Buf_OK);
      if not Buf_OK then
         CuBit.Log.Warning ("smtp-login: failed to allocate loan buffers; exiting");
         return;
      end if;

      CuBit.Interface_Client.Notify_Ready
        (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
      if not Ready_OK or else Strip_Net then
         CuBit.Log.Warning ("smtp-login: Notify_Ready failed; exiting");
         return;
      end if;

      OK := True;
   end Init_Helper;

   procedure Handle_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
   begin
      if Request.tag.label = LHP.Authenticate_Operation then
         Handle_Authenticate (From, Request);
      else
         LHS.Drain_Offered (From);
         LHS.Reply_Outcome (From, LHP.Protocol_Error);
      end if;
      --  Per_Caller ephemeral helper: exit cleanly after one login so
      --  kernel reclaims the address space and procmgr frees the slot.
      Done := True;
   end Handle_Request;

   procedure Quiesce_Helper is
   begin
      LHS.Close_Buffers;
   end Quiesce_Helper;

   package Helper_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Init                      => Init_Helper,
      Handle_Request            => Handle_Request,
      Quiesce                   => Quiesce_Helper);
begin
   Helper_Service.Run;
end Main;
