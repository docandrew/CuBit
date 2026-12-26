------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit IMAP Login Helper (imap-login.app, SEC-029.7).
--
--  @description
--  Single-protocol first-class CCL Login_Helper (com.cubit-os.login-helper.imap@1):
--    - ZERO filesystem, ZERO desktop/UI, ZERO outbound TLS Open, ZERO may_launch
--    - ZERO SMTP or non-IMAP protocol code in this binary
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
with IMAP_Login_Protocol;
with Login_Helper_Auth_Codec;
with Login_Helper_Session;
with Startup;

procedure Main is
   package H   renames CuBit.Handles;
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC   renames Login_Helper_Auth_Codec;
   package LHS  renames Login_Helper_Session;
   package ILP  renames IMAP_Login_Protocol;

   Procmgr_EP : constant H.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr);
   TLS_EP     : constant H.Endpoint := Startup.Tls;
   Secrets_EP : constant H.Endpoint := Startup.Secrets;

   procedure Handle_Authenticate (Caller : Process_ID; Req_Msg : Message) is
      Auth_Req   : AC.Decoded_Auth_Request;
      Sess       : LHS.Session_State;
      OK         : Boolean := False;
      Secret_Raw : AC.Secret_Buffer := [others => 0];
      Secret_Len : AC.Secret_Len_Type := 0;
      Cmd_Buf    : AC.Command_Buffer := [others => 0];
      Cmd_Len    : AC.Command_Len := 0;
      Line       : AC.Byte_Array (0 .. LHS.Max_Line_Bytes - 1) := [others => 0];
      LLen       : Natural := 0;
      Outcome    : LHP.Login_Outcome := LHP.Protocol_Error;

      procedure Cleanup_And_Reply (Res : LHP.Login_Outcome) is
      begin
         CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
         CuBit.Secure_Zero.Wipe_Span (Cmd_Buf'Address, Cmd_Buf'Length);
         CuBit.Secure_Zero.Wipe_Span (Line'Address, Line'Length);
         LHS.Finish_And_Reply (Caller, TLS_EP, Sess, Auth_Req, Res);
      end Cleanup_And_Reply;
   begin
      LHS.Receive_And_Borrow (Caller, Req_Msg, LHP.IMAP_Login, TLS_EP, Auth_Req, Sess, OK);
      if not OK then
         return;
      end if;

      --  1. Read IMAP "* OK" greeting BEFORE touching any secret.
      LHS.TLS_Read_Line (TLS_EP, Sess, Line, LLen, OK);
      if not OK or else not ILP.IMAP_Greeting_Is_OK (Line, LLen) then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  2. Fetch IMAP-pinned secret using tls.svc HMAC-SHA384 Loan Attestation Ticket.
      LHS.Fetch_Secret (Secrets_EP, Sess, Auth_Req, LHP.IMAP_Login, Secret_Raw, Secret_Len, OK);
      if not OK then
         Cleanup_And_Reply (LHP.Secret_Denied);
         return;
      end if;

      --  3. Format IMAP LOGIN command in SPARK & immediately wipe raw secret.
      ILP.Format_IMAP_Login (Auth_Req, Secret_Raw, Secret_Len, Cmd_Buf, Cmd_Len, OK);
      CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
      if not OK or else Cmd_Len = 0 then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  4. Send IMAP LOGIN command & immediately wipe Cmd_Buf.
      LHS.TLS_Write_Exact (TLS_EP, Sess, Cmd_Buf, Cmd_Len, OK);
      CuBit.Secure_Zero.Wipe_Span (Cmd_Buf'Address, Cmd_Buf'Length);
      if not OK then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  5. Read server response until matching tag (default Protocol_Error on untagged flood).
      Outcome := LHP.Protocol_Error;
      for Step in 1 .. LHS.Max_Response_Lines loop
         pragma Unreferenced (Step);
         LHS.TLS_Read_Line (TLS_EP, Sess, Line, LLen, OK);
         if not OK then
            Outcome := LHP.Protocol_Error;
            exit;
         end if;
         case ILP.Classify_IMAP_Line (Line, LLen, Auth_Req.Tag, Auth_Req.Tag_Len) is
            when ILP.IMAP_Untagged =>
               null;
            when ILP.IMAP_Tag_OK =>
               Outcome := LHP.Authenticated;
               exit;
            when ILP.IMAP_Tag_Rejected =>
               Outcome := LHP.Auth_Rejected;
               exit;
            when ILP.IMAP_Malformed =>
               Outcome := LHP.Protocol_Error;
               exit;
         end case;
      end loop;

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
         CuBit.Logging.Announce ("imap-login: started", Announced, Startup.Logstore.Value);
      end if;

      LHS.Init_Buffers (Buf_OK);
      if not Buf_OK then
         CuBit.Log.Warning ("imap-login: failed to allocate loan buffers; exiting");
         return;
      end if;

      CuBit.Interface_Client.Notify_Ready
        (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
      if not Ready_OK or else Strip_Net then
         CuBit.Log.Warning ("imap-login: Notify_Ready failed; exiting");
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
