------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CuBit HTTP Auth Login Helper (http-auth.app, SEC-029.7).
--
--  @description
--  Protocol-specific first-class CCL Login_Helper (com.cubit-os.login-helper.http@1):
--    - ZERO filesystem, ZERO desktop/UI, ZERO outbound TLS Open, ZERO may_launch
--    - ZERO IMAP or SMTP protocol code in this binary
--    - Compiled with -fstrub=all and -fzero-call-used-regs=used + CuBit.Secure_Zero
--    - Borrows an untouched WebPKI-verified TLS connection (Bytes_Tx=0, Bytes_Rx=0),
--      writes a validated HTTP/1.1 request head with Host from tls.svc,
--      Connection: close, and the single injected Bearer/Basic/API-Key header,
--      scrubs all secret and head buffers, and returns the connection so the
--      caller streams only the request body and reads the HTTP response.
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
with HTTP_Auth_Protocol;
with Login_Helper_Auth_Codec;
with Login_Helper_Session;
with Startup;

procedure Main is
   package H   renames CuBit.Handles;
   package LHP renames CuBit.Login_Helper_Protocol;
   package AC   renames Login_Helper_Auth_Codec;
   package LHS  renames Login_Helper_Session;
   package HAP  renames HTTP_Auth_Protocol;

   Allowed_HTTP_Mask : constant LHP.Protocol_Mask :=
     LHP."or" (LHP."or" (LHP.Proto_Bit_HTTP_Bearer, LHP.Proto_Bit_HTTP_Basic),
               LHP.Proto_Bit_HTTP_API_Key);

   Procmgr_EP : constant H.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Procmgr);
   TLS_EP     : constant H.Endpoint := Startup.Tls;
   Secrets_EP : constant H.Endpoint := Startup.Secrets;

   procedure Handle_Authenticate (Caller : Process_ID; Req_Msg : Message) is
      Proto      : LHP.Login_Protocol := LHP.HTTP_Bearer;
      Raw_Req    : AC.Byte_Array (0 .. LHP.HTTP_Auth_Request_Bytes - 1) := [others => 0];
      HTTP_Req   : HAP.Decoded_HTTP_Request := HAP.Empty_HTTP_Request;
      Sess       : LHS.Session_State;
      OK         : Boolean := False;
      Secret_Raw : AC.Secret_Buffer := [others => 0];
      Secret_Len : AC.Secret_Len_Type := 0;
      Head_Buf   : HAP.Head_Buffer := [others => 0];
      Head_Len   : HAP.Head_Len := 0;

      procedure Cleanup_And_Reply (Res : LHP.Login_Outcome) is
      begin
         CuBit.Secure_Zero.Wipe_Span (Raw_Req'Address, Raw_Req'Length);
         CuBit.Secure_Zero.Wipe_Span (HTTP_Req'Address, HTTP_Req'Size / 8);
         CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
         CuBit.Secure_Zero.Wipe_Span (Head_Buf'Address, Head_Buf'Length);
         LHS.Finish_Session_And_Reply (Caller, TLS_EP, Sess, Res);
      end Cleanup_And_Reply;
   begin
      LHS.Receive_Raw_And_Borrow
        (Caller             => Caller,
         Req_Msg            => Req_Msg,
         Allowed_Mask       => Allowed_HTTP_Mask,
         Expected_Req_Bytes => LHP.HTTP_Auth_Request_Bytes,
         TLS_EP             => TLS_EP,
         Proto              => Proto,
         Raw_Out            => Raw_Req,
         Sess               => Sess,
         OK                 => OK);
      if not OK then
         return;
      end if;

      --  1. Decode & validate HTTP/1.1 request head in SPARK BEFORE touching any secret.
      HAP.Decode_HTTP_Auth_Request (Raw_Req, Proto, HTTP_Req, OK);
      CuBit.Secure_Zero.Wipe_Span (Raw_Req'Address, Raw_Req'Length);
      if not OK then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  2. Fetch HTTP-pinned secret using tls.svc HMAC-SHA384 Loan Attestation Ticket.
      LHS.Fetch_Secret_Named
        (Secrets_EP  => Secrets_EP,
         Sess        => Sess,
         Secret_Name => HTTP_Req.Name (1 .. HTTP_Req.Name_Len),
         Proto       => Proto,
         Secret_Raw  => Secret_Raw,
         Secret_Len  => Secret_Len,
         OK          => OK);
      if not OK then
         Cleanup_And_Reply (LHP.Secret_Denied);
         return;
      end if;

      --  3. Format complete HTTP/1.1 request head in SPARK & immediately wipe raw secret.
      HAP.Format_HTTP_Head
        (Req        => HTTP_Req,
         Peer_Host  => Sess.Peer_Host (1 .. Sess.Peer_Len),
         Peer_Port  => Unsigned_16 (Sess.Peer_Port),
         Secret     => Secret_Raw,
         Secret_Len => Secret_Len,
         Output     => Head_Buf,
         Out_Len    => Head_Len,
         OK         => OK);
      CuBit.Secure_Zero.Wipe_Span (Secret_Raw'Address, Secret_Raw'Length);
      if not OK or else Head_Len = 0 then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  4. Send authenticated HTTP/1.1 head & immediately wipe Head_Buf.
      LHS.TLS_Write_Exact (TLS_EP, Sess, Head_Buf, Head_Len, OK);
      CuBit.Secure_Zero.Wipe_Span (Head_Buf'Address, Head_Buf'Length);
      if not OK then
         Cleanup_And_Reply (LHP.Protocol_Error);
         return;
      end if;

      --  5. Return authenticated connection to caller for body upload + response read.
      Cleanup_And_Reply (LHP.Authenticated);
   end Handle_Authenticate;

   procedure Init_Helper (OK : out Boolean) is
      Announced : Boolean := False;
      Strip_Net : Boolean := False;
      Ready_OK  : Boolean := False;
      Buf_OK    : Boolean := False;
   begin
      OK := False;
      if Startup.Logstore.Present then
         CuBit.Logging.Announce ("http-auth: started", Announced, Startup.Logstore.Value);
      end if;

      LHS.Init_Buffers (Buf_OK);
      if not Buf_OK then
         CuBit.Log.Warning ("http-auth: failed to allocate loan buffers; exiting");
         return;
      end if;

      CuBit.Interface_Client.Notify_Ready
        (Procmgr_EP, As_GUI => False, Strip_Network => Strip_Net, OK => Ready_OK);
      if not Ready_OK or else Strip_Net then
         CuBit.Log.Warning ("http-auth: Notify_Ready failed; exiting");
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
