------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared hardened IPC & TLS connection-lending session runtime for
--  protocol-specific CuBit Login Helpers (SEC-029.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Deadlines;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Monotonic;
with CuBit.Secure_Zero;
with CuBit.Secrets_Protocol;
with CuBit.TLS_Protocol;

package body Login_Helper_Session is
   use CuBit.Messages;
   package HIPC renames CuBit.Handles.IPC;
   package MO   renames CuBit.Handles.Memory_Objects;
   package SP   renames CuBit.Secrets_Protocol;
   package TP   renames CuBit.TLS_Protocol;

   use type LHP.Login_Protocol;
   use type LHP.Login_Outcome;

   --  Dedicated reusable 4 KiB pages for TLS I/O and secrets.svc fetch.
   --  Scrubbed immediately after every operation.
   TLS_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Sec_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;

   function Deadline_After (Delta_Ms : Unsigned_64) return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if CuBit.Deadlines.Monotonic_Ms'Last - Now < Delta_Ms then
         return CuBit.Deadlines.Kernel_Word
           (CuBit.Deadlines.At_Monotonic (CuBit.Deadlines.Monotonic_Ms'Last));
      end if;
      return CuBit.Deadlines.Kernel_Word (CuBit.Deadlines.At_Monotonic (Now + Delta_Ms));
   end Deadline_After;

   procedure Init_Buffers (OK : out Boolean) is
      TLS_OK : Boolean := False;
      Sec_OK : Boolean := False;
   begin
      CuBit.Memory_Loans.Create_Mapped (1, TLS_Buf, TLS_OK);
      CuBit.Memory_Loans.Create_Mapped (1, Sec_Buf, Sec_OK);
      OK := TLS_OK and then Sec_OK;
      if not OK then
         if TLS_OK then
            CuBit.Memory_Loans.Close (TLS_Buf);
         end if;
         if Sec_OK then
            CuBit.Memory_Loans.Close (Sec_Buf);
         end if;
      end if;
   end Init_Buffers;

   procedure Close_Buffers is
   begin
      if CuBit.Memory_Loans.Ready (TLS_Buf) then
         CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
         CuBit.Memory_Loans.Close (TLS_Buf);
      end if;
      if CuBit.Memory_Loans.Ready (Sec_Buf) then
         CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, 4_096);
         CuBit.Memory_Loans.Close (Sec_Buf);
      end if;
   end Close_Buffers;

   procedure Drain_Offered (Client : Process_ID) is
      Got : constant HIPC.Received_Handles := HIPC.Take_Offered (Client, 4);
      Ign : HIPC.Close_Result;
      pragma Unreferenced (Ign);
   begin
      for K in 1 .. Got.Count loop
         Ign := HIPC.Close (HIPC.Carried_At (Got, K));
      end loop;
   end Drain_Offered;

   procedure Reply_Outcome (Client : Process_ID; Outcome : LHP.Login_Outcome) is
      Ans : Message := NULL_MESSAGE;
      Ign : Unsigned_64;
      pragma Unreferenced (Ign);
   begin
      Ans.tag :=
        (label    => (if Outcome = LHP.Authenticated then LHP.Reply_OK else LHP.Reply_Error),
         length   => 1,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Ans.words (0) := Unsigned_64 (LHP.Login_Outcome'Enum_Rep (Outcome));
      Ign := reply (Client, Ans);
   end Reply_Outcome;

   procedure Return_Conn
     (TLS_EP      : H.Endpoint;
      Conn_ID     : Unsigned_64;
      Disposition : LHP.Return_Disposition)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      Msg.tag :=
        (label    => TP.Return_Connection_After_Login_Operation,
         length   => 4,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words :=
        [Conn_ID,
         Unsigned_64 (LHP.Return_Disposition'Enum_Rep (Disposition)),
         0, 0];
      Tag := capCall (TLS_EP, Msg, Deadline_After (3_000));
      --  SEC-029.7 M2: Revoke peer mappings so a timed-out Return can never
      --  leave TLS_Buf aliased to a subsequent request.
      CuBit.Memory_Loans.Revoke_Peers (TLS_Buf);
   end Return_Conn;

   procedure Wipe_Session (Sess : in out Session_State) is
   begin
      CuBit.Secure_Zero.Wipe_Span (Sess.Peer_Host'Address, Sess.Peer_Host'Length);
      CuBit.Secure_Zero.Wipe_Span (Sess.Attest_DL_Raw'Address, Sess.Attest_DL_Raw'Length);
      CuBit.Secure_Zero.Wipe_Span (Sess.Attest_Nonce'Address, Sess.Attest_Nonce'Length);
      CuBit.Secure_Zero.Wipe_Span (Sess.Attest_MAC'Address, Sess.Attest_MAC'Length);
      Sess.Conn_ID          := 0;
      Sess.Owner_PID        := 0;
      Sess.Peer_Port        := 0;
      Sess.Peer_Len         := 0;
      Sess.Auth_Deadline_Ms := 0;
   end Wipe_Session;

   procedure Finish_Session_And_Reply
     (Caller  : Process_ID;
      TLS_EP  : H.Endpoint;
      Sess    : in out Session_State;
      Outcome : LHP.Login_Outcome)
   is
      Conn_ID  : constant Unsigned_64 := Sess.Conn_ID;
      Was_Borr : constant Boolean := Sess.Borrowed;
   begin
      Sess.Borrowed := False;
      Wipe_Session (Sess);
      CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, 4_096);
      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      CuBit.Memory_Loans.Revoke_Peers (Sec_Buf);
      if Was_Borr then
         Return_Conn
           (TLS_EP, Conn_ID,
            (if Outcome = LHP.Authenticated then LHP.Return_Authenticated else LHP.Close_Failed));
      else
         CuBit.Memory_Loans.Revoke_Peers (TLS_Buf);
      end if;
      Reply_Outcome (Caller, Outcome);
   end Finish_Session_And_Reply;

   procedure Finish_And_Reply
     (Caller   : Process_ID;
      TLS_EP   : H.Endpoint;
      Sess     : in out Session_State;
      Auth_Req : in out AC.Decoded_Auth_Request;
      Outcome  : LHP.Login_Outcome)
   is
   begin
      CuBit.Secure_Zero.Wipe_Span (Auth_Req'Address, Auth_Req'Size / 8);
      Finish_Session_And_Reply (Caller, TLS_EP, Sess, Outcome);
   end Finish_And_Reply;

   procedure Receive_Raw_And_Borrow
     (Caller             : Process_ID;
      Req_Msg            : Message;
      Allowed_Mask       : LHP.Protocol_Mask;
      Expected_Req_Bytes : Positive;
      TLS_EP             : H.Endpoint;
      Proto              : out LHP.Login_Protocol;
      Raw_Out            : out AC.Byte_Array;
      Sess               : out Session_State;
      OK                 : out Boolean)
   is
      Conn_ID   : constant Unsigned_64 := Req_Msg.words (0);
      Tok_W     : constant Unsigned_64 := Req_Msg.words (1);
      Proto_W   : constant Unsigned_64 := Req_Msg.words (2);
      Req_Bytes : constant Unsigned_64 := Req_Msg.words (3);
      Now_Start : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Loan      : MO.Memory := MO.No_Memory;
      Addr      : System.Address := System.Null_Address;
      Mapped    : Unsigned_64 := 0;
      Acquired  : Boolean := False;
      B_Msg     : Message := NULL_MESSAGE;
      B_Tag     : MessageTag;
   begin
      Proto   := LHP.IMAP_Login;
      Raw_Out := [others => 0];
      Sess    := (others => <>);
      OK      := False;

      Sess.Auth_Deadline_Ms :=
        (if CuBit.Deadlines.Monotonic_Ms'Last - Now_Start < IO_Timeout_Ms
         then CuBit.Deadlines.Monotonic_Ms'Last
         else Now_Start + IO_Timeout_Ms);

      if Conn_ID = 0 or else Tok_W = 0
        or else Proto_W > 255
        or else not LHP.Valid_Protocol_Byte (Unsigned_8 (Proto_W))
        or else Req_Bytes /= Unsigned_64 (Expected_Req_Bytes)
        or else Raw_Out'Length /= Expected_Req_Bytes
      then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Loan_Invalid);
         return;
      end if;

      Proto := LHP.To_Login_Protocol (Unsigned_8 (Proto_W));
      if not LHP.Protocol_Allowed_By_Mask (Allowed_Mask, Proto) then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (Caller, Req_Bytes, Writable => False, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => Acquired);
      if not Acquired then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Loan_Invalid);
         return;
      end if;
      declare
         Src : constant AC.Byte_Array (0 .. Expected_Req_Bytes - 1)
           with Import, Address => Addr;
      begin
         for I in 0 .. Expected_Req_Bytes - 1 loop
            Raw_Out (Raw_Out'First + I) := Src (I);
         end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);

      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      B_Msg := NULL_MESSAGE;
      B_Msg.tag :=
        (label    => TP.Borrow_Connection_For_Login_Operation,
         length   => 4,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      B_Msg.words := [Conn_ID, Tok_W, 4_096, To_Word (Caller)];
      B_Tag := CuBit.Memory_Loans.Call_Lending
        (TLS_EP, B_Msg, TLS_Buf, Writable => True, Deadline => Deadline_After (3_000));
      if Ending_Of (B_Tag) /= Call_Answered or else B_Tag.label /= TP.Reply_OK then
         CuBit.Secure_Zero.Wipe_Span (Raw_Out'Address, Raw_Out'Length);
         Finish_Session_And_Reply (Caller, TLS_EP, Sess, LHP.Loan_Invalid);
         return;
      end if;

      Sess.Borrowed  := True;
      Sess.Conn_ID   := Conn_ID;
      Sess.Owner_PID := B_Msg.words (0);
      Sess.Peer_Port := B_Msg.words (2);

      if Sess.Owner_PID /= To_Word (Caller)
        or else B_Msg.words (1) not in 1 .. Unsigned_64 (LHP.Maximum_Peer_Bytes)
        or else Sess.Peer_Port not in 1 .. 65_535
      then
         CuBit.Secure_Zero.Wipe_Span (Raw_Out'Address, Raw_Out'Length);
         Finish_Session_And_Reply (Caller, TLS_EP, Sess, LHP.Peer_Mismatch);
         return;
      end if;
      Sess.Peer_Len := Natural (B_Msg.words (1));

      declare
         Src : constant AC.Byte_Array (0 .. LHP.Borrow_Reply_Bytes - 1)
           with Import, Address => TLS_Buf.Base;
      begin
         for I in 1 .. Sess.Peer_Len loop
            declare
               B : constant Unsigned_8 := Src (LHP.Borrow_Off_Peer + I - 1);
            begin
               if not LHP.Valid_Peer_Byte (B) then
                  CuBit.Secure_Zero.Wipe_Span (Raw_Out'Address, Raw_Out'Length);
                  Finish_Session_And_Reply (Caller, TLS_EP, Sess, LHP.Peer_Mismatch);
                  return;
               end if;
               Sess.Peer_Host (I) := Character'Val (B);
            end;
         end loop;
         for I in 0 .. 7 loop
            Sess.Attest_DL_Raw (I) := Src (LHP.Borrow_Off_Deadline + I);
         end loop;
         for I in 0 .. LHP.Attest_Nonce_Bytes - 1 loop
            Sess.Attest_Nonce (I) := Src (LHP.Borrow_Off_Nonce + I);
         end loop;
         for I in 0 .. LHP.Attest_MAC_Bytes - 1 loop
            Sess.Attest_MAC (I) := Src (LHP.Borrow_Off_MAC + I);
         end loop;
      end;
      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      OK := True;
   end Receive_Raw_And_Borrow;

   procedure Receive_And_Borrow
     (Caller        : Process_ID;
      Req_Msg       : Message;
      Allowed_Proto : LHP.Login_Protocol;
      TLS_EP        : H.Endpoint;
      Auth_Req      : out AC.Decoded_Auth_Request;
      Sess          : out Session_State;
      OK            : out Boolean)
   is
      Conn_ID   : constant Unsigned_64 := Req_Msg.words (0);
      Tok_W     : constant Unsigned_64 := Req_Msg.words (1);
      Proto_W   : constant Unsigned_64 := Req_Msg.words (2);
      Req_Bytes : constant Unsigned_64 := Req_Msg.words (3);
      Now_Start : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Loan      : MO.Memory := MO.No_Memory;
      Addr      : System.Address := System.Null_Address;
      Mapped    : Unsigned_64 := 0;
      Acquired  : Boolean := False;
      Raw_Req   : AC.Byte_Array (0 .. LHP.Auth_Request_Bytes - 1) := [others => 0];
      Dec_OK    : Boolean := False;
      Proto     : LHP.Login_Protocol;
      B_Msg     : Message := NULL_MESSAGE;
      B_Tag     : MessageTag;
   begin
      Auth_Req := AC.Empty_Auth_Request;
      Sess := (others => <>);
      OK   := False;

      Sess.Auth_Deadline_Ms :=
        (if CuBit.Deadlines.Monotonic_Ms'Last - Now_Start < IO_Timeout_Ms
         then CuBit.Deadlines.Monotonic_Ms'Last
         else Now_Start + IO_Timeout_Ms);

      if Conn_ID = 0 or else Tok_W = 0
        or else Proto_W > 255
        or else not LHP.Valid_Protocol_Byte (Unsigned_8 (Proto_W))
        or else Req_Bytes /= Unsigned_64 (LHP.Auth_Request_Bytes)
      then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Loan_Invalid);
         return;
      end if;

      Proto := LHP.To_Login_Protocol (Unsigned_8 (Proto_W));
      --  Per-protocol isolation: reject any request for a different protocol
      --  before mapping loans or touching tls.svc/secrets.svc.
      if Proto /= Allowed_Proto then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (Caller, Req_Bytes, Writable => False, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => Acquired);
      if not Acquired then
         Drain_Offered (Caller);
         Reply_Outcome (Caller, LHP.Loan_Invalid);
         return;
      end if;
      declare
         Src : constant AC.Byte_Array (0 .. LHP.Auth_Request_Bytes - 1)
           with Import, Address => Addr;
      begin
         Raw_Req := Src;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);

      AC.Decode_Auth_Request (Raw_Req, Proto, Auth_Req, Dec_OK);
      CuBit.Secure_Zero.Wipe_Span (Raw_Req'Address, Raw_Req'Length);
      if not Dec_OK then
         Reply_Outcome (Caller, LHP.Protocol_Error);
         return;
      end if;

      --  Borrow the untouched TLS connection & read tls.svc-attested peer +
      --  HMAC-SHA384 Loan Attestation Ticket (SEC-029.7 C1 & H3).
      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      B_Msg := NULL_MESSAGE;
      B_Msg.tag :=
        (label    => TP.Borrow_Connection_For_Login_Operation,
         length   => 4,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      B_Msg.words := [Conn_ID, Tok_W, 4_096, To_Word (Caller)];
      B_Tag := CuBit.Memory_Loans.Call_Lending
        (TLS_EP, B_Msg, TLS_Buf, Writable => True, Deadline => Deadline_After (3_000));
      if Ending_Of (B_Tag) /= Call_Answered or else B_Tag.label /= TP.Reply_OK then
         Finish_And_Reply (Caller, TLS_EP, Sess, Auth_Req, LHP.Loan_Invalid);
         return;
      end if;

      Sess.Borrowed  := True;
      Sess.Conn_ID   := Conn_ID;
      Sess.Owner_PID := B_Msg.words (0);
      Sess.Peer_Port := B_Msg.words (2);

      --  SEC-029.7 M5: Fail closed if Peer_Len is out of range (never clamp!).
      if Sess.Owner_PID /= To_Word (Caller)
        or else B_Msg.words (1) not in 1 .. Unsigned_64 (LHP.Maximum_Peer_Bytes)
        or else Sess.Peer_Port not in 1 .. 65_535
      then
         Finish_And_Reply (Caller, TLS_EP, Sess, Auth_Req, LHP.Peer_Mismatch);
         return;
      end if;
      Sess.Peer_Len := Natural (B_Msg.words (1));

      declare
         Src : constant AC.Byte_Array (0 .. LHP.Borrow_Reply_Bytes - 1)
           with Import, Address => TLS_Buf.Base;
      begin
         for I in 1 .. Sess.Peer_Len loop
            declare
               B : constant Unsigned_8 := Src (LHP.Borrow_Off_Peer + I - 1);
            begin
               if not LHP.Valid_Peer_Byte (B) then
                  Finish_And_Reply (Caller, TLS_EP, Sess, Auth_Req, LHP.Peer_Mismatch);
                  return;
               end if;
               Sess.Peer_Host (I) := Character'Val (B);
            end;
         end loop;
         for I in 0 .. 7 loop
            Sess.Attest_DL_Raw (I) := Src (LHP.Borrow_Off_Deadline + I);
         end loop;
         for I in 0 .. LHP.Attest_Nonce_Bytes - 1 loop
            Sess.Attest_Nonce (I) := Src (LHP.Borrow_Off_Nonce + I);
         end loop;
         for I in 0 .. LHP.Attest_MAC_Bytes - 1 loop
            Sess.Attest_MAC (I) := Src (LHP.Borrow_Off_MAC + I);
         end loop;
      end;
      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      OK := True;
   end Receive_And_Borrow;

   procedure Fetch_Secret_Named
     (Secrets_EP  : H.Endpoint;
      Sess        : Session_State;
      Secret_Name : String;
      Proto       : LHP.Login_Protocol;
      Secret_Raw  : out AC.Secret_Buffer;
      Secret_Len  : out AC.Secret_Len_Type;
      OK          : out Boolean)
   is
      S_Msg : Message := NULL_MESSAGE;
      S_Tag : MessageTag;
   begin
      Secret_Raw := [others => 0];
      Secret_Len := 0;
      OK         := False;

      if Secret_Name'Length not in 1 .. LHP.Maximum_Secret_Name_Bytes then
         return;
      end if;

      CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, 4_096);
      declare
         Dst : AC.Byte_Array (0 .. LHP.Fetch_Request_Bytes - 1) with Import, Address => Sec_Buf.Base;
      begin
         Dst (LHP.Fetch_Off_Name_Len) := Unsigned_8 (Secret_Name'Length);
         Dst (LHP.Fetch_Off_Peer_Len) := Unsigned_8 (Sess.Peer_Len);
         for I in 1 .. Secret_Name'Length loop
            Dst (LHP.Fetch_Off_Name + I - 1) := Character'Pos (Secret_Name (Secret_Name'First + I - 1));
         end loop;
         for I in 1 .. Sess.Peer_Len loop
            Dst (LHP.Fetch_Off_Peer + I - 1) := Character'Pos (Sess.Peer_Host (I));
         end loop;
         for I in 0 .. 7 loop
            Dst (LHP.Fetch_Off_Channel_ID + I) :=
              Unsigned_8 (Shift_Right (Sess.Conn_ID, I * 8) and 16#FF#);
            Dst (LHP.Fetch_Off_Deadline + I) := Sess.Attest_DL_Raw (I);
         end loop;
         for I in 0 .. LHP.Attest_Nonce_Bytes - 1 loop
            Dst (LHP.Fetch_Off_Nonce + I) := Sess.Attest_Nonce (I);
         end loop;
         for I in 0 .. LHP.Attest_MAC_Bytes - 1 loop
            Dst (LHP.Fetch_Off_MAC + I) := Sess.Attest_MAC (I);
         end loop;
      end;

      S_Msg := NULL_MESSAGE;
      S_Msg.tag :=
        (label    => LHP.Fetch_Secret_For_Login_Operation,
         length   => 4,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      S_Msg.words :=
        [SP.Tier_Default, Sess.Owner_PID, Sess.Peer_Port,
         Unsigned_64 (LHP.Login_Protocol'Enum_Rep (Proto))];
      S_Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_EP, S_Msg, Sec_Buf, Writable => True, Deadline => Deadline_After (3_000));
      CuBit.Memory_Loans.Revoke_Peers (Sec_Buf);
      if Ending_Of (S_Tag) /= Call_Answered or else S_Tag.label /= SP.Reply_OK
        or else S_Msg.words (0) not in 1 .. Unsigned_64 (LHP.Maximum_Secret_Bytes)
      then
         CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, 4_096);
         return;
      end if;

      declare
         Len : constant AC.Secret_Len_Type := Natural (S_Msg.words (0));
         Src : AC.Byte_Array (0 .. LHP.Fetch_Reply_Off_Secret + LHP.Maximum_Secret_Bytes - 1)
           with Import, Address => Sec_Buf.Base;
         Loan_Len : constant Natural :=
           Natural (Src (LHP.Fetch_Reply_Off_Len))
           + Natural (Src (LHP.Fetch_Reply_Off_Len + 1)) * 256;
      begin
         if Loan_Len /= Len then
            CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, 4_096);
            return;
         end if;
         for I in 0 .. Len - 1 loop
            Secret_Raw (I) := Src (LHP.Fetch_Reply_Off_Secret + I);
         end loop;
         Secret_Len := Len;
      end;
      CuBit.Secure_Zero.Wipe_Span (Sec_Buf.Base, 4_096);
      OK := True;
   end Fetch_Secret_Named;

   procedure Fetch_Secret
     (Secrets_EP : H.Endpoint;
      Sess       : Session_State;
      Auth_Req   : AC.Decoded_Auth_Request;
      Proto      : LHP.Login_Protocol;
      Secret_Raw : out AC.Secret_Buffer;
      Secret_Len : out AC.Secret_Len_Type;
      OK         : out Boolean)
   is
   begin
      Fetch_Secret_Named
        (Secrets_EP  => Secrets_EP,
         Sess        => Sess,
         Secret_Name => Auth_Req.Name (1 .. Auth_Req.Name_Len),
         Proto       => Proto,
         Secret_Raw  => Secret_Raw,
         Secret_Len  => Secret_Len,
         OK          => OK);
   end Fetch_Secret;

   procedure TLS_Write_Exact
     (TLS_EP : H.Endpoint;
      Sess   : Session_State;
      Data   : AC.Byte_Array;
      Length : Positive;
      OK     : out Boolean)
   is
      Sent : Natural := 0;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      OK := False;
      if Length > 4_096 then
         return;
      end if;
      declare
         Dst : AC.Byte_Array (0 .. 4_095) with Import, Address => TLS_Buf.Base;
      begin
         for I in 0 .. Length - 1 loop
            Dst (I) := Data (Data'First + I);
         end loop;
      end;

      while Sent < Length loop
         declare
            Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         begin
            if Now >= Sess.Auth_Deadline_Ms then
               CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
               return;
            end if;
            Msg := NULL_MESSAGE;
            Msg.tag :=
              (label    => TP.Write_Operation,
               length   => 3,
               protocol => 0,
               ipc      => <>,
               reserved => 0);
            Msg.words := [Sess.Conn_ID, Unsigned_64 (Sent), Unsigned_64 (Length - Sent), 0];
            Tag := capCall
              (TLS_EP, Msg,
               CuBit.Deadlines.Kernel_Word (CuBit.Deadlines.At_Monotonic (Sess.Auth_Deadline_Ms)));
            if Ending_Of (Tag) /= Call_Answered or else Tag.label /= TP.Reply_OK
              or else Msg.words (0) = 0
              or else Msg.words (0) > Unsigned_64 (Length - Sent)
            then
               CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
               return;
            end if;
            Sent := Sent + Natural (Msg.words (0));
         end;
      end loop;

      CuBit.Secure_Zero.Wipe_Span (TLS_Buf.Base, 4_096);
      OK := True;
   end TLS_Write_Exact;

   procedure TLS_Read_Line
     (TLS_EP   : H.Endpoint;
      Sess     : Session_State;
      Line     : out AC.Byte_Array;
      Line_Len : out Natural;
      OK       : out Boolean)
   is
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      Got     : Natural := 0;
      Ch      : Unsigned_8 := 0;
      Seen_CR : Boolean := False;
   begin
      Line     := [others => 0];
      Line_Len := 0;
      OK       := False;

      while Got < Max_Line_Bytes and then Got < Line'Length loop
         declare
            Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         begin
            if Now >= Sess.Auth_Deadline_Ms then
               return;
            end if;
            Msg := NULL_MESSAGE;
            Msg.tag :=
              (label    => TP.Read_Operation,
               length   => 4,
               protocol => 0,
               ipc      => <>,
               reserved => 0);
            Msg.words := [Sess.Conn_ID, 0, 1, Sess.Auth_Deadline_Ms];
            Tag := capCall
              (TLS_EP, Msg,
               CuBit.Deadlines.Kernel_Word (CuBit.Deadlines.At_Monotonic (Sess.Auth_Deadline_Ms)));
            if Ending_Of (Tag) /= Call_Answered or else Tag.label /= TP.Reply_OK
              or else Msg.words (0) /= 1
            then
               return;
            end if;
            declare
               Src : AC.Byte_Array (0 .. 0) with Import, Address => TLS_Buf.Base;
            begin
               Ch := Src (0);
               Src (0) := 0;
            end;
            if Ch = 0 then
               return;
            elsif Seen_CR then
               if Ch /= 10 then
                  return;
               end if;
               Line_Len := Got;
               OK       := True;
               return;
            elsif Ch = 10 then
               return;
            elsif Ch = 13 then
               Seen_CR := True;
            else
               Line (Line'First + Got) := Ch;
               Got := Got + 1;
            end if;
         end;
      end loop;
   end TLS_Read_Line;

end Login_Helper_Session;
