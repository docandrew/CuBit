------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Mail_Net: async IMAPS (993) and SMTPS (465) over tls.svc
--  (SPARKTLS) on CuBit.UI.Async_Worker.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Deadlines;
with CuBit.Futex_Locks;
with CuBit.Mail;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Secrets_Protocol;
with CuBit.Secret_Egress_Protocol;
with CuBit.TLS_Protocol;
with CuBit.UI.Async_Worker;

package body Mail_Net is
   use ASCII;
   package H   renames CuBit.Handles;
   package SP  renames CuBit.Secrets_Protocol;
   package SEP renames CuBit.Secret_Egress_Protocol;
   package TP  renames CuBit.TLS_Protocol;
   package CM  renames CuBit.Mail;
   package MM  renames Mail_Model;
   use type H.Endpoint;

   LOAN_PAGES     : constant := 4;  --  16 KiB shared loan buffer for tls.svc
   LOAN_BYTES     : constant := LOAN_PAGES * 4096;
   IO_TIMEOUT_MS  : constant := 8_000;
   MAX_SYNC_BATCH : constant := 12;

   type Mail_Job is record
      Kind        : Job_Kind := Job_None;
      Account_Idx : MM.Account_Index := 1;
      Host        : String (1 .. 64) := [others => ' '];
      Host_Len    : Natural range 0 .. 64 := 0;
      Port        : MM.Port_Number := 993;
      From_Name   : String (1 .. 64) := [others => ' '];
      Name_Len    : Natural range 0 .. 64 := 0;
      From_Addr   : String (1 .. 64) := [others => ' '];
      From_Len    : Natural range 0 .. 64 := 0;
      Username    : String (1 .. 64) := [others => ' '];
      User_Len    : Natural range 0 .. 64 := 0;
      Secret_Key  : String (1 .. 64) := [others => ' '];
      Secret_Len  : Natural range 0 .. 64 := 0;
      To_Addr     : String (1 .. 128) := [others => ' '];
      To_Len      : Natural range 0 .. 128 := 0;
      Subject     : String (1 .. 160) := [others => ' '];
      Subj_Len    : Natural range 0 .. 160 := 0;
      Body_Text   : String (1 .. 2048) := [others => ' '];
      Body_Len    : Natural range 0 .. 2048 := 0;
   end record;

   Empty_Job    : constant Mail_Job := (others => <>);
   Empty_Result : constant Net_Result := (others => <>);

   --  Bounded synced-message inbox buffer drained by UI thread
   type Synced_Entry is record
      Account_Idx : MM.Account_Index := 1;
      Server_UID  : MM.IMAP_UID := 1;
      Unread      : Boolean := True;
      Raw         : String (1 .. MM.Max_Raw_Len) := [others => ' '];
      Raw_Len     : Natural range 0 .. MM.Max_Raw_Len := 0;
   end record;

   Synced_Lock  : CuBit.Futex_Locks.Mutex;
   Synced_Queue : array (1 .. MAX_SYNC_BATCH) of Synced_Entry;
   Synced_Head  : Positive range 1 .. MAX_SYNC_BATCH := 1;
   Synced_Count : Natural range 0 .. MAX_SYNC_BATCH := 0;

   TLS_EP     : H.Endpoint := H.No_Endpoint;
   Secrets_EP : H.Endpoint := H.No_Endpoint;

   function Trim_Img (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   procedure Set_Str (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Dst'Length, Src'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Set_Str;

   procedure Push_Synced
     (Account_Idx : MM.Account_Index;
      Server_UID  : MM.IMAP_UID;
      Unread      : Boolean;
      Raw         : String)
   is
   begin
      CuBit.Futex_Locks.Lock (Synced_Lock);
      if Synced_Count < MAX_SYNC_BATCH then
         declare
            Slot : constant Positive :=
              ((Synced_Head - 1 + Synced_Count) mod MAX_SYNC_BATCH) + 1;
         begin
            Synced_Queue (Slot).Account_Idx := Account_Idx;
            Synced_Queue (Slot).Server_UID := Server_UID;
            Synced_Queue (Slot).Unread := Unread;
            Set_Str (Synced_Queue (Slot).Raw, Synced_Queue (Slot).Raw_Len, Raw);
            Synced_Count := Synced_Count + 1;
         end;
      end if;
      CuBit.Futex_Locks.Unlock (Synced_Lock);
   end Push_Synced;

   ---------------------------------------------------------------------------
   --  Reusable TLS channel wrapper over tls.svc (SPARKTLS)
   ---------------------------------------------------------------------------
   type TLS_Conn is record
      Open     : Boolean := False;
      Channel  : Unsigned_64 := 0;
      Loan     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Rx_Buf   : String (1 .. 16_384) := [others => ' '];
      Rx_Pos   : Natural := 1;
      Rx_Len   : Natural := 0;
      Last_Err : String (1 .. 64) := [others => ' '];
      Err_Len  : Natural range 0 .. 64 := 0;
   end record;

   procedure Fail_Conn (C : in out TLS_Conn; Msg : String) is
   begin
      Set_Str (C.Last_Err, C.Err_Len, Msg);
   end Fail_Conn;

   function Failure_Label (Code_Word : Unsigned_64) return String is
   begin
      for F in TP.Failure loop
         if Unsigned_64 (TP.Failure'Enum_Rep (F)) = Code_Word then
            return TP.Name (F);
         end if;
      end loop;
      return "tls error";
   end Failure_Label;

   procedure Open_TLS (C : in out TLS_Conn; Host : String; Port : MM.Port_Number; OK : out Boolean) is
      Target   : constant String := Host & ":" & Trim_Img (Natural (Port));
      Loan_OK  : Boolean := False;
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      Deadline : constant Unsigned_64 :=
        CuBit.Deadlines.Kernel_Word
          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + IO_TIMEOUT_MS));
   begin
      OK := False;
      C.Open := False;
      C.Rx_Pos := 1;
      C.Rx_Len := 0;
      C.Err_Len := 0;

      if TLS_EP = H.No_Endpoint then
         Fail_Conn (C, "tls.svc unavailable");
         return;
      end if;
      if Target'Length = 0 or else Target'Length > 128 then
         Fail_Conn (C, "invalid host:port");
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (LOAN_PAGES, C.Loan, Loan_OK);
      if not Loan_OK then
         Fail_Conn (C, "memory loan failed");
         return;
      end if;

      declare
         Bytes : array (0 .. Target'Length - 1) of Unsigned_8
           with Import, Address => C.Loan.Base;
      begin
         for I in 0 .. Target'Length - 1 loop
            Bytes (I) := Unsigned_8 (Character'Pos (Target (Target'First + I)));
         end loop;
      end;

      Msg.tag := (label => TP.Open_Operation, length => Unsigned_8 (Target'Length),
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := 0;
      Msg.words (1) := Unsigned_64 (LOAN_BYTES);
      Msg.words (3) := 0;
      Tag := CuBit.Memory_Loans.Call_Lending
        (TLS_EP, Msg, C.Loan, Writable => True, Deadline => Deadline);
      if Tag.label /= TP.Reply_OK then
         if Tag.label = TP.Reply_Error then
            Fail_Conn (C, "TLS open: " & Failure_Label (Msg.words (0)));
         else
            Fail_Conn (C, "TLS handshake timeout");
         end if;
         CuBit.Memory_Loans.Close (C.Loan);
         return;
      end if;

      C.Channel := Msg.words (0);
      C.Open := True;
      OK := True;
   end Open_TLS;

   procedure Close_TLS (C : in out TLS_Conn) is
   begin
      if C.Open and then TLS_EP /= H.No_Endpoint then
         declare
            Msg : Message := NULL_MESSAGE;
            Ign : MessageTag;
            DL  : constant Unsigned_64 :=
              CuBit.Deadlines.Kernel_Word
                (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 300));
         begin
            Msg.tag := (label => TP.Shut_Operation, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := C.Channel;
            Ign := capCall (TLS_EP, Msg, DL);
            pragma Unreferenced (Ign);
         end;
         C.Open := False;
      end if;
      if CuBit.Memory_Loans.Ready (C.Loan) then
         CuBit.Memory_Loans.Close (C.Loan);
      end if;
   end Close_TLS;

   procedure Write_All (C : in out TLS_Conn; Data : String; OK : out Boolean) is
      Sent : Natural := 0;
   begin
      OK := False;
      if not C.Open then
         return;
      end if;
      while Sent < Data'Length loop
         declare
            Chunk : constant Natural := Natural'Min (Data'Length - Sent, LOAN_BYTES);
            Msg   : Message := NULL_MESSAGE;
            Tag   : MessageTag;
            DL    : constant Unsigned_64 :=
              CuBit.Deadlines.Kernel_Word
                (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + IO_TIMEOUT_MS));
         begin
            declare
               Buf : array (0 .. Chunk - 1) of Unsigned_8
                 with Import, Address => C.Loan.Base;
            begin
               for I in 0 .. Chunk - 1 loop
                  Buf (I) := Unsigned_8 (Character'Pos (Data (Data'First + Sent + I)));
               end loop;
            end;
            Msg.tag := (label => TP.Write_Operation, length => 3,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := C.Channel;
            Msg.words (1) := 0;
            Msg.words (2) := Unsigned_64 (Chunk);
            Tag := capCall (TLS_EP, Msg, DL);
            if Tag.label /= TP.Reply_OK then
               Fail_Conn (C, "TLS write failed");
               return;
            end if;
            declare
               Accepted : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Chunk)));
            begin
               if Accepted = 0 then
                  Fail_Conn (C, "TLS write stalled");
                  return;
               end if;
               Sent := Sent + Accepted;
            end;
         end;
      end loop;
      OK := True;
   end Write_All;

   --  SEC-029.2: Push-only delegated authentication via secrets.svc -> tls.svc.
   --  mail.app sends ONLY the secret name, pinned peer/port, and non-secret
   --  protocol framing; secrets.svc unseals and pushes directly into tls.svc.
   procedure Delegate_TLS_Auth
     (C            : in out TLS_Conn;
      Secret_Name  : String;
      Peer         : String;
      Port         : MM.Port_Number;
      Mode         : SEP.Framing_Mode;
      Prefix       : String;
      Inner_Prefix : String;
      Suffix       : String;
      OK           : out Boolean)
   is
      Loan    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Loan_OK : Boolean := False;
      Msg     : Message := NULL_MESSAGE;
      Tag     : MessageTag;
      DL      : constant Unsigned_64 :=
        CuBit.Deadlines.Kernel_Word
          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + IO_TIMEOUT_MS));

      function To_Lower (Ch : Character) return Unsigned_8 is
        (if Ch in 'A' .. 'Z'
         then Unsigned_8 (Character'Pos (Ch) + 32)
         else Unsigned_8 (Character'Pos (Ch)));
   begin
      OK := False;
      if not C.Open
        or else Secrets_EP = H.No_Endpoint
        or else Secret_Name'Length not in 1 .. SP.Maximum_Name_Bytes
        or else Peer'Length not in 1 .. SP.Maximum_Peer_Bytes
        or else Prefix'Length > SEP.Maximum_Prefix_Bytes
        or else Inner_Prefix'Length > SEP.Maximum_Inner_Prefix_Bytes
        or else Suffix'Length > SEP.Maximum_Suffix_Bytes
      then
         Fail_Conn (C, "delegated auth unavailable or malformed");
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         Fail_Conn (C, "delegated auth loan failed");
         return;
      end if;

      declare
         Buf : array (0 .. 4_095) of Unsigned_8 with Import, Address => Loan.Base;
         P16 : constant Unsigned_16 := Unsigned_16 (Port);
         PL  : constant Unsigned_16 := Unsigned_16 (Prefix'Length);
         IL  : constant Unsigned_16 := Unsigned_16 (Inner_Prefix'Length);
      begin
         Buf := [others => 0];
         Buf (0) := Unsigned_8 (P16 and 16#FF#);
         Buf (1) := Unsigned_8 (Shift_Right (P16, 8) and 16#FF#);
         Buf (2) := Unsigned_8 (SEP.Framing_Mode'Enum_Rep (Mode));
         Buf (3) := Unsigned_8 (Secret_Name'Length);
         Buf (4) := Unsigned_8 (Peer'Length);
         Buf (5) := Unsigned_8 (Suffix'Length);
         Buf (6) := Unsigned_8 (PL and 16#FF#);
         Buf (7) := Unsigned_8 (Shift_Right (PL, 8) and 16#FF#);
         Buf (8) := Unsigned_8 (IL and 16#FF#);
         Buf (9) := Unsigned_8 (Shift_Right (IL, 8) and 16#FF#);

         for I in 0 .. Secret_Name'Length - 1 loop
            Buf (SP.Del_Off_Name + I) :=
              Unsigned_8 (Character'Pos (Secret_Name (Secret_Name'First + I)));
         end loop;
         for I in 0 .. Peer'Length - 1 loop
            Buf (SP.Del_Off_Peer + I) := To_Lower (Peer (Peer'First + I));
         end loop;
         for I in 0 .. Prefix'Length - 1 loop
            Buf (SP.Del_Off_Prefix + I) :=
              Unsigned_8 (Character'Pos (Prefix (Prefix'First + I)));
         end loop;
         for I in 0 .. Inner_Prefix'Length - 1 loop
            Buf (SP.Del_Off_Inner_Prefix + I) :=
              Unsigned_8 (Character'Pos (Inner_Prefix (Inner_Prefix'First + I)));
         end loop;
         for I in 0 .. Suffix'Length - 1 loop
            Buf (SP.Del_Off_Suffix + I) :=
              Unsigned_8 (Character'Pos (Suffix (Suffix'First + I)));
         end loop;
      end;

      Msg.tag := (label => SP.Delegate_Egress_Operation, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [0, Unsigned_64 (TP.Service_Role), C.Channel, Unsigned_64 (SP.Delegate_Request_Bytes)];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_EP, Msg, Loan, Writable => False, Deadline => DL);
      CuBit.Memory_Loans.Close (Loan);

      if Ending_Of (Tag) /= Call_Answered or else Tag.label /= SP.Reply_OK then
         Fail_Conn (C, "delegated secret auth refused");
         return;
      end if;
      OK := True;
   end Delegate_TLS_Auth;

   procedure Fill_Rx (C : in out TLS_Conn; Got_Data : out Boolean) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      DL  : constant Unsigned_64 :=
        CuBit.Deadlines.Kernel_Word
          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + IO_TIMEOUT_MS));
   begin
      Got_Data := False;
      if not C.Open then
         return;
      end if;
      --  Compact remaining unread bytes to front of Rx_Buf
      if C.Rx_Pos > 1 then
         if C.Rx_Pos <= C.Rx_Len then
            declare
               Rem_N : constant Natural := C.Rx_Len - C.Rx_Pos + 1;
            begin
               C.Rx_Buf (1 .. Rem_N) := C.Rx_Buf (C.Rx_Pos .. C.Rx_Len);
               C.Rx_Pos := 1;
               C.Rx_Len := Rem_N;
            end;
         else
            C.Rx_Pos := 1;
            C.Rx_Len := 0;
         end if;
      end if;

      declare
         Room : constant Natural := C.Rx_Buf'Length - C.Rx_Len;
         Ask  : constant Natural := Natural'Min (Room, LOAN_BYTES);
      begin
         if Ask = 0 then
            return;
         end if;
         Msg.tag := (label => TP.Read_Operation, length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := C.Channel;
         Msg.words (1) := 0;
         Msg.words (2) := Unsigned_64 (Ask);
         Msg.words (3) := CuBit.Monotonic.Milliseconds + IO_TIMEOUT_MS;
         Tag := capCall (TLS_EP, Msg, DL);
         if Tag.label /= TP.Reply_OK then
            return;
         end if;
         declare
            N : constant Natural := Natural'Min (Natural (Msg.words (0)), Ask);
         begin
            if N > 0 then
               declare
                  Src : String (1 .. N) with Import, Address => C.Loan.Base;
               begin
                  C.Rx_Buf (C.Rx_Len + 1 .. C.Rx_Len + N) := Src;
                  C.Rx_Len := C.Rx_Len + N;
                  Got_Data := True;
               end;
            end if;
         end;
      end;
   end Fill_Rx;

   procedure Read_Line (C : in out TLS_Conn; Line : out String; Len : out Natural; OK : out Boolean) is
      Got : Boolean := False;
   begin
      Line := [others => ' '];
      Len := 0;
      OK := False;
      loop
         for I in C.Rx_Pos .. C.Rx_Len loop
            if C.Rx_Buf (I) = LF then
               declare
                  End_Idx : constant Natural :=
                    (if I > C.Rx_Pos and then C.Rx_Buf (I - 1) = CR then I - 2 else I - 1);
               begin
                  if End_Idx >= C.Rx_Pos then
                     Set_Str (Line, Len, C.Rx_Buf (C.Rx_Pos .. End_Idx));
                  end if;
                  C.Rx_Pos := I + 1;
                  OK := True;
                  return;
               end;
            end if;
         end loop;
         Fill_Rx (C, Got);
         exit when not Got;
      end loop;
   end Read_Line;

   --  Read all lines/bytes of an IMAP command response until tagged OK/NO/BAD.
   procedure Read_IMAP_Response
     (C       : in out TLS_Conn;
      Tag_Str : String;
      Out_Buf : out String;
      Out_Len : out Natural;
      Tag_OK  : out Boolean)
   is
      Line : String (1 .. 2048);
      LLen : Natural := 0;
      Got  : Boolean := False;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      Tag_OK := False;
      for Iter in 1 .. 1024 loop
         pragma Unreferenced (Iter);
         Read_Line (C, Line, LLen, Got);
         exit when not Got;
         declare
            Room : constant Natural := Out_Buf'Length - Out_Len;
            Take : constant Natural := Natural'Min (Room, LLen);
         begin
            if Take > 0 then
               Out_Buf (Out_Buf'First + Out_Len .. Out_Buf'First + Out_Len + Take - 1) :=
                 Line (1 .. Take);
               Out_Len := Out_Len + Take;
            end if;
            if Out_Len + 2 <= Out_Buf'Length then
               Out_Buf (Out_Buf'First + Out_Len) := CR;
               Out_Buf (Out_Buf'First + Out_Len + 1) := LF;
               Out_Len := Out_Len + 2;
            end if;
         end;
         if CM.Parse_IMAP_Tagged_Done (Line (1 .. LLen), Tag_Str) then
            Tag_OK := CM.Parse_IMAP_Tagged_OK (Line (1 .. LLen), Tag_Str);
            return;
         end if;
      end loop;
   end Read_IMAP_Response;

   procedure Read_SMTP_Reply (C : in out TLS_Conn; Code : out Natural; OK : out Boolean) is
      Line : String (1 .. 512);
      LLen : Natural := 0;
      Got  : Boolean := False;
   begin
      Code := 0;
      OK := False;
      for Iter in 1 .. 32 loop
         pragma Unreferenced (Iter);
         Read_Line (C, Line, LLen, Got);
         exit when not Got;
         Code := CM.SMTP_Reply_Code (Line (1 .. LLen));
         if CM.SMTP_Reply_Is_Final (Line (1 .. LLen)) then
            OK := True;
            return;
         end if;
      end loop;
   end Read_SMTP_Reply;

   ---------------------------------------------------------------------------
   --  IMAP Sync & SMTP Send Execution
   ---------------------------------------------------------------------------
   procedure Run_IMAP_Sync (Job : Mail_Job; Res : out Net_Result) is
      Conn     : TLS_Conn;
      OK       : Boolean := False;
      Line     : String (1 .. 512);
      LLen     : Natural := 0;
      Resp     : String (1 .. 16_384);
      RLen     : Natural := 0;
      Exists_N : Natural := 0;
      Fetched  : Natural := 0;
   begin
      Res := (Kind => Job_Sync_Inbox, Account_Idx => Job.Account_Idx, others => <>);

      Open_TLS (Conn, Job.Host (1 .. Job.Host_Len), Job.Port, OK);
      if not OK then
         Set_Str (Res.Summary, Res.Summary_Len, Conn.Last_Err (1 .. Conn.Err_Len));
         return;
      end if;

      --  1. Banner
      Read_Line (Conn, Line, LLen, OK);
      if not OK then
         Set_Str (Res.Summary, Res.Summary_Len, "IMAPS server closed before greeting");
         Close_TLS (Conn);
         return;
      end if;

      --  2. LOGIN (SEC-029.2 / Wave 4: structured Template_IMAP_Login via secrets.svc -> tls.svc)
      Delegate_TLS_Auth
        (C            => Conn,
         Secret_Name  => Job.Secret_Key (1 .. Job.Secret_Len),
         Peer         => Job.Host (1 .. Job.Host_Len),
         Port         => Job.Port,
         Mode         => SEP.Template_IMAP_Login,
         Prefix       => "A001",
         Inner_Prefix => Job.Username (1 .. Job.User_Len),
         Suffix       => CR & LF,
         OK           => OK);
      if not OK then
         Set_Str (Res.Summary, Res.Summary_Len, "IMAPS delegated auth failed");
         Close_TLS (Conn);
         return;
      end if;
      Read_IMAP_Response (Conn, "A001", Resp, RLen, OK);
      if not OK then
         Set_Str (Res.Summary, Res.Summary_Len, "IMAPS authentication rejected");
         Close_TLS (Conn);
         return;
      end if;

      --  3. SELECT INBOX (read-only peek via BODY.PEEK[]<0.8192> below)
      Write_All (Conn, CM.Format_IMAP_Command ("A002", "SELECT", "INBOX"), OK);
      if OK then
         Read_IMAP_Response (Conn, "A002", Resp, RLen, OK);
      end if;
      if not OK then
         Set_Str (Res.Summary, Res.Summary_Len, "IMAPS SELECT INBOX failed");
         Close_TLS (Conn);
         return;
      end if;

      Exists_N := CM.Parse_IMAP_Exists (Resp (1 .. RLen));

      --  4. Fetch the newest MAX_SYNC_BATCH messages directly by sequence number.
      --     For each message, fetch ONLY the essential RFC 5322 headers first
      --     (skipping Gmail's huge Received/ARC-Seal/DKIM-Signature blocks so
      --     From/Subject/Date are NEVER truncated!) and then BODY.PEEK[TEXT]<0.3200>.
      --     BODY.PEEK never alters \Seen flags on the server.
      if Exists_N > 0 then
         declare
            Start_Seq : constant Positive :=
              (if Exists_N > MAX_SYNC_BATCH then Exists_N - MAX_SYNC_BATCH + 1 else 1);
            Hdr_Fields : constant String :=
              "(FROM TO REPLY-TO SUBJECT DATE AUTHENTICATION-RESULTS CONTENT-TYPE CONTENT-TRANSFER-ENCODING)";
            Combined : String (1 .. MM.Max_Raw_Len);
            Comb_Len : Natural := 0;
         begin
            for Seq in reverse Start_Seq .. Exists_N loop
               declare
                  Tag_H  : constant String := "H" & Trim_Img (Seq);
                  Tag_B  : constant String := "B" & Trim_Img (Seq);
                  Cmd_H  : constant String :=
                    CM.Format_IMAP_Command
                      (Tag_H, "FETCH",
                       Trim_Img (Seq) & " (UID FLAGS BODY.PEEK[HEADER.FIELDS " & Hdr_Fields & "])");
                  Cmd_B  : constant String :=
                    CM.Format_IMAP_Command
                      (Tag_B, "FETCH",
                       Trim_Img (Seq) & " (BODY.PEEK[TEXT]<0.3200>)");
                  UID_V  : Natural := 0;
                  Seen   : Boolean := False;
                  H1, H2 : Natural := 0;
                  B1, B2 : Natural := 0;
                  Ign_U  : Natural := 0;
                  Ign_S  : Boolean := False;
                  H_Fnd  : Boolean := False;
                  B_Fnd  : Boolean := False;
                  F_OK   : Boolean := False;
               begin
                  Write_All (Conn, Cmd_H, F_OK);
                  exit when not F_OK;
                  Read_IMAP_Response (Conn, Tag_H, Resp, RLen, F_OK);
                  if F_OK and then RLen > 0 then
                     CM.Parse_IMAP_Fetch_Response (Resp (1 .. RLen), UID_V, Seen, H1, H2, H_Fnd);
                     if H_Fnd and then H2 >= H1 then
                        --  Strip trailing blank lines from headers, then add exact CRLF+CRLF separator
                        while H2 >= H1 and then Resp (H2) in CR | LF loop
                           H2 := H2 - 1;
                        end loop;
                        Combined := [others => ' '];
                        Comb_Len := 0;
                        declare
                           HLen : constant Natural := Natural'Min (H2 - H1 + 1, 1200);
                        begin
                           if HLen > 0 then
                              Combined (1 .. HLen) := Resp (H1 .. H1 + HLen - 1);
                              Comb_Len := HLen;
                           end if;
                        end;
                        if Comb_Len + 4 <= Combined'Length then
                           Combined (Comb_Len + 1 .. Comb_Len + 4) := CR & LF & CR & LF;
                           Comb_Len := Comb_Len + 4;
                        end if;

                        --  Now fetch bounded body text (<0.3200>)
                        Write_All (Conn, Cmd_B, F_OK);
                        if F_OK then
                           Read_IMAP_Response (Conn, Tag_B, Resp, RLen, F_OK);
                           if F_OK and then RLen > 0 then
                              CM.Parse_IMAP_Fetch_Response (Resp (1 .. RLen), Ign_U, Ign_S, B1, B2, B_Fnd);
                              pragma Unreferenced (Ign_U, Ign_S);
                              if B_Fnd and then B2 >= B1 then
                                 declare
                                    Room : constant Natural := Combined'Length - Comb_Len;
                                    BLen : constant Natural := Natural'Min (B2 - B1 + 1, Room);
                                 begin
                                    if BLen > 0 then
                                       Combined (Comb_Len + 1 .. Comb_Len + BLen) := Resp (B1 .. B1 + BLen - 1);
                                       Comb_Len := Comb_Len + BLen;
                                    end if;
                                 end;
                              end if;
                           end if;
                        end if;

                        Push_Synced
                          (Account_Idx => Job.Account_Idx,
                           Server_UID  => MM.IMAP_UID (if UID_V > 0 then UID_V else Seq),
                           Unread      => not Seen,
                           Raw         => Combined (1 .. Comb_Len));
                        Fetched := Fetched + 1;
                     end if;
                  end if;
               end;
            end loop;
         end;
      end if;

      --  5. LOGOUT
      Write_All (Conn, CM.Format_IMAP_Command ("A999", "LOGOUT", ""), OK);
      Close_TLS (Conn);

      Res.OK := True;
      Res.Fetched := Fetched;
      Set_Str (Res.Summary, Res.Summary_Len,
               "Synced " & Trim_Img (Fetched) & " message(s)");
   end Run_IMAP_Sync;

   procedure Run_SMTP_Send (Job : Mail_Job; Res : out Net_Result) is
      Conn : TLS_Conn;
      OK   : Boolean := False;
      Code : Natural := 0;
      Body_Buf : String (1 .. 3072);
      Body_Len : Natural := 0;
   begin
      Res := (Kind => Job_Send_SMTP, Account_Idx => Job.Account_Idx, others => <>);

      Open_TLS (Conn, Job.Host (1 .. Job.Host_Len), Job.Port, OK);
      if not OK then
         Set_Str (Res.Summary, Res.Summary_Len, Conn.Last_Err (1 .. Conn.Err_Len));
         return;
      end if;

      --  1. 220 Greeting
      Read_SMTP_Reply (Conn, Code, OK);
      if not OK or else Code /= 220 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS server greeting failed");
         Close_TLS (Conn);
         return;
      end if;

      --  2. EHLO
      Write_All (Conn, "EHLO cubit-mail.local" & CR & LF, OK);
      if OK then Read_SMTP_Reply (Conn, Code, OK); end if;
      if not OK or else Code /= 250 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS EHLO rejected");
         Close_TLS (Conn);
         return;
      end if;

      --  3. AUTH PLAIN (SEC-029.2 / Wave 4: structured Template_SMTP_Auth_Plain via secrets.svc -> tls.svc)
      Delegate_TLS_Auth
        (C            => Conn,
         Secret_Name  => Job.Secret_Key (1 .. Job.Secret_Len),
         Peer         => Job.Host (1 .. Job.Host_Len),
         Port         => Job.Port,
         Mode         => SEP.Template_SMTP_Auth_Plain,
         Prefix       => "",
         Inner_Prefix => Job.Username (1 .. Job.User_Len),
         Suffix       => CR & LF,
         OK           => OK);
      if OK then Read_SMTP_Reply (Conn, Code, OK); end if;
      if not OK or else Code /= 235 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS authentication rejected");
         Close_TLS (Conn);
         return;
      end if;

      --  4. MAIL FROM
      Write_All (Conn, "MAIL FROM:<" & Job.From_Addr (1 .. Job.From_Len) & ">" & CR & LF, OK);
      if OK then Read_SMTP_Reply (Conn, Code, OK); end if;
      if not OK or else Code /= 250 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS MAIL FROM rejected");
         Close_TLS (Conn);
         return;
      end if;

      --  5. RCPT TO
      Write_All (Conn, "RCPT TO:<" & Job.To_Addr (1 .. Job.To_Len) & ">" & CR & LF, OK);
      if OK then Read_SMTP_Reply (Conn, Code, OK); end if;
      if not OK or else Code not in 250 | 251 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS RCPT TO rejected");
         Close_TLS (Conn);
         return;
      end if;

      --  6. DATA
      Write_All (Conn, "DATA" & CR & LF, OK);
      if OK then Read_SMTP_Reply (Conn, Code, OK); end if;
      if not OK or else Code /= 354 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS DATA rejected");
         Close_TLS (Conn);
         return;
      end if;

      CM.Format_RFC5322_Outgoing
        (From_Name => Job.From_Name (1 .. Job.Name_Len),
         From_Addr => Job.From_Addr (1 .. Job.From_Len),
         To_Addr   => Job.To_Addr (1 .. Job.To_Len),
         Subject   => Job.Subject (1 .. Job.Subj_Len),
         Body_Text => Job.Body_Text (1 .. Job.Body_Len),
         Output    => Body_Buf,
         Out_Len   => Body_Len);
      Write_All (Conn, Body_Buf (1 .. Body_Len) & "." & CR & LF, OK);
      if OK then Read_SMTP_Reply (Conn, Code, OK); end if;
      if not OK or else Code /= 250 then
         Set_Str (Res.Summary, Res.Summary_Len, "SMTPS delivery rejected");
         Close_TLS (Conn);
         return;
      end if;

      Write_All (Conn, "QUIT" & CR & LF, OK);
      Close_TLS (Conn);

      Res.OK := True;
      Set_Str (Res.Summary, Res.Summary_Len,
               "Sent to " & Job.To_Addr (1 .. Job.To_Len));
   end Run_SMTP_Send;

   procedure Execute_Job (Job : Mail_Job; Result : out Net_Result) is
   begin
      case Job.Kind is
         when Job_Sync_Inbox =>
            Run_IMAP_Sync (Job, Result);
         when Job_Send_SMTP =>
            Run_SMTP_Send (Job, Result);
         when Job_None =>
            Result := Empty_Result;
      end case;
   end Execute_Job;

   package Worker is new CuBit.UI.Async_Worker
     (Job_Type       => Mail_Job,
      Result_Type    => Net_Result,
      Empty_Job      => Empty_Job,
      Empty_Result   => Empty_Result,
      Execute        => Execute_Job,
      Queue_Capacity => 8);

   procedure Start
     (TLS_Endpoint     : H.Endpoint;
      Secrets_Endpoint : H.Endpoint;
      Started          : out Boolean)
   is
   begin
      TLS_EP     := TLS_Endpoint;
      Secrets_EP := Secrets_Endpoint;
      Worker.Start (Started);
   end Start;

   procedure Stop is
   begin
      Worker.Stop;
   end Stop;

   procedure Request_Sync
     (Account_Idx : MM.Account_Index;
      Acc         : MM.Account_Info;
      Accepted    : out Boolean)
   is
      J : Mail_Job;
   begin
      Accepted := False;
      if TLS_EP = H.No_Endpoint or else Secrets_EP = H.No_Endpoint
        or else Acc.IMAP_Len = 0 or else Acc.Secret_Len = 0
        or else not Acc.Password_Enrolled
      then
         return;
      end if;
      J.Kind := Job_Sync_Inbox;
      J.Account_Idx := Account_Idx;
      Set_Str (J.Host, J.Host_Len, Acc.IMAP_Host (1 .. Acc.IMAP_Len));
      J.Port := Acc.IMAP_Port;
      Set_Str (J.Username, J.User_Len, Acc.Username (1 .. Acc.User_Len));
      Set_Str (J.Secret_Key, J.Secret_Len, Acc.Secret_Key (1 .. Acc.Secret_Len));
      Worker.Submit (J, Accepted);
   end Request_Sync;

   procedure Request_Send
     (Account_Idx : MM.Account_Index;
      Acc         : MM.Account_Info;
      To_Addr     : String;
      Subject     : String;
      Body_Text   : String;
      Accepted    : out Boolean)
   is
      J : Mail_Job;
   begin
      Accepted := False;
      if TLS_EP = H.No_Endpoint or else Secrets_EP = H.No_Endpoint
        or else Acc.SMTP_Len = 0 or else Acc.Secret_Len = 0
        or else not Acc.Password_Enrolled
      then
         return;
      end if;
      J.Kind := Job_Send_SMTP;
      J.Account_Idx := Account_Idx;
      Set_Str (J.Host, J.Host_Len, Acc.SMTP_Host (1 .. Acc.SMTP_Len));
      J.Port := Acc.SMTP_Port;
      Set_Str (J.From_Name, J.Name_Len, Acc.Display_Name (1 .. Acc.Name_Len));
      Set_Str (J.From_Addr, J.From_Len, Acc.Address (1 .. Acc.Addr_Len));
      Set_Str (J.Username, J.User_Len, Acc.Username (1 .. Acc.User_Len));
      Set_Str (J.Secret_Key, J.Secret_Len, Acc.Secret_Key (1 .. Acc.Secret_Len));
      Set_Str (J.To_Addr, J.To_Len, To_Addr);
      Set_Str (J.Subject, J.Subj_Len, Subject);
      Set_Str (J.Body_Text, J.Body_Len, Body_Text);
      Worker.Submit (J, Accepted);
   end Request_Send;

   procedure Poll_Result (Result : out Net_Result; Available : out Boolean) is
   begin
      Worker.Take_Result (Result, Available);
   end Poll_Result;

   procedure Drain_Synced_Message
     (Account_Idx : out MM.Account_Index;
      Server_UID  : out MM.IMAP_UID;
      Unread      : out Boolean;
      Raw_Out     : out String;
      Raw_Len     : out Natural;
      Available   : out Boolean)
   is
   begin
      Account_Idx := 1;
      Server_UID := 1;
      Unread := True;
      Raw_Out := [others => ' '];
      Raw_Len := 0;
      Available := False;
      CuBit.Futex_Locks.Lock (Synced_Lock);
      if Synced_Count > 0 then
         declare
            E : Synced_Entry renames Synced_Queue (Synced_Head);
         begin
            Account_Idx := E.Account_Idx;
            Server_UID := E.Server_UID;
            Unread := E.Unread;
            Set_Str (Raw_Out, Raw_Len, E.Raw (1 .. E.Raw_Len));
            E.Raw := [others => ' '];
            E.Raw_Len := 0;
         end;
         Synced_Head := (Synced_Head mod MAX_SYNC_BATCH) + 1;
         Synced_Count := Synced_Count - 1;
         Available := True;
      end if;
      CuBit.Futex_Locks.Unlock (Synced_Lock);
   end Drain_Synced_Message;

   function Is_Busy return Boolean is (Worker.Is_Busy or else Worker.Pending_Count > 0);

end Mail_Net;
