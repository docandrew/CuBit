------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secure_Zero;

package body CuBit.TLS.Client is

   package M renames CuBit.Messages;
   use type CT.Op_Kind;
   use type M.Call_Ending;
   use type F.Loan_Access;

   function Decode_Failure (Raw : Unsigned_64) return TP.Failure is
   begin
      for Item in TP.Failure loop
         if Unsigned_64 (TP.Failure'Enum_Rep (Item)) = Raw then
            return Item;
         end if;
      end loop;
      return TP.Malformed_Request;
   end Decode_Failure;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when End_Of_Stream       => return "end of stream";
         when Service_Unavailable => return "tls service unavailable";
         when Timed_Out           => return "tls service timed out";
         when Loan_Failed         => return "tls memory loan unavailable";
         when Call_Ended          => return "tls call ended by server";
         when Call_Revoked        => return "tls endpoint capability revoked";
         when Protocol_Refused    => return TP.Name (O.Failure);
      end case;
   end Describe;

   procedure Classify_Reply
     (Tag         : M.MessageTag;
      Msg         : M.Message;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome)
   is
   begin
      Reply_Words := Msg.words;
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = TP.Reply_OK then
               Outcome := (Kind => Done, Failure => TP.Malformed_Request);
            elsif Tag.label = TP.Reply_EOF then
               Outcome := (Kind => End_Of_Stream, Failure => TP.Peer_Closed);
            elsif Tag.label = TP.Reply_Error then
               Outcome := (Kind => Protocol_Refused, Failure => Decode_Failure (Msg.words (0)));
            else
               Outcome := (Kind => Protocol_Refused, Failure => TP.Malformed_Request);
            end if;
         when M.Call_Timed_Out =>
            Outcome := (Kind => Timed_Out, Failure => TP.Timeout);
         when M.Call_Revoked =>
            Outcome := (Kind => Call_Revoked, Failure => TP.Loan_Denied);
         when M.Call_Ended =>
            Outcome := (Kind => Call_Ended, Failure => TP.Service_Failure);
         when M.Call_Not_Delivered =>
            Outcome := (Kind => Service_Unavailable, Failure => TP.Service_Failure);
      end case;
   end Classify_Reply;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CT.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Length_Tag  : Unsigned_8     := 0;
      Wipe_After  : Boolean        := True)
   is
      C   : constant F.Operation_Contract := CT.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Failure => TP.Malformed_Request);
      if not H.Valid (Target) then
         return;
      end if;
      if C.Loan = F.None then
         Call_Contract_No_Loan (Target, Op, Words, Word_Count, Reply_Words, Outcome, Deadline_Ms);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Failure => TP.Malformed_Request);
         return;
      end if;

      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => (if Length_Tag /= 0 then Length_Tag else Word_Count),
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;

      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Msg      => Msg,
         Item     => Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      if Op /= CT.Op_Open and then Op /= CT.Op_Borrow_Connection_For_Login then
         CuBit.Memory_Loans.Revoke_Peers (Loan);
      end if;
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
      if Wipe_After and then C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CT.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CT.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Failure => TP.Malformed_Request);
      if not H.Valid (Target) then
         return;
      end if;
      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Tag := M.capCall (Target, Msg, M.Deadline_After (Unsigned_64 (Deadline_Ms)));
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
   end Call_Contract_No_Loan;

   procedure Open
     (Target      : H.Endpoint;
      Host_Port   : String;
      Loan        : CuBit.Memory_Loans.Buffer;
      Channel     : out Channel_ID;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_Bytes : Unsigned_64;
      Reply_W    : M.MessageWords;
   begin
      Channel := No_Channel;
      Outcome := (Kind => Service_Unavailable, Failure => TP.Malformed_Request);
      if not CuBit.Memory_Loans.Ready (Loan) then
         Outcome := (Kind => Loan_Failed, Failure => TP.Malformed_Request);
         return;
      end if;
      Loan_Bytes := CuBit.Memory_Loans.Byte_Length (Loan);
      if Host_Port'Length = 0
        or else Host_Port'Length > Natural (Unsigned_8'Last)
        or else Unsigned_64 (Host_Port'Length) > Loan_Bytes
      then
         Outcome := (Kind => Protocol_Refused, Failure => TP.Malformed_Request);
         return;
      end if;
      declare
         Page : String (1 .. Host_Port'Length) with Import, Address => Loan.Base;
      begin
         Page := Host_Port;
      end;
      Call_Contract
        (Target      => Target,
         Op          => CT.Op_Open,
         Words       => [0 => 0, 1 => Loan_Bytes, 2 => 0, 3 => 0],
         Word_Count  => 4,
         Loan        => Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms,
         Length_Tag  => Unsigned_8 (Host_Port'Length),
         Wipe_After  => False);
      if Outcome.Kind = Done then
         Channel := Channel_ID (Reply_W (0));
      else
         CuBit.Memory_Loans.Revoke_Peers (Loan);
      end if;
   end Open;

   procedure Write
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Offset      : Unsigned_64;
      Length      : Unsigned_64;
      Written     : out Unsigned_64;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Written := 0;
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CT.Op_Write,
         Words       => [0 => Unsigned_64 (Channel), 1 => Offset, 2 => Length, 3 => 0],
         Word_Count  => 3,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         Written := Reply_W (0);
      end if;
   end Write;

   procedure Read
     (Target        : H.Endpoint;
      Channel       : Channel_ID;
      Offset        : Unsigned_64;
      Max_Bytes     : Unsigned_64;
      Bytes_Read    : out Unsigned_64;
      Outcome       : out Call_Outcome;
      Read_Deadline : Unsigned_64    := M.Wait_Forever;
      Deadline_Ms   : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Bytes_Read := 0;
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CT.Op_Read,
         Words       => [0 => Unsigned_64 (Channel), 1 => Offset, 2 => Max_Bytes, 3 => Read_Deadline],
         Word_Count  => 4,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         Bytes_Read := Reply_W (0);
      end if;
   end Read;

   procedure Shut
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Outcome     : out Call_Outcome;
      Loan        : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CT.Op_Shut,
         Words       => [0 => Unsigned_64 (Channel), 1 => 0, 2 => 0, 3 => 0],
         Word_Count  => 1,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if CuBit.Memory_Loans.Ready (Loan) then
         CuBit.Memory_Loans.Revoke_Peers (Loan);
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Shut;

   procedure Info
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Details     : out Connection_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Details := (others => <>);
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CT.Op_Info,
         Words       => [0 => Unsigned_64 (Channel), 1 => 0, 2 => 0, 3 => 0],
         Word_Count  => 1,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         Details := (TLS_Version_Code => Reply_W (0), Cipher_Suite => Reply_W (1));
      end if;
   end Info;

   procedure Lend_To_Login_Helper
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Helper_PID  : M.Process_ID;
      Token       : out LHP.Loan_Token;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Token := LHP.No_Loan_Token;
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CT.Op_Lend_Connection_To_Login_Helper,
         Words       => [0 => Unsigned_64 (Channel), 1 => M.To_Word (Helper_PID), 2 => 0, 3 => 0],
         Word_Count  => 4,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         Token := LHP.Loan_Token (Reply_W (0));
      end if;
   end Lend_To_Login_Helper;

   procedure Borrow_For_Login
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Token       : LHP.Loan_Token;
      Helper_Buf  : CuBit.Memory_Loans.Buffer;
      Owner_PID   : Unsigned_64;
      Info_Out    : out Borrow_Info;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Buf_Bytes : Unsigned_64;
      Reply_W   : M.MessageWords;
   begin
      Info_Out := (others => <>);
      if not CuBit.Memory_Loans.Ready (Helper_Buf) then
         Outcome := (Kind => Loan_Failed, Failure => TP.Malformed_Request);
         return;
      end if;
      Buf_Bytes := CuBit.Memory_Loans.Byte_Length (Helper_Buf);
      Call_Contract
        (Target      => Target,
         Op          => CT.Op_Borrow_Connection_For_Login,
         Words       => [0 => Unsigned_64 (Channel),
                         1 => Unsigned_64 (Token),
                         2 => Buf_Bytes,
                         3 => Owner_PID],
         Word_Count  => 4,
         Loan        => Helper_Buf,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms,
         Wipe_After  => False);
      if Outcome.Kind = Done then
         Info_Out :=
           (Owner_PID   => Reply_W (0),
            Peer_Length => Natural (Unsigned_64'Min (Reply_W (1), Unsigned_64 (LHP.Maximum_Peer_Bytes))),
            Port        => LHP.Peer_Port (Unsigned_64'Min (Reply_W (2), Unsigned_64 (LHP.Peer_Port'Last))));
      else
         CuBit.Memory_Loans.Revoke_Peers (Helper_Buf);
      end if;
   end Borrow_For_Login;

   procedure Return_After_Login
     (Target      : H.Endpoint;
      Channel     : Channel_ID;
      Disposition : LHP.Return_Disposition;
      Helper_Buf  : CuBit.Memory_Loans.Buffer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      if CuBit.Memory_Loans.Ready (Helper_Buf) then
         CuBit.Secure_Zero.Wipe_Span
           (Helper_Buf.Base, Natural (CuBit.Memory_Loans.Byte_Length (Helper_Buf)));
      end if;
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CT.Op_Return_Connection_After_Login,
         Words       => [0 => Unsigned_64 (Channel),
                         1 => Unsigned_64 (LHP.Return_Disposition'Enum_Rep (Disposition)),
                         2 => 0,
                         3 => 0],
         Word_Count  => 4,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if CuBit.Memory_Loans.Ready (Helper_Buf) then
         CuBit.Memory_Loans.Revoke_Peers (Helper_Buf);
      end if;
   end Return_After_Login;

end CuBit.TLS.Client;
