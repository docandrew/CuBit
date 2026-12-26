------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Device_Identities;
with CuBit.Secure_Zero;

package body CuBit.Installer.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when No_Device           => return "no such disk device";
         when Busy                => return "installer busy";
         when Malformed_Reply     => return "malformed installer reply";
         when Service_Unavailable => return "installer service unavailable";
         when Timed_Out           => return "installer service timed out";
         when Loan_Failed         => return "installer memory loan unavailable";
         when Call_Ended          => return "installer call ended by server";
         when Call_Revoked        => return "installer endpoint capability revoked";
         when Protocol_Refused    => return "installer refused request";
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
            if Tag.label = IP.Reply_OK then
               Outcome := (Kind => Done);
            elsif Tag.label = IP.Reply_No_Device then
               Outcome := (Kind => No_Device);
            elsif Tag.label = IP.Reply_Busy then
               Outcome := (Kind => Busy);
            elsif Tag.label = IP.Reply_Error then
               Outcome := (Kind => Protocol_Refused);
            else
               Outcome := (Kind => Malformed_Reply);
            end if;
         when M.Call_Timed_Out     => Outcome := (Kind => Timed_Out);
         when M.Call_Revoked       => Outcome := (Kind => Call_Revoked);
         when M.Call_Ended         => Outcome := (Kind => Call_Ended);
         when M.Call_Not_Delivered => Outcome := (Kind => Service_Unavailable);
      end case;
   end Classify_Reply;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CI.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Wipe_After  : Boolean        := True)
   is
      C   : constant F.Operation_Contract := CI.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable);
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
         Outcome := (Kind => Loan_Failed);
         return;
      end if;

      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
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
      CuBit.Memory_Loans.Revoke_Peers (Loan);
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
      if Wipe_After and then C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CI.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CI.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable);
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

   procedure Query_Disk_Info
     (Target      : H.Endpoint;
      Disk        : IP.Disk_Ordinal;
      Loan        : CuBit.Memory_Loans.Buffer;
      Info        : out IP.Disk_Record;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
      Valid   : Boolean := False;
   begin
      Info := (others => <>);
      Call_Contract
        (Target      => Target,
         Op          => CI.Op_Disk_Info,
         Words       => [0 => Unsigned_64 (Disk), 1 .. 3 => 0],
         Word_Count  => IP.Request_Words,
         Loan        => Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms,
         Wipe_After  => False);
      if Outcome.Kind = Done then
         declare
            Page : IP.Page with Import, Address => Loan.Base;
         begin
            IP.Decode_Disk (Page, Info, Valid);
         end;
         if not Valid then
            Outcome := (Kind => Malformed_Reply);
            Info := (others => <>);
         end if;
      end if;
   end Query_Disk_Info;

   procedure Start_Install
     (Target      : H.Endpoint;
      Request     : IP.Install_Request;
      Loan        : CuBit.Memory_Loans.Buffer;
      Result      : out IP.Start_Result;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
      Raw_Res : Unsigned_64;
      Found   : Boolean := False;
   begin
      Result := IP.Rejected;
      Outcome := (Kind => Protocol_Refused);
      if not CuBit.Device_Identities.Well_Formed (Request.Confirmation.Model)
        or else not CuBit.Device_Identities.Well_Formed (Request.Confirmation.Serial)
      then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < IP.Page_Bytes
      then
         Outcome := (Kind => Loan_Failed);
         return;
      end if;
      declare
         Page : IP.Page with Import, Address => Loan.Base;
      begin
         Page := IP.Encode_Install (Request);
      end;
      Call_Contract
        (Target      => Target,
         Op          => CI.Op_Install,
         Words       => [others => 0],
         Word_Count  => IP.Request_Words,
         Loan        => Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         Raw_Res := Reply_W (0);
         for Item in IP.Start_Result loop
            if Unsigned_64 (IP.Start_Result'Enum_Rep (Item)) = Raw_Res then
               Result := Item;
               Found := True;
               exit;
            end if;
         end loop;
         if not Found then
            Outcome := (Kind => Malformed_Reply);
         end if;
      end if;
   end Start_Install;

   procedure Get_Status
     (Target      : H.Endpoint;
      Progress    : out IP.Install_Progress;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
      Valid   : Boolean := False;
   begin
      Progress := (others => <>);
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CI.Op_Install_Status,
         Words       => [others => 0],
         Word_Count  => IP.Request_Words,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      if Outcome.Kind = Done then
         IP.Decode_Status
           ([0 => Reply_W (0), 1 => Reply_W (1), 2 => Reply_W (2), 3 => Reply_W (3)],
            Progress,
            Valid);
         if not Valid then
            Outcome := (Kind => Malformed_Reply);
            Progress := (others => <>);
         end if;
      end if;
   end Get_Status;

   procedure Stage_Vault_Seed
     (Target      : H.Endpoint;
      Kind        : Unsigned_64;
      Sealed_Blob : IP.Byte_Array;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Outcome := (Kind => Protocol_Refused);
      if Sealed_Blob'Length < 128 or else Sealed_Blob'Length > IP.Page_Bytes then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (Sealed_Blob'Length)
      then
         Outcome := (Kind => Loan_Failed);
         return;
      end if;
      declare
         Dst : IP.Byte_Array (1 .. Sealed_Blob'Length) with Import, Address => Loan.Base;
      begin
         Dst := Sealed_Blob;
      end;
      Call_Contract
        (Target      => Target,
         Op          => CI.Op_Seed_Vault,
         Words       => [0 => Unsigned_64 (Sealed_Blob'Length), 1 => Kind, 2 .. 3 => 0],
         Word_Count  => IP.Request_Words,
         Loan        => Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
      CuBit.Secure_Zero.Wipe_Span (Loan.Base, Sealed_Blob'Length);
   end Stage_Vault_Seed;

   procedure Clear_Vault_Seed
     (Target      : H.Endpoint;
      Kind        : Unsigned_64;
      Loan        : CuBit.Memory_Loans.Buffer;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Contract
        (Target      => Target,
         Op          => CI.Op_Seed_Vault,
         Words       => [0 => 0, 1 => Kind, 2 .. 3 => 0],
         Word_Count  => IP.Request_Words,
         Loan        => Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Clear_Vault_Seed;

end CuBit.Installer.Client;
