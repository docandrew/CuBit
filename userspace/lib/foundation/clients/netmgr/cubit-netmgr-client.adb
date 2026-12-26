------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secure_Zero;

package body CuBit.Netmgr.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   function Decode_Refusal (Raw : Unsigned_64; R : out NMC.Refusal) return Boolean is
   begin
      for Item in NMC.Refusal loop
         if Unsigned_64 (NMC.Refusal'Enum_Rep (Item)) = Raw then
            R := Item;
            return True;
         end if;
      end loop;
      R := NMC.Malformed;
      return False;
   end Decode_Refusal;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Malformed_Reply     => return "malformed netmgr reply";
         when Service_Unavailable => return "netmgr service unavailable";
         when Timed_Out           => return "netmgr service timed out";
         when Loan_Failed         => return "netmgr memory loan unavailable";
         when Call_Ended          => return "netmgr call ended by server";
         when Call_Revoked        => return "netmgr endpoint capability revoked";
         when Protocol_Refused    =>
            case O.Refusal is
               when NMC.Malformed         => return "malformed network request";
               when NMC.Unknown_Interface => return "unknown network interface";
               when NMC.Invalid_Setting   => return "invalid network setting";
               when NMC.Busy              => return "netmgr watcher limit reached";
            end case;
      end case;
   end Describe;

   procedure Classify_Reply
     (Tag         : M.MessageTag;
      Msg         : M.Message;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome)
   is
      Ref : NMC.Refusal;
   begin
      Reply_Words := Msg.words;
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = Reply_OK then
               Outcome := (Kind => Done, Refusal => NMC.Malformed);
            elsif Tag.label = Reply_Error then
               if Decode_Refusal (Msg.words (0), Ref) then
                  Outcome := (Kind => Protocol_Refused, Refusal => Ref);
               else
                  Outcome := (Kind => Malformed_Reply, Refusal => NMC.Malformed);
               end if;
            else
               Outcome := (Kind => Malformed_Reply, Refusal => NMC.Malformed);
            end if;
         when M.Call_Timed_Out =>
            Outcome := (Kind => Timed_Out, Refusal => NMC.Malformed);
         when M.Call_Revoked =>
            Outcome := (Kind => Call_Revoked, Refusal => NMC.Malformed);
         when M.Call_Ended =>
            Outcome := (Kind => Call_Ended, Refusal => NMC.Malformed);
         when M.Call_Not_Delivered =>
            Outcome := (Kind => Service_Unavailable, Refusal => NMC.Malformed);
      end case;
   end Classify_Reply;

   procedure Call_Contract
     (Target       : H.Endpoint;
      Op           : CN.Op_Kind;
      Words        : M.MessageWords;
      Word_Count   : Unsigned_8;
      Loan         : CuBit.Memory_Loans.Buffer;
      Reply_Words  : out M.MessageWords;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := False)
   is
      C        : constant F.Operation_Contract := CN.Contract (Op);
      Msg      : M.Message := M.NULL_MESSAGE;
      Tag      : M.MessageTag;
      Deadline : Unsigned_64;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Refusal => NMC.Malformed);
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
         Outcome := (Kind => Loan_Failed, Refusal => NMC.Malformed);
         return;
      end if;

      Msg.tag :=
        (label    => F.Raw_Label (C.Label),
         length   => Word_Count,
         protocol => 0,
         ipc      => <>,
         reserved => 0);
      Msg.words := Words;
      Deadline :=
        (if Wait_Forever then M.Wait_Forever
         else M.Deadline_After (Unsigned_64 (Deadline_Ms)));

      Tag := CuBit.Memory_Loans.Call_Lending
        (Target   => Target,
         Msg      => Msg,
         Item     => Loan,
         Writable => F.Loan_Writable (C.Loan),
         Deadline => Deadline);
      CuBit.Memory_Loans.Revoke_Peers (Loan);
      Classify_Reply (Tag, Msg, Reply_Words, Outcome);
      if C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CN.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CN.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Refusal => NMC.Malformed);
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

   procedure Watch_Report
     (Target       : H.Endpoint;
      Seen_Gen     : Unsigned_32;
      Loan         : CuBit.Memory_Loans.Buffer;
      Report_Out   : out NMR.Report;
      New_Gen      : out Unsigned_32;
      Outcome      : out Call_Outcome;
      Deadline_Ms  : F.Milliseconds := Default_Deadline_Ms;
      Wait_Forever : Boolean        := True)
   is
      Reply_W : M.MessageWords;
      Decoded : NMR.Decoded_Report;
   begin
      Report_Out := (others => <>);
      New_Gen := Seen_Gen;
      Call_Contract
        (Target       => Target,
         Op           => CN.Op_Watch,
         Words        => [0 => 0, 1 => Unsigned_64 (Seen_Gen), 2 .. 3 => 0],
         Word_Count   => Unsigned_8 (NMC.Request_Words (NMC.Watch)),
         Loan         => Loan,
         Reply_Words  => Reply_W,
         Outcome      => Outcome,
         Deadline_Ms  => Deadline_Ms,
         Wait_Forever => Wait_Forever);
      if Outcome.Kind = Done then
         declare
            Raw : NMR.Words with Import, Address => Loan.Base;
         begin
            Decoded := NMR.Decode (Raw);
         end;
         if Decoded.Valid then
            Report_Out := Decoded.Item;
            New_Gen := Report_Out.Generation;
         else
            Outcome := (Kind => Malformed_Reply, Refusal => NMC.Malformed);
         end if;
      end if;
   end Watch_Report;

   procedure Apply_Interface_Setting
     (Target         : H.Endpoint;
      Interface_Name : String;
      Source_CCL     : String;
      Loan           : CuBit.Memory_Loans.Buffer;
      Outcome        : out Call_Outcome;
      Deadline_Ms    : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W     : M.MessageWords;
      Total_Bytes : Natural;
      LW          : Unsigned_64;
   begin
      Outcome := (Kind => Protocol_Refused, Refusal => NMC.Malformed);
      if Interface_Name'Length not in 1 .. NMC.NL.Name_Characters
        or else Source_CCL'Length not in 1 .. NMC.Maximum_Source
      then
         return;
      end if;
      Total_Bytes := Interface_Name'Length + Source_CCL'Length;
      if Total_Bytes > NMC.Page_Bytes then
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (Total_Bytes)
      then
         Outcome := (Kind => Loan_Failed, Refusal => NMC.Malformed);
         return;
      end if;
      declare
         Dst : String (1 .. Total_Bytes) with Import, Address => Loan.Base;
      begin
         Dst (1 .. Interface_Name'Length) := Interface_Name;
         Dst (Interface_Name'Length + 1 .. Total_Bytes) := Source_CCL;
      end;
      LW := NMC.Lengths_Word (Interface_Name'Length, Source_CCL'Length);
      Call_Contract
        (Target       => Target,
         Op           => CN.Op_Apply,
         Words        => [0 => 0, 1 => LW, 2 .. 3 => 0],
         Word_Count   => Unsigned_8 (NMC.Request_Words (NMC.Apply)),
         Loan         => Loan,
         Reply_Words  => Reply_W,
         Outcome      => Outcome,
         Deadline_Ms  => Deadline_Ms,
         Wait_Forever => False);
      CuBit.Secure_Zero.Wipe_Span (Loan.Base, Total_Bytes);
   end Apply_Interface_Setting;

   procedure Set_DNS
     (Target      : H.Endpoint;
      Primary     : NM.IPv4_Word;
      Secondary   : NM.IPv4_Word;
      Choice      : NMC.DNS_Choice;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Reply_W : M.MessageWords;
   begin
      Call_Contract_No_Loan
        (Target      => Target,
         Op          => CN.Op_Set_DNS,
         Words       =>
           [0 => Unsigned_64 (Primary),
            1 => Unsigned_64 (Secondary),
            2 => Unsigned_64 (NMC.DNS_Choice'Enum_Rep (Choice)),
            3 => 0],
         Word_Count  => Unsigned_8 (NMC.Request_Words (NMC.Set_DNS)),
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Set_DNS;

end CuBit.Netmgr.Client;
