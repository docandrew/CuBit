------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with CuBit.Foundation;
with CuBit.Introductions;
with CuBit.Secure_Zero;

package body CuBit.Secrets.Client is

   package F renames CuBit.Foundation;
   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;

   Page_Bytes : constant := 4_096;

   --  Single process-wide late-introduction slot for "secrets" (matches
   --  CuBit.Introductions.In_Background's non-closure callback signature).
   Late_Started : Boolean := False;
   Late_Pending : H.Endpoint := H.No_Endpoint;
   Late_Flag    : Unsigned_32 := 0 with Atomic;

   procedure Memory_Barrier is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Memory_Barrier;

   procedure On_Secrets_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if H.Valid (Value) then
         Late_Pending := Value;
         Memory_Barrier;
         Late_Flag := 1;
      end if;
   end On_Secrets_Arrived;

   procedure Sync_Late (S : in out Session) is
   begin
      if S.Uses_Late and then Late_Flag = 1 then
         Memory_Barrier;
         S.EP := Late_Pending;
         Late_Flag := 2;
         S.Just_Arrived := True;
      end if;
   end Sync_Late;

   procedure Ensure_Loan (S : in out Session; OK : out Boolean) is
   begin
      if CuBit.Memory_Loans.Ready (S.Loan) then
         OK := True;
         return;
      end if;
      if S.Loan_Tried then
         OK := False;
         return;
      end if;
      S.Loan_Tried := True;
      CuBit.Memory_Loans.Create_Mapped (1, S.Loan, OK);
   end Ensure_Loan;

   function Decode_Refusal (Raw : Unsigned_64) return SP.Refusal is
   begin
      for R in SP.Refusal loop
         if Unsigned_64 (SP.Refusal'Enum_Rep (R)) = Raw then
            return R;
         end if;
      end loop;
      return SP.Malformed_Request;
   end Decode_Refusal;

   function Describe (O : Call_Outcome) return String is
   begin
      case O.Kind is
         when Done                => return "ok";
         when Service_Unavailable => return "secrets service unavailable";
         when Timed_Out           => return "secrets service timed out";
         when Loan_Failed         => return "secrets memory loan unavailable";
         when Protocol_Refused    => return SP.Name (O.Refusal);
      end case;
   end Describe;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "secrets")
   is
      Started : Boolean := False;
   begin
      S.Just_Arrived := False;
      if Present and then H.Valid (Endpoint) then
         S.EP := Endpoint;
         S.Uses_Late := False;
      elsif Late_Name'Length > 0 and then CuBit.Introductions.Awaitable (Late_Name) then
         S.Uses_Late := True;
         if not Late_Started then
            Late_Started := True;
            CuBit.Introductions.In_Background
              (Late_Name, On_Secrets_Arrived'Access, Started);
            if not Started then
               Late_Started := False;
            end if;
         end if;
      else
         S.EP := H.No_Endpoint;
         S.Uses_Late := False;
      end if;
   end Bind;

   procedure Set_Endpoint
     (S        : in out Session;
      Endpoint : H.Endpoint)
   is
   begin
      S.EP := Endpoint;
      S.Uses_Late := False;
   end Set_Endpoint;

   function Available (S : in out Session) return Boolean is
   begin
      Sync_Late (S);
      return H.Valid (S.EP);
   end Available;

   function Consume_Just_Arrived (S : in out Session) return Boolean is
   begin
      Sync_Late (S);
      if S.Just_Arrived then
         S.Just_Arrived := False;
         return True;
      end if;
      return False;
   end Consume_Just_Arrived;

   function Endpoint_Of (S : in out Session) return H.Endpoint is
   begin
      Sync_Late (S);
      return S.EP;
   end Endpoint_Of;

   procedure Close (S : in out Session) is
   begin
      if CuBit.Memory_Loans.Ready (S.Loan) then
         CuBit.Secure_Zero.Wipe_Span (S.Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (S.Loan)));
         CuBit.Memory_Loans.Close (S.Loan);
      end if;
      S.Loan := CuBit.Memory_Loans.Empty_Buffer;
      S.Loan_Tried := False;
      S.EP := H.No_Endpoint;
      S.Uses_Late := False;
      S.Just_Arrived := False;
   end Close;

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
            if Tag.label = SP.Reply_OK then
               Outcome := (Kind => Done, Refusal => SP.Malformed_Request);
            elsif Tag.label = SP.Reply_Error then
               Outcome := (Kind => Protocol_Refused, Refusal => Decode_Refusal (Msg.words (0)));
            else
               Outcome := (Kind => Protocol_Refused, Refusal => SP.Malformed_Request);
            end if;
         when M.Call_Timed_Out =>
            Outcome := (Kind => Timed_Out, Refusal => SP.Malformed_Request);
         when others =>
            Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
      end case;
   end Classify_Reply;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CS.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms;
      Wipe_After  : Boolean := True)
   is
      C   : constant F.Operation_Contract := CS.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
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
         Outcome := (Kind => Loan_Failed, Refusal => SP.Malformed_Request);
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
      Op          : CS.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Words : out M.MessageWords;
      Outcome     : out Call_Outcome;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CS.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Words := [others => 0];
      Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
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

   procedure Store
     (S           : in out Session;
      Name        : String;
      Value       : String;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Reply_W : M.MessageWords;
   begin
      Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
      if not Available (S) then
         return;
      end if;
      if Name'Length = 0 or else Name'Length > SP.Maximum_Name_Bytes
        or else Value'Length = 0 or else Value'Length > SP.Maximum_Value_Bytes
      then
         Outcome := (Kind => Protocol_Refused, Refusal => SP.Malformed_Request);
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := (Kind => Loan_Failed, Refusal => SP.Malformed_Request);
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => S.Loan.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (S.Loan.Base, Page_Bytes);
         Page (1 .. Name'Length) := Name;
         Page (Name'Length + 1 .. Name'Length + Value'Length) := Value;
      end;
      Call_Contract
        (Target      => S.EP,
         Op          => CS.Op_Store,
         Words       => [0 => Tier, 1 => 0,
                         2 => Unsigned_64 (Name'Length),
                         3 => Unsigned_64 (Value'Length)],
         Word_Count  => 4,
         Loan        => S.Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms,
         Wipe_After  => True);
   end Store;

   procedure Read_Value
     (S           : in out Session;
      Name        : String;
      Buffer      : out String;
      Length      : out Natural;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Reply_W : M.MessageWords;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
      if not Available (S) then
         return;
      end if;
      if Name'Length = 0 or else Name'Length > SP.Maximum_Name_Bytes then
         Outcome := (Kind => Protocol_Refused, Refusal => SP.Bad_Name);
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := (Kind => Loan_Failed, Refusal => SP.Malformed_Request);
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => S.Loan.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (S.Loan.Base, Page_Bytes);
         Page (1 .. Name'Length) := Name;
         Call_Contract
           (Target      => S.EP,
            Op          => CS.Op_Use,
            Words       => [0 => Tier, 1 => 0, 2 => Unsigned_64 (Name'Length), 3 => 0],
            Word_Count  => 4,
            Loan        => S.Loan,
            Reply_Words => Reply_W,
            Outcome     => Outcome,
            Deadline_Ms => Deadline_Ms,
            Wipe_After  => False);
         if Outcome.Kind = Done then
            declare
               VLen : constant Unsigned_64 := Reply_W (0);
            begin
               if VLen in 1 .. Unsigned_64 (SP.Maximum_Value_Bytes)
                 and then Natural (VLen) <= Buffer'Length
               then
                  Length := Natural (VLen);
                  Buffer (Buffer'First .. Buffer'First + Length - 1) := Page (1 .. Length);
               else
                  Outcome := (Kind => Protocol_Refused, Refusal => SP.Malformed_Request);
               end if;
            end;
         end if;
         CuBit.Secure_Zero.Wipe_Span (S.Loan.Base, Page_Bytes);
      end;
   end Read_Value;

   procedure Has_Secret
     (S           : in out Session;
      Name        : String;
      Present     : out Boolean;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Reply_W : M.MessageWords;
   begin
      Present := False;
      Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
      if not Available (S) then
         return;
      end if;
      if Name'Length = 0 or else Name'Length > SP.Maximum_Name_Bytes then
         Outcome := (Kind => Protocol_Refused, Refusal => SP.Bad_Name);
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := (Kind => Loan_Failed, Refusal => SP.Malformed_Request);
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => S.Loan.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (S.Loan.Base, Page_Bytes);
         Page (1 .. Name'Length) := Name;
      end;
      Call_Contract
        (Target      => S.EP,
         Op          => CS.Op_Status,
         Words       => [0 => Tier, 1 => 0, 2 => Unsigned_64 (Name'Length), 3 => 0],
         Word_Count  => 4,
         Loan        => S.Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms,
         Wipe_After  => True);
      if Outcome.Kind = Done then
         Present := Reply_W (0) = 1;
      end if;
   end Has_Secret;

   procedure Forget
     (S           : in out Session;
      Name        : String;
      Outcome     : out Call_Outcome;
      Tier        : Unsigned_64 := SP.Tier_Default;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Reply_W : M.MessageWords;
   begin
      Outcome := (Kind => Service_Unavailable, Refusal => SP.Malformed_Request);
      if not Available (S) then
         return;
      end if;
      if Name'Length = 0 or else Name'Length > SP.Maximum_Name_Bytes then
         Outcome := (Kind => Protocol_Refused, Refusal => SP.Bad_Name);
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := (Kind => Loan_Failed, Refusal => SP.Malformed_Request);
         return;
      end if;
      declare
         Page : String (1 .. Page_Bytes) with Import, Address => S.Loan.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (S.Loan.Base, Page_Bytes);
         Page (1 .. Name'Length) := Name;
      end;
      Call_Contract
        (Target      => S.EP,
         Op          => CS.Op_Forget,
         Words       => [0 => Tier, 1 => 0, 2 => Unsigned_64 (Name'Length), 3 => 0],
         Word_Count  => 4,
         Loan        => S.Loan,
         Reply_Words => Reply_W,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms,
         Wipe_After  => True);
   end Forget;

end CuBit.Secrets.Client;
