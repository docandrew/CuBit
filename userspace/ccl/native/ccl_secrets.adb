with Interfaces;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Handles;
with CuBit.Llm_Protocol;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Secrets.Client;
with CuBit.Secrets_Protocol;
with CuBit.Secure_Zero;
with CCL_Native_Bindings;

--  secrets.* on CuBit: each call lends secrets.svc one page holding the
--  name (and, for a store, the value typed at the console) via the typed
--  CuBit.Secrets.Client contract, then wipes and closes the page.
package body CCL_Secrets is
   use Interfaces;
   package CS  renames CuBit.Foundation.Contracts.Secrets;
   package SC  renames CuBit.Secrets.Client;
   package S_P renames CuBit.Secrets_Protocol;
   use type SC.Outcome_Kind;

   Page_Bytes : constant := 4_096;
   Call_Deadline_MS : constant := 2_000;

   Pending : Boolean := False;
   Pending_Name : String (1 .. MAXIMUM_NAME) := [others => ' '];
   Pending_Length : Natural range 0 .. MAXIMUM_NAME := 0;

   function Granted return Boolean is (CuBit.Handles.Valid (CCL_Native_Bindings.Secrets));

   --  One call with the page lent; contract/words as CuBit.Secrets.Client specifies.
   procedure Call
     (Op      : CS.Op_Kind;
      Name    : String;
      Value   : String;
      Answer  : out CuBit.Messages.MessageWords;
      Outcome : out SC.Call_Outcome)
   is
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean;
   begin
      Answer := [others => 0];
      Outcome := (Kind => SC.Service_Unavailable, Refusal => S_P.Malformed_Request);
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Outcome := (Kind => SC.Loan_Failed, Refusal => S_P.Malformed_Request);
         return;
      end if;
      declare
         Loan_Page : String (1 .. Page_Bytes) with Import, Address => Buf.Base;
      begin
         CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
         if Name'Length > 0 then
            Loan_Page (1 .. Name'Length) := Name;
         end if;
         if Value'Length > 0 then
            Loan_Page (Name'Length + 1 .. Name'Length + Value'Length) := Value;
         end if;
      end;
      SC.Call_Contract
        (Target      => CCL_Native_Bindings.Secrets,
         Op          => Op,
         Words       =>
           [S_P.Tier_Default, 0, Unsigned_64 (Name'Length), Unsigned_64 (Value'Length)],
         Word_Count  => 4,
         Loan        => Buf,
         Reply_Words => Answer,
         Outcome     => Outcome,
         Deadline_Ms => Call_Deadline_MS,
         Wipe_After  => True);
      CuBit.Secure_Zero.Wipe_Span (Buf.Base, Page_Bytes);
      CuBit.Memory_Loans.Close (Buf);
   end Call;

   function Store_Result_Of (Outcome : SC.Call_Outcome) return Store_Result is
   begin
      if Outcome.Kind = SC.Done then
         return Stored;
      elsif Outcome.Kind = SC.Protocol_Refused then
         return
           (case Outcome.Refusal is
               when S_P.Bad_Name  => Bad_Name,
               when S_P.Bad_Value => Bad_Value,
               when S_P.Full      => Full,
               when others        => Unavailable);
      else
         return Unavailable;
      end if;
   end Store_Result_Of;

   procedure Request_Value (Name : String; Result : out Store_Result) is
   begin
      Pending := False;
      if not Granted then
         Result := Not_Granted;
      elsif not Valid_Name (Name) then
         Result := Bad_Name;
      else
         Pending_Name (1 .. Name'Length) := Name;
         Pending_Length := Name'Length;
         Pending := True;
         Result := Stored;
      end if;
   end Request_Value;

   function Value_Requested return Boolean is (Pending);
   function Requested_Name return String is (Pending_Name (1 .. Pending_Length));

   procedure Cancel_Value is
   begin
      Pending := False;
      Pending_Length := 0;
      CuBit.Secure_Zero.Wipe_String (Pending_Name);
   end Cancel_Value;

   procedure Store_Value (Value : String; Result : out Store_Result) is
      Answer  : CuBit.Messages.MessageWords;
      Outcome : SC.Call_Outcome;
   begin
      if not Pending then
         Result := Not_Requested;
         return;
      elsif Value'Length not in 1 .. MAXIMUM_VALUE then
         Cancel_Value;
         Result := Bad_Value;
         return;
      end if;
      Call (CS.Op_Store, Pending_Name (1 .. Pending_Length), Value, Answer, Outcome);
      Cancel_Value;
      Result := Store_Result_Of (Outcome);
   end Store_Value;

   procedure Simple
     (Op     : CS.Op_Kind;
      Name   : String;
      Result : out Call_Result;
      Answer : out CuBit.Messages.MessageWords)
   is
      Outcome : SC.Call_Outcome;
   begin
      Answer := [others => 0];
      if not Granted then
         Result := Not_Granted;
         return;
      elsif not Valid_Name (Name) then
         Result := Bad_Name;
         return;
      end if;
      Call (Op, Name, "", Answer, Outcome);
      Result := (if SC.Succeeded (Outcome) then Done else Unavailable);
   end Simple;

   procedure Forget (Name : String; Result : out Call_Result) is
      Answer : CuBit.Messages.MessageWords;
   begin
      Simple (CS.Op_Forget, Name, Result, Answer);
   end Forget;

   procedure Status
     (Name : String; Stored : out Boolean; Holder : out String; Holder_Length : out Natural;
      Result : out Call_Result)
   is
      Answer : CuBit.Messages.MessageWords;
      Llm_Name : constant String := "llm";
   begin
      Holder := [others => ' '];
      Holder_Length := 0;
      Simple (CS.Op_Status, Name, Result, Answer);
      Stored := Result = Done and then Answer (0) = 1;
      if Result = Done and then Answer (1) = CuBit.Llm_Protocol.Service_Role
        and then Holder'Length >= Llm_Name'Length
      then
         Holder (Holder'First .. Holder'First + Llm_Name'Length - 1) := Llm_Name;
         Holder_Length := Llm_Name'Length;
      end if;
   end Status;

   procedure Revoke_Use (Name : String; Result : out Call_Result) is
      Answer : CuBit.Messages.MessageWords;
   begin
      Simple (CS.Op_Revoke_Use, Name, Result, Answer);
   end Revoke_Use;
end CCL_Secrets;
