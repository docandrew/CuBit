------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;
with CuBit.Introductions;
with CuBit.Secure_Zero;

package body CuBit.Config.Client is

   package M renames CuBit.Messages;
   use type M.Call_Ending;
   use type F.Loan_Access;

   Reply_OK            : constant Unsigned_32 := 16#F000#;
   Reply_Access_Denied : constant Unsigned_32 := 16#F007#;
   Reply_Missing       : constant Unsigned_32 := 16#F060#;
   Reply_Too_Large     : constant Unsigned_32 := 16#F061#;
   Reply_Invalid_Req   : constant Unsigned_32 := 16#F062#;
   Reply_Unavailable   : constant Unsigned_32 := 16#F063#;
   Reply_Secret        : constant Unsigned_32 := 16#F064#;

   Late_Started : Boolean := False;
   Late_Pending : H.Endpoint := H.No_Endpoint;
   Late_Flag    : Unsigned_32 := 0 with Atomic;

   procedure Memory_Barrier is
   begin
      System.Machine_Code.Asm ("mfence", Clobber => "memory", Volatile => True);
   end Memory_Barrier;

   procedure On_Config_Arrived (Value : CuBit.Introductions.Endpoint) is
   begin
      if H.Valid (Value) then
         Late_Pending := Value;
         Memory_Barrier;
         Late_Flag := 1;
      end if;
   end On_Config_Arrived;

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
      --  2 pages = CP.Buffer_Size (8192 bytes), accommodates key + value.
      CuBit.Memory_Loans.Create_Mapped (2, S.Loan, OK);
   end Ensure_Loan;

   function Describe (O : Outcome_Kind) return String is
   begin
      case O is
         when Done                => return "ok";
         when Service_Unavailable => return "config service unavailable";
         when Timed_Out           => return "config service timed out";
         when Loan_Failed         => return "config memory loan unavailable";
         when Access_Denied       => return "config access denied";
         when Missing             => return "config key not found";
         when Too_Large           => return "config payload too large";
         when Secret_Key          => return "config key is secret";
         when Invalid_Request     => return "invalid config request";
      end case;
   end Describe;

   procedure Bind
     (S         : in out Session;
      Present   : Boolean;
      Endpoint  : H.Endpoint;
      Late_Name : String := "config")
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
              (Late_Name, On_Config_Arrived'Access, Started);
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

   procedure Close (S : in out Session) is
   begin
      if CuBit.Memory_Loans.Ready (S.Loan) then
         CuBit.Secure_Zero.Wipe_Span
           (S.Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (S.Loan)));
         CuBit.Memory_Loans.Close (S.Loan);
      end if;
      S.Loan := CuBit.Memory_Loans.Empty_Buffer;
      S.Loan_Tried := False;
      S.EP := H.No_Endpoint;
      S.Uses_Late := False;
      S.Just_Arrived := False;
   end Close;

   procedure Classify_Tag
     (Tag     : M.MessageTag;
      Outcome : out Outcome_Kind)
   is
   begin
      case M.Ending_Of (Tag) is
         when M.Call_Answered =>
            if Tag.label = Reply_OK then
               Outcome := Done;
            elsif Tag.label = Reply_Access_Denied then
               Outcome := Access_Denied;
            elsif Tag.label = Reply_Missing then
               Outcome := Missing;
            elsif Tag.label = Reply_Too_Large then
               Outcome := Too_Large;
            elsif Tag.label = Reply_Secret then
               Outcome := Secret_Key;
            elsif Tag.label = Reply_Unavailable then
               Outcome := Service_Unavailable;
            elsif Tag.label = Reply_Invalid_Req then
               Outcome := Invalid_Request;
            else
               Outcome := Invalid_Request;
            end if;
         when M.Call_Timed_Out =>
            Outcome := Timed_Out;
         when others =>
            Outcome := Service_Unavailable;
      end case;
   end Classify_Tag;

   procedure Call_Contract
     (Target      : H.Endpoint;
      Op          : CC.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Loan        : CuBit.Memory_Loans.Buffer;
      Reply_Msg   : out M.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CC.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Msg := M.NULL_MESSAGE;
      Outcome := Service_Unavailable;
      if not H.Valid (Target) then
         return;
      end if;
      if C.Loan = F.None then
         Call_Contract_No_Loan (Target, Op, Words, Word_Count, Reply_Msg, Outcome, Deadline_Ms);
         return;
      end if;
      if not CuBit.Memory_Loans.Ready (Loan)
        or else CuBit.Memory_Loans.Byte_Length (Loan) < Unsigned_64 (C.Min_Loan_Bytes)
      then
         Outcome := Loan_Failed;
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
      Msg.tag := Tag;
      Reply_Msg := Msg;
      Classify_Tag (Tag, Outcome);
      if C.Wipe_Loan then
         CuBit.Secure_Zero.Wipe_Span
           (Loan.Base, Natural (CuBit.Memory_Loans.Byte_Length (Loan)));
      end if;
   end Call_Contract;

   procedure Call_Contract_No_Loan
     (Target      : H.Endpoint;
      Op          : CC.Op_Kind;
      Words       : M.MessageWords;
      Word_Count  : Unsigned_8;
      Reply_Msg   : out M.Message;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      C   : constant F.Operation_Contract := CC.Contract (Op);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Reply_Msg := M.NULL_MESSAGE;
      Outcome := Service_Unavailable;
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
      Msg.tag := Tag;
      Reply_Msg := Msg;
      Classify_Tag (Tag, Outcome);
   end Call_Contract_No_Loan;

   procedure Get_Value
     (S           : in out Session;
      Key         : String;
      Buffer      : out String;
      Length      : out Natural;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Rep_Msg : M.Message;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      if Key'Length = 0 or else Key'Length > CP.Maximum_Key then
         Outcome := Invalid_Request;
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := Loan_Failed;
         return;
      end if;
      declare
         Page : String (1 .. CP.Buffer_Size) with Import, Address => S.Loan.Base;
      begin
         Page (1 .. Key'Length) := Key;
         Call_Contract
           (Target      => S.EP,
            Op          => CC.Op_Get_Value,
            Words       => [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0],
            Word_Count  => 4,
            Loan        => S.Loan,
            Reply_Msg   => Rep_Msg,
            Outcome     => Outcome,
            Deadline_Ms => Deadline_Ms);
         if Outcome = Done then
            declare
               VLen : constant Unsigned_64 := Rep_Msg.words (0);
            begin
               if VLen <= Unsigned_64 (CP.Maximum_Value)
                 and then Natural (VLen) <= Buffer'Length
               then
                  Length := Natural (VLen);
                  if Length > 0 then
                     Buffer (Buffer'First .. Buffer'First + Length - 1) := Page (1 .. Length);
                  end if;
               else
                  Outcome := Too_Large;
               end if;
            end;
         end if;
      end;
   end Get_Value;

   procedure Set_Value
     (S           : in out Session;
      Key         : String;
      Value       : String;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Rep_Msg : M.Message;
   begin
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      if Key'Length = 0 or else Key'Length > CP.Maximum_Key
        or else Value'Length > CP.Maximum_Value
      then
         Outcome := Invalid_Request;
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := Loan_Failed;
         return;
      end if;
      declare
         Page : String (1 .. CP.Buffer_Size) with Import, Address => S.Loan.Base;
      begin
         Page (1 .. Key'Length) := Key;
         if Value'Length > 0 then
            Page (Key'Length + 1 .. Key'Length + Value'Length) := Value;
         end if;
      end;
      Call_Contract
        (Target      => S.EP,
         Op          => CC.Op_Set_Value,
         Words       => [0 => 0, 1 => 0,
                         2 => Unsigned_64 (Key'Length),
                         3 => Unsigned_64 (Value'Length)],
         Word_Count  => 4,
         Loan        => S.Loan,
         Reply_Msg   => Rep_Msg,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Set_Value;

   procedure Delete_Value
     (S           : in out Session;
      Key         : String;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Rep_Msg : M.Message;
   begin
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      if Key'Length = 0 or else Key'Length > CP.Maximum_Key then
         Outcome := Invalid_Request;
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := Loan_Failed;
         return;
      end if;
      declare
         Page : String (1 .. CP.Buffer_Size) with Import, Address => S.Loan.Base;
      begin
         Page (1 .. Key'Length) := Key;
      end;
      Call_Contract
        (Target      => S.EP,
         Op          => CC.Op_Delete_Value,
         Words       => [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0],
         Word_Count  => 4,
         Loan        => S.Loan,
         Reply_Msg   => Rep_Msg,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Delete_Value;

   procedure Inspect_Read_Value
     (S           : in out Session;
      Key         : String;
      Buffer      : out String;
      Length      : out Natural;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Loan_OK : Boolean := False;
      Rep_Msg : M.Message;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      if Key'Length = 0 or else Key'Length > CP.Maximum_Key then
         Outcome := Invalid_Request;
         return;
      end if;
      Ensure_Loan (S, Loan_OK);
      if not Loan_OK then
         Outcome := Loan_Failed;
         return;
      end if;
      declare
         Page : String (1 .. CI.Maximum_Text) with Import, Address => S.Loan.Base;
      begin
         Page (1 .. Key'Length) := Key;
         Call_Contract
           (Target      => S.EP,
            Op          => CC.Op_Inspect_Read_Value,
            Words       => [0 => 0, 1 => 0,
                            2 => Unsigned_64 (Key'Length),
                            3 => Unsigned_64 (CI.Machine_Context)],
            Word_Count  => 4,
            Loan        => S.Loan,
            Reply_Msg   => Rep_Msg,
            Outcome     => Outcome,
            Deadline_Ms => Deadline_Ms);
         if Outcome = Done then
            declare
               VLen : constant Unsigned_64 := Rep_Msg.words (0);
            begin
               if VLen <= Unsigned_64 (CI.Maximum_Text)
                 and then Natural (VLen) <= Buffer'Length
               then
                  Length := Natural (VLen);
                  if Length > 0 then
                     Buffer (Buffer'First .. Buffer'First + Length - 1) := Page (1 .. Length);
                  end if;
               else
                  Outcome := Too_Large;
               end if;
            end;
         end if;
      end;
   end Inspect_Read_Value;

   procedure Inspect_Probe
     (S           : in out Session;
      Outcome     : out Outcome_Kind;
      Deadline_Ms : F.Milliseconds := Default_Deadline_Ms)
   is
      Rep_Msg : M.Message;
   begin
      Outcome := Service_Unavailable;
      if not Available (S) then
         return;
      end if;
      Call_Contract_No_Loan
        (Target      => S.EP,
         Op          => CC.Op_Inspect_Probe,
         Words       => [0 => 0, 1 => 0, 2 => 0, 3 => Unsigned_64 (CI.Machine_Context)],
         Word_Count  => 4,
         Reply_Msg   => Rep_Msg,
         Outcome     => Outcome,
         Deadline_Ms => Deadline_Ms);
   end Inspect_Probe;

end CuBit.Config.Client;
