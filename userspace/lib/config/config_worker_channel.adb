with CCL.Objects.Schemas;
with Config_Worker_Messages;
with CuBit.Messages;

package body Config_Worker_Channel is
   use CuBit.Messages;
   use type Interfaces.Unsigned_64;
   use type Interfaces.Unsigned_32;
   package P renames Config_Worker_Protocol;
   package T renames Config_Schema_Protocol;
   package Loans renames CuBit.Memory_Loans;
   function Status (Object : Channel) return Phase is (Object.Current);

   procedure Initialize
     (Object : in out Channel; Endpoint : CuBit.Handles.Endpoint; Success : out Boolean) is
   begin
      Success := False;
      if Object.Current /= Fresh then return; end if;
      Object.Current := Failed;
      Object.Endpoint := Endpoint;
      Loans.Create_Mapped (Loan_Bytes_Count / 4096, Object.Loan, Success);
      if Success then Object.Has_Loan := True; Object.Current := Ready; end if;
   end Initialize;

   procedure Exchange (Object : in out Channel; Request : Message) is
      Msg : Message := NULL_MESSAGE;
      Sent : Boolean;
   begin
      Loans.Call_Lending
        (Object.Endpoint, Object.Loan,
         Writable => Object.Active_Operation /= Schema_Provision,
         Request => Request, Reply => Msg, OK => Sent);
      Object.Current := Result_Ready;
      Object.Valid_Response := False;
      Object.Poisoned := True;
      if not Sent then return; end if;
      if Object.Active_Operation = Type_Exchange then
         if not Config_Worker_Messages.Valid_Type_Acknowledgment (Msg) then return; end if;
         declare
            Shared : T.Frame with Import, Volatile, Address => Object.Loan.Base;
         begin
            Object.Type_Response := Shared;
         end;
         if not T.Valid_Reply (Object.Type_Response, Object.Type_Original) then return; end if;
         Object.Valid_Response := True;
         Object.Poisoned := Object.Type_Response.Reply in
           T.Reply_Kind'Enum_Rep (T.Uncertain) | T.Reply_Kind'Enum_Rep (T.Load_Failed);
         return;
      end if;
      if Object.Active_Operation = Schema_Provision then
         Object.Valid_Response := Config_Worker_Messages.Valid_Schema_Acknowledgment (Msg);
         Object.Poisoned := not Object.Valid_Response;
         return;
      end if;
      if not Config_Worker_Messages.Valid_Acknowledgment (Msg) then return; end if;
      declare
         Shared : P.Frame with Import, Volatile, Address => Object.Loan.Base;
      begin
         Object.Response := Shared;
      end;
      if not P.Valid_Reply (Object.Response, Object.Original, Object.Contract) then return; end if;
      Object.Valid_Response := True;
      Object.Poisoned := Object.Response.Reply in
        P.Reply_Kind'Enum_Rep (P.Uncertain) | P.Reply_Kind'Enum_Rep (P.Load_Failed);
   end Exchange;

   procedure Submit
     (Object : in out Channel; Request : P.Frame;
      Contract : CCL.Objects.Binding; Result : out Submission) is
   begin
      Result := Unavailable;
      if Object.Current = Result_Ready then Result := Busy; return; end if;
      if Object.Current /= Ready then return; end if;
      --  Original is NEVER exposed to the worker. A writable response loan
      --  cannot change which request/schema we later validate its reply against.
      Object.Original := Request;
      Result := Invalid_Request;
      if not P.Valid_Request (Object.Original, Contract) or else
        Object.Original.Token <= Object.Last_Token
      then return; end if;
      Object.Contract := Contract;
      declare
         Shared : P.Frame with Import, Volatile, Address => Object.Loan.Base;
      begin
         Shared := Object.Original;
      end;
      Object.Last_Token := Object.Original.Token;
      Object.Active_Operation := Data_Exchange;
      Exchange (Object, Config_Worker_Messages.Request);
      Result := Submitted;
   end Submit;

   procedure Provision
     (Object : in out Channel; Contract : CCL.Objects.Binding;
      Token : Interfaces.Unsigned_64; Result : out Submission)
   is
      Data : CCL.Objects.Schemas.Image;
      Valid : Boolean;
   begin
      Result := Unavailable;
      if Object.Current = Result_Ready then Result := Busy; return; end if;
      if Object.Current /= Ready then return; end if;
      Result := Invalid_Request;
      if Token <= Object.Last_Token or else Token = Interfaces.Unsigned_64'Last then return; end if;
      CCL.Objects.Schemas.Write (Contract, Data, Valid);
      if not Valid then return; end if;
      declare
         Shared : CCL.Objects.Schemas.Image with Import, Volatile, Address => Object.Loan.Base;
      begin
         Shared := Data;
      end;
      Object.Last_Token := Token;
      Object.Contract := Contract;
      Object.Active_Operation := Schema_Provision;
      Exchange (Object, Config_Worker_Messages.Schema_Request);
      Result := Submitted;
   end Provision;

   procedure Submit_Type
     (Object : in out Channel; Request : T.Frame; Result : out Submission)
   is
   begin
      Result := Unavailable;
      if Object.Current = Result_Ready then Result := Busy; return; end if;
      if Object.Current /= Ready then return; end if;
      Object.Type_Original := Request;
      Result := Invalid_Request;
      if not T.Valid_Request (Object.Type_Original) or else Object.Type_Original.Token <= Object.Last_Token then return; end if;
      declare
         Shared : T.Frame with Import, Volatile, Address => Object.Loan.Base;
      begin
         Shared := Object.Type_Original;
      end;
      Object.Last_Token := Object.Type_Original.Token;
      Object.Active_Operation := Type_Exchange;
      Exchange (Object, Config_Worker_Messages.Type_Request);
      Result := Submitted;
   end Submit_Type;

   procedure Take_Result
     (Object : in out Channel; Response : out P.Frame; Valid, Taken : out Boolean) is
   begin
      Response := (others => <>);
      Valid := False;
      Taken := Object.Current = Result_Ready and Object.Active_Operation = Data_Exchange;
      if not Taken then return; end if;
      Valid := Object.Valid_Response;
      if Valid then Response := Object.Response; end if;
      Object.Current := (if Object.Poisoned then Failed else Ready);
   end Take_Result;

   procedure Take_Provision_Result (Object : in out Channel; Valid, Taken : out Boolean) is
   begin
      Valid := False;
      Taken := Object.Current = Result_Ready and Object.Active_Operation = Schema_Provision;
      if not Taken then return; end if;
      Valid := Object.Valid_Response;
      Object.Current := (if Object.Poisoned then Failed else Ready);
   end Take_Provision_Result;

   procedure Take_Type_Result
     (Object : in out Channel; Response : out T.Frame; Valid, Taken : out Boolean)
   is
   begin
      Response := (others => <>); Valid := False;
      Taken := Object.Current = Result_Ready and Object.Active_Operation = Type_Exchange;
      if not Taken then return; end if;
      Valid := Object.Valid_Response;
      if Valid then Response := Object.Type_Response; end if;
      Object.Current := (if Object.Poisoned then Failed else Ready);
   end Take_Type_Result;

   procedure Retire (Object : in out Channel; Confirmed : out Boolean) is
   begin
      Object.Current := Retired;
      Object.Valid_Response := False;
      if Object.Has_Loan then
         Loans.Close (Object.Loan);
         Object.Has_Loan := False;
      end if;
      Confirmed := True;
   end Retire;
end Config_Worker_Channel;
