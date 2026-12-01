with CCL.Objects.Schemas;
with CuBit.Messages;
package body Config_Object_Client is
   package Wire renames Config_Object_Messages;
   package Loans renames CuBit.Memory_Loans;
   package IPC renames CuBit.Messages;
   package Requests renames CuBit.Async_Requests;
   use type Number;
   use type Wire.Operation;
   use type Wire.Status;
   use type IPC.MessageTag;
   use type Interfaces.Unsigned_32;
   function Status (Object : Client) return Phase is (Object.Current);
   function Admission (Object : Client; Token : Number) return Submission is
     (if Object.Current = Result_Ready then Busy
      elsif Object.Current /= Ready then Unavailable
      elsif not Requests.Can_Reserve (Object.Request, Token) then Invalid_Request
      else Submitted);

   procedure Initialize
     (Object : in out Client; Endpoint : CuBit.Handles.Endpoint; Success : out Boolean) is
   begin
      Success := False;
      if Object.Current /= Fresh then return; end if;
      Object.Current := Failed; Object.Endpoint := Endpoint;
      Loans.Create_Mapped (Wire.Creation_Bytes / 4096, Object.Loan, Success);
      if Success then Object.Has_Loan := True; Object.Current := Ready; end if;
   end Initialize;

   procedure Start
     (Object : in out Client; Action : Wire.Operation; Token, Revision : Number; Result : out Submission) is
      Reserved, Captured, Sent : Boolean;
      Msg, Reply_Msg : IPC.Message := IPC.NULL_MESSAGE;
      Tag : IPC.MessageTag;
   begin
      Requests.Reserve (Object.Request, Token, Reserved);
      if not Reserved then Result := Invalid_Request; return; end if;
      Object.Action := Action; Object.Expected_Revision := Revision;
      Msg := Wire.Request (Action, Object.Handle, Revision);
      if Action = Wire.Close_Collection then
         Tag := IPC.capCall (Object.Endpoint, Msg, IPC.Wait_Forever);
         Reply_Msg := Msg;
         Sent := Tag /= IPC.NULL_TAG;
      else
         Loans.Call_Lending
           (Object.Endpoint, Object.Loan, Writable => Action = Wire.Get_Object,
            Request => Msg, Reply => Reply_Msg, OK => Sent);
         Tag := (if Sent then Reply_Msg.tag else IPC.NULL_TAG);
      end if;
      Requests.Submitted (Object.Request, True);
      Requests.Capture (Object.Request, Token, True, Captured);
      Object.Current := Result_Ready;
      Object.Output := (others => <>); Object.Poisoned := True;
      Result := Submitted;
      if not Sent or else Tag = IPC.NULL_TAG or else
        not Wire.Valid_Reply (Reply_Msg, Object.Action, Object.Expected_Revision)
      then return; end if;
      for Code in Wire.Status loop
         if Reply_Msg.tag.label = Wire.Status'Enum_Rep (Code) then Object.Output.Code := Code; exit; end if;
      end loop;
      if Object.Action = Wire.Get_Object and Object.Output.Code in Wire.Success | Wire.Stale then
         declare
            Shared : Wire.Frame with Import, Volatile, Address => Object.Loan.Base;
            Owned : constant CCL.Objects.Image := Shared.Value;
         begin
            if not CCL.Objects.Validate (Owned, Object.Contract) then
               Object.Output := (others => <>); return;
            end if;
            Object.Output.Value := Owned;
         end;
         Object.Output.Revision := Reply_Msg.words (0);
      elsif Object.Output.Code = Wire.Success then
         case Object.Action is
            when Wire.Open_Collection | Wire.Create_Collection => Object.Handle := Reply_Msg.words (0);
            when Wire.Close_Collection => Object.Handle := 0;
            when Wire.Set_Object => Object.Output.Revision := Reply_Msg.words (0);
            when Wire.Get_Object => null;
         end case;
      end if;
      Object.Output.Valid := True;
      Object.Poisoned := Object.Output.Code = Wire.Uncertain;
   end Start;

   procedure Open
     (Object : in out Client; Name : String; Contract : CCL.Objects.Binding;
      Access_Rights : Wire.Access_Mode; Context, Token : Number; Result : out Submission)
   is
      Valid : Boolean;
   begin
      Result := Admission (Object, Token); if Result /= Submitted then return; end if;
      Result := Invalid_Request;
      if Object.Handle /= 0 or not CCL.Objects.Is_Bound (Contract) then return; end if;
      declare
         Frame : Wire.Creation_Frame with Import, Address => Object.Loan.Base;
      begin
         Wire.Describe (Name, Access_Rights, Context, CCL.Objects.Identity (Contract), Frame.Control, Valid);
         if not Valid then return; end if;
         Object.Contract := Contract;
         Frame.Metadata := (others => <>);
      end;
      Start (Object, Wire.Open_Collection, Token, 0, Result);
   end Open;

   procedure Create
     (Object : in out Client; Name : String; Contract : CCL.Objects.Binding;
      Access_Rights : Wire.Access_Mode; Context, Token : Number; Result : out Submission)
   is
      Valid : Boolean;
   begin
      Result := Admission (Object, Token); if Result /= Submitted then return; end if;
      Result := Invalid_Request;
      if Object.Handle /= 0 or not CCL.Objects.Is_Bound (Contract) then return; end if;
      declare
         Frame : Wire.Creation_Frame with Import, Address => Object.Loan.Base;
      begin
         Wire.Describe (Name, Access_Rights, Context, CCL.Objects.Identity (Contract), Frame.Control, Valid);
         if not Valid then return; end if;
         CCL.Objects.Schemas.Write (Contract, Frame.Metadata, Valid);
         if not Valid then return; end if;
      end;
      Object.Contract := Contract;
      Start (Object, Wire.Create_Collection, Token, 0, Result);
   end Create;

   procedure Get (Object : in out Client; Token : Number; Result : out Submission) is
   begin
      Result := Admission (Object, Token); if Result /= Submitted then return; end if;
      if Object.Handle = 0 then Result := Invalid_Request; return; end if;
      declare
         Frame : Wire.Frame with Import, Address => Object.Loan.Base;
      begin
         Frame.Value := (others => <>);
      end;
      Start (Object, Wire.Get_Object, Token, 0, Result);
   end Get;

   procedure Set
     (Object : in out Client; Value : CCL.Objects.Image;
      Expected_Revision, Token : Number; Result : out Submission) is
   begin
      Result := Admission (Object, Token); if Result /= Submitted then return; end if;
      Result := Invalid_Request;
      if Object.Handle = 0 or Expected_Revision >= Wire.Maximum_Revision then return; end if;
      declare
         Owned : constant CCL.Objects.Image := Value;
      begin
         if not CCL.Objects.Validate (Owned, Object.Contract) then return; end if;
         declare
            Frame : Wire.Frame with Import, Address => Object.Loan.Base;
         begin
            Frame.Value := Owned;
         end;
      end;
      Start (Object, Wire.Set_Object, Token, Expected_Revision, Result);
   end Set;

   procedure Close (Object : in out Client; Token : Number; Result : out Submission) is
   begin
      Result := Admission (Object, Token); if Result /= Submitted then return; end if;
      if Object.Handle = 0 then Result := Invalid_Request; return; end if;
      Start (Object, Wire.Close_Collection, Token, 0, Result);
   end Close;

   procedure Consume_Result (Object : in out Client) is
   begin
      Requests.Release (Object.Request);
      Object.Current := (if Object.Poisoned then Failed else Ready);
   end Consume_Result;

   procedure Take_Result (Object : in out Client; Item : out Response; Taken : out Boolean) is
   begin
      Item := (others => <>); Taken := Object.Current = Result_Ready;
      if not Taken then return; end if;
      Item := Object.Output;
      Consume_Result (Object);
   end Take_Result;

   procedure Retire (Object : in out Client; Confirmed : out Boolean) is
   begin
      Object.Current := Retired; Object.Output := (others => <>);
      if Object.Has_Loan then
         Loans.Close (Object.Loan);
         Object.Has_Loan := False;
      end if;
      Confirmed := True;
   end Retire;
end Config_Object_Client;
