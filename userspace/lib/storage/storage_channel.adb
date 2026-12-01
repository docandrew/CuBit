with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Messages;

package body Storage_Channel is
   use CuBit.Messages;

   function Status (Object : Channel) return Phase is (Object.Current);

   procedure Initialize
     (Object : in out Channel; Endpoint : CuBit.Handles.Endpoint;
      Success : out Boolean)
   is
   begin
      Success := False;
      if Object.Current /= Fresh then return; end if;
      Object.Current := Failed;
      Object.Endpoint := Endpoint;
      CuBit.Memory_Loans.Create_Mapped (Transfer_Bytes / 4096, Object.Loan, Success);
      if Success then
         Object.Has_Grant := True;
         Object.Current := Ready;
      end if;
   end Initialize;

   procedure Submit_With_Payload
     (Object : in out Channel; Op : Operation; Handle, Position : Unsigned_64;
      Input_Length, Read_Length : Natural; Result : out Submission)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Uses_Loan : Boolean := False;
      Writable : Boolean := False;
   begin
      Result := Unavailable;
      if Object.Current = Result_Ready then Result := Busy; return; end if;
      if Object.Current /= Ready and then
        not (Object.Current = Failed and Object.Has_Grant and Op = Close)
      then return; end if;
      Result := Invalid_Request;
      if (Op not in Open_Existing | Open_Create and Handle = 0) or else
        Input_Length > Transfer_Bytes or else Read_Length > Transfer_Bytes
      then return; end if;
      case Op is
         when Open_Existing | Open_Create =>
            if Input_Length = 0 or else Input_Length > MAXIMUM_PATH_BYTES or else
              Read_Length /= 0 then return; end if;
            Msg := Open_Request
              (Input_Length, OPEN_READ_WRITE or OPEN_DENY_SHARING or
               (if Op = Open_Create then CuBit.Filesystems.OPEN_CREATE else 0));
            Uses_Loan := True;
         when Write_Data =>
            if Input_Length = 0 or else Read_Length /= 0 then return; end if;
            Msg := Write_At_Request
              (File_Handle (Handle), Unsigned_64 (Input_Length), Position);
            Uses_Loan := True;
         when Read_Data =>
            if Input_Length /= 0 or else Read_Length = 0 then return; end if;
            Msg := Read_At_Request
              (File_Handle (Handle), Unsigned_64 (Read_Length), Position);
            Uses_Loan := True;
            Writable := True;
         when others =>
            if Input_Length /= 0 or else Read_Length /= 0 then return; end if;
            case Op is
               when Close => Msg := Close_Request (File_Handle (Handle));
               when Size => Msg := Seek_Request (File_Handle (Handle), 0, From_End);
               when Resize => Msg := Resize_Request (File_Handle (Handle), Position);
               when Flush => Msg := Flush_Request (File_Handle (Handle));
               when others => null;
            end case;
      end case;
      if Input_Length > 0 then
         declare
            Buf : Transfer_Buffer (1 .. Transfer_Bytes) with Import, Address => Object.Loan.Base;
         begin
            Fill (Buf (1 .. Input_Length));
         end;
      end if;
      Object.Pending_Operation := Op;
      Object.Length := (if Op = Read_Data then Read_Length else Input_Length);
      if Uses_Loan then
         Tag := CuBit.Memory_Loans.Call_Lending
           (Object.Endpoint, Msg, Object.Loan, Writable => Writable, Deadline => Wait_Forever);
      else
         Tag := capCall (Object.Endpoint, Msg, Wait_Forever);
      end if;
      Object.Current := Result_Ready;
      Object.Reply_Value := 0;
      Object.Reply_Code := REPLY_IO_ERROR;
      Result := Submitted;
      if Tag = NULL_TAG or else
        Msg.tag.length /=
          (if Op in Open_Existing | Open_Create and Msg.tag.label = REPLY_OK then 2 else 1)
        or else Msg.tag.protocol /= 0 or else Msg.tag.reserved /= 0
      then
         Object.Poisoned := True;
         return;
      end if;
      if Msg.tag.label /= REPLY_OK then
         Object.Reply_Code := Msg.tag.label;
         if Op not in Open_Existing | Open_Create or else
           Msg.tag.label not in REPLY_NOT_FOUND | REPLY_ACCESS_DENIED |
             REPLY_SHARING_VIOLATION | REPLY_NO_SPACE | REPLY_READ_ONLY
         then Object.Poisoned := True; end if;
         return;
      end if;
      if (Op in Read_Data | Write_Data and Msg.words (0) > Unsigned_64 (Object.Length)) or else
        (Op in Close | Resize | Flush and Msg.words (0) /= 0) or else
        (Op in Open_Existing | Open_Create and Msg.words (0) = 0)
      then Object.Poisoned := True; return; end if;
      Object.Reply_Code := REPLY_OK;
      Object.Reply_Value := Msg.words (0);
   end Submit_With_Payload;

   procedure Submit
     (Object : in out Channel; Op : Operation; Handle, Position : Unsigned_64;
      Input : String; Read_Length : Natural; Result : out Submission)
   is
      procedure Copy (Buffer : out Transfer_Buffer) is
      begin
         Buffer := Transfer_Buffer (Input);
      end Copy;
      procedure Send is new Submit_With_Payload (Copy);
   begin
      Send (Object, Op, Handle, Position, Input'Length, Read_Length, Result);
   end Submit;

   procedure Take_Result
     (Object : in out Channel; Output : in out String;
      Code : out Unsigned_32; Value : out Unsigned_64; Taken : out Boolean)
   is
   begin
      Code := REPLY_RECOVERY_REQUIRED;
      Value := 0;
      Taken := False;
      if Object.Current /= Result_Ready then return; end if;
      if Object.Pending_Operation = Read_Data and Object.Reply_Code = REPLY_OK then
         if Object.Reply_Value > Unsigned_64 (Output'Length) then
            Code := REPLY_ERR;
            return;
         end if;
         --  Slice assignment slides indices; no assumption that Output starts
         --  at one, and no borrowed pointer survives this call.
         if Object.Reply_Value > 0 then
            declare
               Buf : Transfer_Buffer (1 .. Transfer_Bytes) with Import, Address => Object.Loan.Base;
            begin
               Output (Output'First .. Output'First + (Natural (Object.Reply_Value) - 1)) :=
                 String (Buf (1 .. Natural (Object.Reply_Value)));
            end;
         end if;
      end if;
      Code := Object.Reply_Code;
      Value := Object.Reply_Value;
      Taken := True;
      Object.Current := (if Object.Poisoned then Failed else Ready);
   end Take_Result;

   procedure Retire (Object : in out Channel; Retirement_Confirmed : out Boolean) is
   begin
      Object.Current := Retired;
      if Object.Has_Grant then
         CuBit.Memory_Loans.Close (Object.Loan);
         Object.Has_Grant := False;
      end if;
      Retirement_Confirmed := True;
   end Retire;
end Storage_Channel;
