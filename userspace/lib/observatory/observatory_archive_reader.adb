with CuBit.Filesystems;
with CuBit.Memory_Loans;
with CuBit.Messages;
with Compositor_Requests;
with Observatory_Query_Lifetime;
with Observatory_Archive_Stream;
package body Observatory_Archive_Reader with SPARK_Mode => Off is
   use Interfaces;
   use CuBit.Messages;
   package FS renames CuBit.Filesystems;
   package ML renames CuBit.Memory_Loans;
   package L renames Observatory_Query_Lifetime;
   package S renames Observatory_Archive_Stream;
   use type FS.File_Handle, L.Phase;
   type Byte_Page is array (Natural range 0 .. 4095) of Unsigned_8;
   Loan : ML.Buffer;
   Has_Grant : Boolean := False;
   Life : L.State;
   Stream : S.State;
   type Operation is (Opening, Reading, Closing);
   Pending : Operation := Opening;
   Result : Result_Kind := Idle;
   Handle : FS.File_Handle := FS.INVALID_FILE_HANDLE;
   Offset, Requested, Reply_Value : Unsigned_64 := 0;
   Path : constant String := "@nvme:0/work/desktop-trace.cubittrace";
   function Status return Result_Kind is (Result);
   function Cleanup_Pending return Boolean is (Has_Grant);
   procedure Close is
   begin
      Result := Unavailable; L.Fail (Life);
      if Has_Grant then
         ML.Close (Loan);
         Has_Grant := False;
      end if;
   end Close;
   procedure Start (Page : Observatory_Trace_View.Page_Number; Accepted : out Boolean) is
   begin
      Accepted := Result in Idle | Complete | Incomplete and not Has_Grant and
        Handle = FS.INVALID_FILE_HANDLE and L.Status (Life) = L.Idle;
      if not Accepted then return; end if;
      S.Start (Stream, Page); Offset := 0; Pending := Opening; Result := Loading;
   end Start;
   procedure Submit (Sequence : in out Unsigned_64; Now_Us : Unsigned_64) is
      Token : Unsigned_64;
      Accepted : Boolean;
      Msg : Message;
      Tag : MessageTag;
   begin
      if Has_Grant or L.Status (Life) /= L.Idle then Close; return; end if;
      Compositor_Requests.Allocate (Sequence, Token);
      L.Start (Life, Token, Now_Us, Accepted, Budget_Us => Timeout_Us);
      if not Accepted then Close; return; end if;
      if Pending /= Closing then
         ML.Create_Mapped (1, Loan, Has_Grant);
         if not Has_Grant then Close; return; end if;
         declare
            Buffer : Byte_Page with Import, Volatile, Address => Loan.Base;
         begin
            Buffer := [others => 0];
            if Pending = Opening then
               for I in Path'Range loop Buffer (I - Path'First) := Character'Pos (Path (I)); end loop;
            end if;
         end;
      end if;
      case Pending is
         when Opening =>
            Msg := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
            Tag := ML.Call_Lending (Capability, Msg, Loan, Writable => False, Deadline => Deadline_After (2_000));
         when Reading =>
            Requested := Unsigned_64'Min (4096, Unsigned_64 (S.Maximum_Bytes) - Offset + 1);
            Msg := FS.Read_At_Request (Handle, Requested, Offset);
            Tag := ML.Call_Lending (Capability, Msg, Loan, Writable => True, Deadline => Deadline_After (2_000));
         when Closing =>
            Msg := FS.Close_Request (Handle);
            Tag := capCall (Capability, Msg, Deadline_After (2_000));
      end case;
      declare
         Admitted : constant Boolean := Tag /= NULL_TAG and then
           Tag.label = FS.REPLY_OK and then
           Tag.length = (if Pending = Opening then 2 else 1) and then
           Tag.protocol = 0 and then Tag.reserved = 0 and then
           (for all I in 2 .. 3 => Msg.words (I) = 0) and then
           (if Pending /= Opening then Msg.words (1) = 0) and then
           (case Pending is
              when Opening => Msg.words (0) /= 0,
              when Reading => Msg.words (0) <= Requested,
              when Closing => Msg.words (0) = 0);
      begin
         Reply_Value := Msg.words (0);
         L.Receive (Life, Token, Admitted);
      end;
   end Submit;
   procedure Tick (Sequence : in out Unsigned_64; Now_Us : Unsigned_64) is
   begin
      L.Expire (Life, Now_Us);
      if L.Status (Life) = L.Failed then Result := Unavailable; end if;
      if Has_Grant and then L.Status (Life) = L.Failed then
         ML.Close (Loan);
         Has_Grant := False;
      end if;
      if L.Status (Life) = L.Retiring then
         if Has_Grant then
            ML.Revoke_Peers (Loan);
         end if;
         L.Retired (Life, True);
      end if;
      if L.Status (Life) = L.Ready then
         case Pending is
            when Opening => Handle := FS.File_Handle (Reply_Value); Pending := Reading;
            when Reading =>
               if Reply_Value = 0 then S.Finish (Stream); Pending := Closing;
               elsif Reply_Value > Unsigned_64 (S.Maximum_Bytes) - Offset then
                  -- One byte beyond the format limit is sufficient to reject.
                  S.Start (Stream, Observatory_Trace_View.Page (S.Context (Stream)));
                  Pending := Closing;
               else
                  declare
                     Buffer : Byte_Page with Import, Volatile, Address => Loan.Base;
                  begin
                     for I in 0 .. Natural (Reply_Value) - 1 loop S.Append (Stream, Buffer (I)); end loop;
                  end;
                  Offset := Offset + Reply_Value;
               end if;
            when Closing =>
               Handle := FS.INVALID_FILE_HANDLE;
               Result := (if S.Ready (Stream) then Complete else Incomplete);
         end case;
         if Has_Grant then
            ML.Close (Loan);
            Has_Grant := False;
         end if;
         L.Consume (Life);
      end if;
      if Result = Loading and then L.Status (Life) = L.Idle then Submit (Sequence, Now_Us); end if;
   end Tick;
   procedure Take (View : out Observatory_Trace_View.State; Success : out Boolean) is
   begin
      Success := Result = Complete and not Has_Grant and Handle = FS.INVALID_FILE_HANDLE;
      if Success then View := S.Context (Stream);
      else Observatory_Trace_View.Start (View, [others => 0], 0); end if;
   end Take;
end Observatory_Archive_Reader;
