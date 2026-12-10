with Interfaces;
with System;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CCL_Native_Bindings;

--  installer.svc over CuBit.Installer_Protocol: one CAP_MEMORY page carries
--  each request's record and each disk's description.
package body CCL_Installer is
   use Interfaces;

   Loan : CuBit.Memory_Loans.Buffer;
   Buffer : System.Address := System.Null_Address;
   Ready : Boolean := False;

   procedure Prepare (Result : out Result_Kind) is
   begin
      if not CuBit.Handles.Valid (CCL_Native_Bindings.Installer) then
         Result := Not_Granted;
         return;
      end if;
      if not Ready then
         CuBit.Memory_Loans.Create_Mapped (1, Loan, Ready);
         if Ready then
            Buffer := Loan.Base;
         end if;
      end if;
      Result := (if Ready then Answered else Unavailable);
   end Prepare;

   Answer_Deadline_Ms : constant := 45_000;

   function Call (Label : Unsigned_32; Words : MessageWords) return Message is
      Msg : Message := (tag => (label => Label, length => IP.Request_Words, protocol => 0,
                                ipc => <>, reserved => 0),
                        authorityTag => 0, words => Words, senderDomain => <>);
   begin
      Msg.tag := capCall (CCL_Native_Bindings.Installer, Msg, Deadline_After (Answer_Deadline_Ms));
      return Msg;
   end Call;

   function Call_Lent (Label : Unsigned_32; Words : MessageWords; Writable : Boolean) return Message is
      Msg : Message := (tag => (label => Label, length => IP.Request_Words, protocol => 0,
                                ipc => <>, reserved => 0),
                        authorityTag => 0, words => Words, senderDomain => <>);
   begin
      Msg.tag := CuBit.Memory_Loans.Call_Lending
        (CCL_Native_Bindings.Installer, Msg, Loan, Writable => Writable,
         Deadline => Deadline_After (Answer_Deadline_Ms));
      return Msg;
   end Call_Lent;

   procedure Disk_Info
     (Number : IP.Disk_Ordinal; Item : out IP.Disk_Record; Present : out Boolean;
      Result : out Result_Kind)
   is
      Reply : Message;
      Valid : Boolean;
   begin
      Item := (others => <>);
      Present := False;
      Prepare (Result);
      if Result /= Answered then
         return;
      end if;
      Reply := Call_Lent (IP.Disk_Info, [Unsigned_64 (Number), 0, 0, 0], Writable => True);
      if Reply.tag.label = IP.Reply_No_Device then
         return;
      elsif Reply.tag.label /= IP.Reply_OK then
         Result := Unavailable;
         return;
      end if;
      declare
         Shared : constant IP.Page with Import, Address => Buffer;
         Copy : constant IP.Page := Shared;
      begin
         IP.Decode_Disk (Copy, Item, Valid);
      end;
      Present := Valid;
      if not Valid then
         Result := Unavailable;
      end if;
   end Disk_Info;

   procedure Start
     (Request : IP.Install_Request; Started : out IP.Start_Result; Result : out Result_Kind)
   is
      Reply : Message;
   begin
      Started := IP.Rejected;
      Prepare (Result);
      if Result /= Answered then
         return;
      end if;
      declare
         Shared : IP.Page with Import, Address => Buffer;
      begin
         Shared := IP.Encode_Install (Request);
      end;
      Reply := Call_Lent (IP.Install, [0, 0, 0, 0], Writable => False);
      if Reply.tag.label /= IP.Reply_OK
        or else Reply.words (0) > IP.Start_Result'Enum_Rep (IP.Start_Result'Last)
      then
         Result := Unavailable;
         return;
      end if;
      Started := IP.Start_Result'Enum_Val (Reply.words (0));
   end Start;

   procedure Status (Progress : out IP.Install_Progress; Result : out Result_Kind) is
      Reply : Message;
      Valid : Boolean;
   begin
      Progress := (others => <>);
      if not CuBit.Handles.Valid (CCL_Native_Bindings.Installer) then
         Result := Not_Granted;
         return;
      end if;
      Reply := Call (IP.Install_Status, [0, 0, 0, 0]);
      Valid := Reply.tag.label = IP.Reply_OK and then Reply.tag.length = IP.Status_Words'Length;
      if Valid then
         IP.Decode_Status
           ([Reply.words (0), Reply.words (1), Reply.words (2), Reply.words (3)],
            Progress, Valid);
      end if;
      Result := (if Valid then Answered else Unavailable);
   end Status;
end CCL_Installer;
