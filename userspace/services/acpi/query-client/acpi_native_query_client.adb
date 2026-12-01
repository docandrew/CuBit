pragma Ada_2022;
with Interfaces;with CuBit.Messages;with CuBit.Handles.IPC;with CuBit.Handles.Memory_Objects;
with ACPI_Query_Client_Session;
package body ACPI_Native_Query_Client is
   package T renames ACPI_Query_Transport;
   package P renames ACPI_Passive_Query.Pages;
   package H renames CuBit.Handles;
   package MO renames H.Memory_Objects;
   package M renames CuBit.Messages;
   use type M.Call_Ending, MO.ABI.Outcome;
   type Aligned_Page is array(Natural range 0..Page_Bytes-1) of P.Byte with Alignment=>Page_Bytes,Volatile_Components;
   Page:Aligned_Page:=[others=>0];
   Active_Mem:MO.Memory:=MO.No_Memory;
   procedure Store(Data:P.Byte_Array;Accepted:out Boolean) is
   begin
      Accepted:=Data'Length=Page_Bytes and CuBit.Handles.Valid(Endpoint);if not Accepted then return;end if;
      for I in Page'Range loop Page(I):=Data(Data'First+I);end loop;
   end Store;
   procedure Create(Loan:out MO.Memory;Accepted:out Boolean) is
      Res:MO.ABI.Outcome;
   begin
      Loan:=MO.No_Memory;
      Res:=MO.Wrap_Owned(MO.Own_Process,Page'Address,1,True,Loan,Grant=>True);
      Accepted:=Res=MO.ABI.Done and then MO.Valid(Loan);
      if Accepted then Active_Mem:=Loan; end if;
   end Create;
   procedure Call(Loan:MO.Memory;Extent,Deadline:T.Word;Reply:out T.Packet;Answered:out Boolean) is
      Request:constant T.Packet:=T.Encode_Request(1,Extent);
      Message:M.Message:=M.NULL_MESSAGE;
      Res:H.IPC.Call_Result;
      Tag:M.MessageTag;
   begin
      Message.tag.label:=Interfaces.Unsigned_32(Request.Label);
      Message.tag.length:=Interfaces.Unsigned_8(Request.Length);
      Message.words:=M.MessageWords(Request.Data);
      Res:=H.IPC.Call_With(Endpoint,Message,Deadline,[1=>H.IPC.Copied(MO.Copy(Loan,H.Read_Write))],Capacity=>0);
      Tag:=Res.Tag;
      Answered:=M.Ending_Of(Tag)=M.Call_Answered;
      Reply:=(Label=>T.Message_Label(Tag.label),Length=>T.Header_Byte(Tag.length),
        Flags=>T.Header_Byte(M.Flag_Byte(Tag)),Reserved=>T.Reserved_Field(Tag.reserved),
        Data=>T.Words(Message.words));
   end Call;
   procedure Revoke(Loan:MO.Memory;Accepted:out Boolean) is
      pragma Unreferenced(Loan);
      Closed:Boolean;
      pragma Unreferenced(Closed);
   begin
      if MO.Valid(Active_Mem) then
         Accepted:=MO.Revoke(Active_Mem)=MO.ABI.Done;
         Closed:=MO.Close(Active_Mem);
         Active_Mem:=MO.No_Memory;
      else
         Accepted:=True;
      end if;
   end Revoke;
   function Confirmed(Loan:MO.Memory)return Boolean is
      pragma Unreferenced(Loan);
   begin
      return not MO.Valid(Active_Mem);
   end Confirmed;
   procedure Copy(Data:out P.Byte_Array;Accepted:out Boolean) is
   begin
      Accepted:=Data'Length=Page_Bytes;Data:=[others=>0];if not Accepted then return;end if;
      for I in Page'Range loop Data(Data'First+I):=Page(I);end loop;
   end Copy;
   package Session is new ACPI_Query_Client_Session(Page_Bytes,MO.Memory,MO.No_Memory,
      Store,Create,Call,Revoke,Confirmed,Copy);
   procedure Start(Request_Data:P.Byte_Array;Deadline:T.Word;Accepted:out Boolean) renames Session.Start;
   procedure Progress(Did_Work:out Boolean) renames Session.Progress;
   function Status return ACPI_Query_Client_Lifetime.Phase renames Session.Status;
   function Cleanup_Pending return Boolean renames Session.Cleanup_Pending;
   procedure Take(Value:out Report;Data:out Buffer;Taken:out Boolean) renames Session.Take;
end ACPI_Native_Query_Client;
