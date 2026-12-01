with CuBit.Handles.IPC;
with CuBit.Memory_Loans;

package body Config_Object_Replies is
   procedure Save (Handle : out CuBit.Handles.Reply; Saved : out Boolean) is
      Result : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
   begin
      Saved := Result.Saved;
      Handle := (if Result.Saved then Result.Handle else CuBit.Handles.No_Reply);
   end Save;

   procedure Take_Loan
     (Sender    : CuBit.Messages.Process_ID;
      Min_Bytes : Interfaces.Unsigned_64;
      Writable  : Boolean;
      Loan      : out CuBit.Handles.Memory_Objects.Memory;
      Base      : out System.Address;
      Success   : out Boolean)
   is
      Mapped_Bytes : Interfaces.Unsigned_64;
   begin
      CuBit.Memory_Loans.Map_Offered
        (Sender, Min_Bytes, Writable, Loan, Base, Mapped_Bytes, Success);
   end Take_Loan;

   procedure Release_Loan
     (Loan    : in out CuBit.Handles.Memory_Objects.Memory;
      Success : out Boolean)
   is
   begin
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Success := True;
   end Release_Loan;
end Config_Object_Replies;
