package body Block_Script is
   procedure Push
     (Request   : Message;
      Sender    : Process_ID := From_Word (42);
      Loan_Slot : Natural := 1)
   is
   begin
      Queued := Queued + 1;
      Queue (Queued) := (Sender => Sender, Request => Request, Loan_Slot => Loan_Slot);
   end Push;

   function Active_Loan_Slot return Natural is
   begin
      if Taken in 1 .. Queued then
         return Queue (Taken).Loan_Slot;
      end if;
      return 1;
   end Active_Loan_Slot;
end Block_Script;
