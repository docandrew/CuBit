with Ada.Unchecked_Conversion;
with Interfaces;
with System;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Process_IDs;

package body Desktop_Input_Transfer with SPARK_Mode => Off is
   package MO renames CuBit.Handles.Memory_Objects;
   use type W.Word;
   function To_Word is new Ada.Unchecked_Conversion (System.Address, W.Word);
   function To_Address is new Ada.Unchecked_Conversion (W.Word, System.Address);

   Active_Mem : MO.Memory := MO.No_Memory;

   procedure Acquire
     (Owner : W.Identity; Loan_Id : W.Word;
      Mapping : out W.Word; Acquired : out Boolean)
   is
      pragma Unreferenced (Loan_Id);
      Address : System.Address;
      Mapped_Bytes : Interfaces.Unsigned_64;
   begin
      CuBit.Memory_Loans.Map_Offered
        (From => CuBit.Process_IDs.From_Word (Owner),
         Min_Bytes => W.Byte_Count, Writable => True,
         Mem => Active_Mem, Base => Address, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      Mapping := (if Acquired then To_Word (Address) else 0);
   end Acquire;

   procedure Write
     (Mapping : W.Word; Payload : W.Snapshot_Words; Written : out Boolean)
   is
   begin
      Written := False;
      if Mapping = 0 or else Mapping mod 8 /= 0 or else
        Mapping > W.Word'Last - W.Byte_Count
      then
         return;
      end if;
      declare
         Target : W.Snapshot_Words
           with Import, Address => To_Address (Mapping), Volatile;
      begin
         -- Fixed 320-byte metadata copy. The receiver reads only after its
         -- synchronous reply, never by racing these individual stores.
         Target := Payload;
      end;
      Written := True;
   end Write;

   procedure Return_Loan (Loan_Id : W.Word; Confirmed : out Boolean) is
      pragma Unreferenced (Loan_Id);
   begin
      CuBit.Memory_Loans.Close_Mapped (Active_Mem);
      Confirmed := True;
   end Return_Loan;
end Desktop_Input_Transfer;
