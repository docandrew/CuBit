pragma Ada_2022;
with Interfaces;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
package body ACPI_Runtime_Query_Grants with SPARK_Mode => Off is
   package MO renames CuBit.Handles.Memory_Objects;
   Held_Mem : MO.Memory := MO.No_Memory;

   procedure Acquire_Writable_Grant
     (Loan : ACPI_Query_Admission.Loan_Reference; Expected_Owner : CuBit.Process_IDs.Process_ID;
      Byte_Length : ACPI_Passive_Query.Word; Address : out System.Address; Accepted : out Boolean) is
      pragma Unreferenced (Loan);
      Mapped_Bytes : Interfaces.Unsigned_64;
   begin
      Address := System.Null_Address;
      Accepted := False;
      if MO.Valid (Held_Mem) then return; end if;
      CuBit.Memory_Loans.Map_Offered
        (From => Expected_Owner,
         Min_Bytes => Interfaces.Unsigned_64 (Byte_Length),
         Writable => True,
         Mem => Held_Mem,
         Base => Address,
         Mapped_Bytes => Mapped_Bytes,
         OK => Accepted);
   end Acquire_Writable_Grant;

   procedure Return_Grant (Loan : ACPI_Query_Admission.Loan_Reference; Accepted : out Boolean) is
      pragma Unreferenced (Loan);
   begin
      if MO.Valid (Held_Mem) then
         CuBit.Memory_Loans.Close_Mapped (Held_Mem);
      end if;
      Accepted := True;
   end Return_Grant;
end ACPI_Runtime_Query_Grants;
