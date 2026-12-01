pragma Ada_2022;
with System;
with CuBit.Process_IDs;
with ACPI_Query_Admission;
with ACPI_Passive_Query.Pages;
generic
   with procedure Acquire_Writable_Grant
     (Loan : ACPI_Query_Admission.Loan_Reference; Expected_Owner : CuBit.Process_IDs.Process_ID;
      Byte_Length : ACPI_Passive_Query.Word; Address : out System.Address; Accepted : out Boolean);
   with procedure Return_Grant (Loan : ACPI_Query_Admission.Loan_Reference; Accepted : out Boolean);
package ACPI_Grant_Byte_IO with SPARK_Mode => Off is
   package Wire renames ACPI_Passive_Query;
   package Pages renames ACPI_Passive_Query.Pages;
   package Admission renames ACPI_Query_Admission;
   package Processes renames CuBit.Process_IDs;
   type Acquisition is private;
   No_Acquisition : constant Acquisition;
   function Active (Item : Acquisition) return Boolean;
   procedure Acquire
     (Loan : Admission.Loan_Reference; Expected_Owner : Processes.Process_ID;
      Byte_Length : Wire.Word; Item : out Acquisition; Accepted : out Boolean);
   procedure Copy_In (Item : Acquisition; Data : out Pages.Byte_Array; Accepted : out Boolean);
   procedure Copy_Out (Item : Acquisition; Data : Pages.Byte_Array; Accepted : out Boolean);
   procedure Release (Loan : Admission.Loan_Reference; Item : in out Acquisition; Accepted : out Boolean);
private
   type Acquisition is record
      Held : Boolean := False;
      Loan : Admission.Loan_Reference;
      Address : System.Address := System.Null_Address;
      Length : Wire.Word := 0;
   end record;
   No_Acquisition : constant Acquisition := (others => <>);
   function Active (Item : Acquisition) return Boolean is (Item.Held);
end ACPI_Grant_Byte_IO;
