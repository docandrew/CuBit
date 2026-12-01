pragma Ada_2022;
with CuBit.Process_IDs;
with ACPI_Protocol;
with ACPI_Passive_Query;
with ACPI_Passive_Query.Pages;
package ACPI_Query_Admission with SPARK_Mode, Pure is
   package PID renames CuBit.Process_IDs;
   package Wire renames ACPI_Passive_Query;
   package Pages renames ACPI_Passive_Query.Pages;
   type Loan_Reference is record
      Word : Wire.Word := 0;
   end record;
   use type Wire.Word;
   function Valid_Wire (Word : Wire.Word) return Boolean is (Word /= 0);
   function Encode (Item : Loan_Reference) return Wire.Word is (Item.Word);
   function Decode (Word : Wire.Word) return Loan_Reference is ((Word => Word));
   type Outcome is (Admitted, Denied, Malformed, Invalid_Sender,
                    Invalid_Reference, Invalid_Extent);
   type Query is record
      Sender : PID.Process_ID := PID.No_Process;
      Loan : Loan_Reference;
      Length : Wire.Word := 0;
   end record;
   type Decision (Status : Outcome := Malformed) is record
      case Status is
         when Admitted => Value : Query;
         when others => null;
      end case;
   end record;
   use type PID.Process_ID;
   function Admit
     (Sender : PID.Process_ID; Stamp : ACPI_Protocol.Role_Tag; Decoded : Boolean;
      Reference_Word, Declared_Length, Request_Capacity, Response_Capacity : Wire.Word)
      return Decision
     with Global => null,
       Post => (if not ACPI_Protocol.Is_Observer (Stamp) then Admit'Result.Status = Denied)
         and then (if Admit'Result.Status = Admitted then
           Decoded and then ACPI_Protocol.Is_Observer (Stamp)
           and then Admit'Result.Value.Sender = Sender and then PID.Is_Process (Sender)
           and then Valid_Wire (Reference_Word)
           and then Encode (Admit'Result.Value.Loan) = Reference_Word
           and then Admit'Result.Value.Length = Declared_Length
           and then Declared_Length >= Pages.Frame_Byte_Count
           and then Declared_Length <= Wire.Word (Natural'Last)
           and then Declared_Length <= Request_Capacity
           and then Declared_Length <= Response_Capacity);
end ACPI_Query_Admission;
