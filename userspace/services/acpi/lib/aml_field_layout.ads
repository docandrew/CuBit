pragma Ada_2022;
with AML_Decode;
with ACPI_PCI_Config_Reads;
with ACPI_FADT.Transactions;
-- Geometry only: supplied register geometry is NOT an authorization token.
package AML_Field_Layout with SPARK_Mode, Pure is
   use type AML_Decode.Integer_Value;
   use type AML_Decode.Byte;
   use type ACPI_FADT.Transactions.Access_Width;
   Bits_Per_Byte : constant := 8;
   Memory_Space : constant AML_Decode.Byte := 0;
   IO_Space : constant AML_Decode.Byte := 1;
   PCI_Config_Space : constant AML_Decode.Byte := 2;
   Embedded_Control_Space : constant AML_Decode.Byte := 3;
   System_CMOS_Space : constant AML_Decode.Byte := 5;
   CMOS_Last_Cell : constant AML_Decode.Integer_Value := 255;
   EC_Last_Cell : constant AML_Decode.Integer_Value := 255;
   IO_Last_Address : constant AML_Decode.Integer_Value := 16#FFFF#;
   type Field_Form is (Ordinary_Field, Bank_Field, Index_Field);
   subtype PCI_Route is ACPI_PCI_Config_Reads.Route;
   type Region_Geometry is record
      Space : AML_Decode.Byte := Memory_Space;
      Base, Length : AML_Decode.Integer_Value := 0;
      PCI : PCI_Route;
   end record;
   function Domain_Valid (Item : Region_Geometry) return Boolean is
     (if Item.Space = PCI_Config_Space then
        Item.PCI.Known and then Item.Base < ACPI_PCI_Config_Reads.Function_Bytes
        and then Item.Length /= 0
        and then Item.Length <= ACPI_PCI_Config_Reads.Function_Bytes - Item.Base
      else not Item.PCI.Known);
   type Field_Geometry is record
      Region : Region_Geometry;
      Bit_Offset, Bit_Length : AML_Decode.Integer_Value := 0;
      Flags, Effective_Access, Attribute, Access_Length : AML_Decode.Byte := 0;
      Form : Field_Form := Ordinary_Field;
      Has_Connection : Boolean := False;
   end record;
   -- Logical field extent only; this grants no register or provider access.
   function Exceeds_Region (Field : Field_Geometry) return Boolean is
     (Field.Bit_Length /= 0 and then
       (Field.Region.Length = 0 or else
        Field.Bit_Offset > AML_Decode.Integer_Value'Last - (Field.Bit_Length - 1) or else
        (Field.Bit_Offset + (Field.Bit_Length - 1)) / Bits_Per_Byte >= Field.Region.Length));
   type Register_Geometry is record
      Region : Region_Geometry;
      Byte_Offset : AML_Decode.Integer_Value := 0;
      Width : ACPI_FADT.Transactions.Access_Width := ACPI_FADT.Transactions.Byte_Access;
   end record;
   -- Total decision. Never returns an address, register ID or capability.
   function Admitted (Field : Field_Geometry; Register : Register_Geometry;
      Allow_Locked_Read : Boolean := False; Allow_Locked_Fields : Boolean := False)
      return Boolean with Global => null,
      Post => (if Admitted'Result then
         Field.Form = Ordinary_Field and then not Field.Has_Connection
         and then Field.Region = Register.Region
         and then Field.Region.Length /= 0
         and then Field.Region.Space in Memory_Space | IO_Space | PCI_Config_Space | Embedded_Control_Space | System_CMOS_Space
         and then Domain_Valid (Field.Region)
         and then (if Register.Width = ACPI_FADT.Transactions.Qword_Access
           then Field.Region.Space = Memory_Space)
         and then (if Field.Region.Space = Embedded_Control_Space then
           Register.Width = ACPI_FADT.Transactions.Byte_Access
           and then Field.Region.Base <= EC_Last_Cell
           and then Field.Region.Length - 1 <= EC_Last_Cell - Field.Region.Base)
         and then (if Field.Region.Space = System_CMOS_Space then
           Register.Width = ACPI_FADT.Transactions.Byte_Access
           and then Field.Effective_Access = 1
           and then (Field.Flags and 16#0F#) = 1
           and then Field.Region.Base <= CMOS_Last_Cell
           and then Field.Region.Length - 1 <= CMOS_Last_Cell - Field.Region.Base)
         and then Field.Bit_Offset mod Bits_Per_Byte = 0
         and then Field.Bit_Offset / Bits_Per_Byte = Register.Byte_Offset
         and then Field.Bit_Length = AML_Decode.Integer_Value
           (Bits_Per_Byte * ACPI_FADT.Transactions.Octets (Register.Width))
         and then Field.Attribute = 0 and then Field.Access_Length = 0
         and then Field.Region.Base <= AML_Decode.Integer_Value'Last - (Field.Region.Length - 1)
         and then Register.Byte_Offset < Field.Region.Length
         and then AML_Decode.Integer_Value (ACPI_FADT.Transactions.Octets (Register.Width))
           <= Field.Region.Length - Register.Byte_Offset
         and then ACPI_FADT.Transactions.Aligned
           (Field.Region.Base + Register.Byte_Offset, Register.Width));
end AML_Field_Layout;
