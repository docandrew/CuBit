------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  PCI MSI and MSI-X encodings and programming plans - implementation
------------------------------------------------------------------------------
package body PCI_Message_Interrupts with
   SPARK_Mode => On
is
   function Program_Entry_At
     (Addr_Low, Addr_High, Msg_Data : Unsigned_32; Unmask : Boolean)
      return Entry_Plan
   is
      P : Entry_Plan;
   begin
      P.Writes (1) := (Vector_Control, VECTOR_MASKED);
      P.Writes (2) := (Address_Low, Addr_Low);
      P.Writes (3) := (Address_High, Addr_High);
      P.Writes (4) := (Data, Msg_Data);
      if Unmask then
         P.Writes (5) := (Vector_Control, VECTOR_UNMASKED);
         P.Length := 5;
      else
         P.Length := 4;
      end if;
      return P;
   end Program_Entry_At;

   function Program_Entry
     (Destination : Destination_ID; Vector : Device_Vector; Unmask : Boolean)
      return Entry_Plan
   is (Program_Entry_At (Message_Address (Destination), 0, Message_Data (Vector), Unmask));

   function Mask_Entry return Entry_Plan is
      P : Entry_Plan;
   begin
      P.Writes (1) := (Vector_Control, VECTOR_MASKED);
      P.Length := 1;
      return P;
   end Mask_Entry;

   function Build_MSI_Plan
     (Message_Control               : Unsigned_16;
      Addr_Low, Addr_High, Msg_Data : Unsigned_32;
      Enable                        : Boolean)
      return Config_Plan
   with Post =>
     Disabled_While_Writing (Build_MSI_Plan'Result)
     and then Build_MSI_Plan'Result.Length =
       (if Is_64_Bit (Message_Control) then (if Enable then 5 else 4)
        else (if Enable then 4 else 3))
     and then Disables (Build_MSI_Plan'Result.Writes (1))
     and then Build_MSI_Plan'Result.Writes (2)
                = (Address_Low, MSI_ADDRESS_LOW_OFFSET, Word_32, Addr_Low)
     and then (if not Enable then
                 (for all I in 2 .. Build_MSI_Plan'Result.Length =>
                    Build_MSI_Plan'Result.Writes (I).Register /= Control)
               else
                 Build_MSI_Plan'Result.Writes (Build_MSI_Plan'Result.Length)
                   = (Control, MSI_CONTROL_OFFSET, Word_16,
                      Unsigned_32 (MSI_Enabled_Single (Message_Control)))
                 and then Build_MSI_Plan'Result.Writes (Build_MSI_Plan'Result.Length - 1)
                   = (Data, (if Is_64_Bit (Message_Control) then MSI_DATA_64_OFFSET
                             else MSI_DATA_32_OFFSET), Word_16,
                      Msg_Data and 16#FFFF#))
   is
      P : Config_Plan;
      Data_Word : constant Unsigned_32 := Msg_Data and 16#FFFF#;
      Data_Index : Config_Write_Index;
   begin
      P.Writes (1) :=
        (Control, MSI_CONTROL_OFFSET, Word_16, Unsigned_32 (MSI_Disabled (Message_Control)));
      P.Writes (2) := (Address_Low, MSI_ADDRESS_LOW_OFFSET, Word_32, Addr_Low);
      if Is_64_Bit (Message_Control) then
         P.Writes (3) := (Address_High, MSI_ADDRESS_HIGH_OFFSET, Word_32, Addr_High);
         P.Writes (4) := (Data, MSI_DATA_64_OFFSET, Word_16, Data_Word);
         Data_Index := 4;
      else
         P.Writes (3) := (Data, MSI_DATA_32_OFFSET, Word_16, Data_Word);
         Data_Index := 3;
      end if;
      if Enable then
         P.Writes (Data_Index + 1) :=
           (Control, MSI_CONTROL_OFFSET, Word_16,
            Unsigned_32 (MSI_Enabled_Single (Message_Control)));
         P.Length := Data_Index + 1;
      else
         P.Length := Data_Index;
      end if;
      return P;
   end Build_MSI_Plan;

   function Program_MSI_At
     (Message_Control : Unsigned_16;
      Addr_Low, Addr_High, Msg_Data : Unsigned_32)
      return Config_Plan
   is (Build_MSI_Plan (Message_Control, Addr_Low, Addr_High, Msg_Data, Enable => True));

   function Program_MSI
     (Message_Control : Unsigned_16; Destination : Destination_ID; Vector : Device_Vector)
      return Config_Plan
   is (Program_MSI_At (Message_Control, Message_Address (Destination), 0, Message_Data (Vector)));

   function Prepare_MSI_At
     (Message_Control : Unsigned_16;
      Addr_Low, Addr_High, Msg_Data : Unsigned_32)
      return Config_Plan
   is (Build_MSI_Plan (Message_Control, Addr_Low, Addr_High, Msg_Data, Enable => False));

   function Prepare_MSI
     (Message_Control : Unsigned_16; Destination : Destination_ID; Vector : Device_Vector)
      return Config_Plan
   is (Prepare_MSI_At (Message_Control, Message_Address (Destination), 0, Message_Data (Vector)));

   function Disable_MSI (Message_Control : Unsigned_16) return Config_Plan is
      P : Config_Plan;
   begin
      P.Writes (1) :=
        (Control, MSI_CONTROL_OFFSET, Word_16, Unsigned_32 (MSI_Disabled (Message_Control)));
      P.Length := 1;
      return P;
   end Disable_MSI;
end PCI_Message_Interrupts;
