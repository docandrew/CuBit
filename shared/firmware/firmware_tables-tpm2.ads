------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK ACPI "TPM2" table decoder (TCG ACPI Specification rev 1.2/1.4).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Firmware_Tables.TPM2 with SPARK_Mode, Pure is

   Standard_MMIO_Base : constant Address_Value := 16#FED4_0000#;
   MMIO_Window_Bytes  : constant Address_Value := 16#5000#; --  5 localities (20 KiB)

   type Interface_Kind is
     (TIS_FIFO,          --  Start method 6: memory-mapped FIFO (TIS) at 0xFED40000
      CRB,               --  Start method 7: Command Response Buffer
      CRB_ACPI_Start);   --  Start method 8: CRB with ACPI Start fallback

   type Descriptor (Valid : Boolean := False) is record
      case Valid is
         when True =>
            Kind                 : Interface_Kind;
            Platform_Class       : Unsigned_16;
            Start_Method         : Unsigned_32;
            Control_Area_Address : Address_Value;
            MMIO_Base            : Root_Address;
         when False =>
            null;
      end case;
   end record;

   function Decode (Data : Bytes; Last_Address : Address_Value) return Descriptor
     with Post =>
       (if Decode'Result.Valid then
          Decode'Result.MMIO_Base mod 4096 = 0
          and then Decode'Result.MMIO_Base <= Last_Address
          and then Last_Address - Decode'Result.MMIO_Base >= MMIO_Window_Bytes - 1);

end Firmware_Tables.TPM2;
