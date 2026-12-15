------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Firmware_Tables.TPM2 with SPARK_Mode is

   Method_TIS_MMIO       : constant Unsigned_32 := 6;
   Method_CRB            : constant Unsigned_32 := 7;
   Method_CRB_ACPI_Start : constant Unsigned_32 := 8;

   function Decode (Data : Bytes; Last_Address : Address_Value) return Descriptor is
      Table   : constant Table_Result := Read_Table (Data, "TPM2");
      P_Class : Unsigned_16;
      Ctrl    : Address_Value := 0;
      Method  : Unsigned_32 := 0;
      Base    : Address_Value;
      Kind    : Interface_Kind;
   begin
      if Table.Status /= Accepted or else Table.Extent < 52 then
         return (Valid => False);
      end if;

      P_Class :=
        Unsigned_16 (Data (Data'First + 36))
        or Shift_Left (Unsigned_16 (Data (Data'First + 37)), 8);

      for I in 0 .. 7 loop
         Ctrl := Ctrl or Shift_Left
           (Address_Value (Data (Data'First + 40 + I)), 8 * I);
      end loop;

      for I in 0 .. 3 loop
         Method := Method or Shift_Left
           (Unsigned_32 (Data (Data'First + 48 + I)), 8 * I);
      end loop;

      if Method = Method_TIS_MMIO then
         Kind := TIS_FIFO;
         if Ctrl = 0 then
            Base := Standard_MMIO_Base;
         else
            Base := Ctrl and (not Address_Value'(16#FFF#));
         end if;
      elsif Method = Method_CRB then
         Kind := CRB;
         if Ctrl < 4096 then
            return (Valid => False);
         end if;
         Base := Ctrl and (not Address_Value'(16#FFF#));
      elsif Method = Method_CRB_ACPI_Start then
         Kind := CRB_ACPI_Start;
         if Ctrl < 4096 then
            return (Valid => False);
         end if;
         Base := Ctrl and (not Address_Value'(16#FFF#));
      else
         return (Valid => False);
      end if;

      if Base = 0 or else (Base mod 4096) /= 0
        or else Base > Last_Address
        or else Last_Address - Base < MMIO_Window_Bytes - 1
      then
         return (Valid => False);
      end if;

      return
        (Valid                => True,
         Kind                 => Kind,
         Platform_Class       => P_Class,
         Start_Method         => Method,
         Control_Area_Address => Ctrl,
         MMIO_Base            => Base);
   end Decode;

end Firmware_Tables.TPM2;
