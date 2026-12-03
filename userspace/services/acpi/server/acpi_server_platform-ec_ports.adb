-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The Embedded Controller's ports: each register access a byte port access.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body ACPI_Server_Platform.EC_Ports
    with SPARK_Mode,
         Refined_State => (Pair => Ports)
is

    type Port_Pair is record
        Set     : Boolean := False;
        Data    : Devices.Port_Number := 0;
        Command : Devices.Port_Number := 0;
    end record;

    Ports : Port_Pair;

    function Known return Boolean is (Ports.Set)
        with Refined_Global => (Input => Ports);

    procedure Set (Data : Devices.Port_Number; Command : Devices.Port_Number)
        with Refined_Global => (In_Out => Ports)
    is
    begin
        if not Ports.Set then
            Ports := (Set => True, Data => Data, Command => Command);
        end if;
    end Set;

    procedure Read
        (Register : ACPI_EC_Types.Read_Register;
         Value    : out ACPI_EC_Types.Byte;
         Result   : out ACPI_EC_Types.Access_Result)
        with Refined_Global => (Input => Ports, In_Out => Devices.State)
    is
        Datum : AML.Word;
        Done  : Boolean;
    begin
        Devices.Read_Port
            ((case Register is
                  when ACPI_EC_Types.Status_Register => Ports.Command,
                  when ACPI_EC_Types.Data_Register   => Ports.Data),
             ACPI_FADT.Transactions.Byte_Access, Datum, Done);
        Value := ACPI_EC_Types.Byte (Datum mod 2 ** 8);
        Result := (if Done then ACPI_EC_Types.Completed else ACPI_EC_Types.Refused);
    end Read;

    procedure Write
        (Register : ACPI_EC_Types.Write_Register;
         Value    : ACPI_EC_Types.Byte;
         Result   : out ACPI_EC_Types.Access_Result)
        with Refined_Global => (Input => Ports, In_Out => Devices.State)
    is
        Done : Boolean;
    begin
        Devices.Write_Port
            ((case Register is
                  when ACPI_EC_Types.Command_Register => Ports.Command,
                  when ACPI_EC_Types.Data_Register    => Ports.Data),
             ACPI_FADT.Transactions.Byte_Access, AML.Word (Value), Done);
        Result := (if Done then ACPI_EC_Types.Completed else ACPI_EC_Types.Refused);
    end Write;

    procedure Clock (Now : out ACPI_EC_Types.Microseconds; Available : out Boolean) is
    begin
        Now := Microseconds_Now;
        Available := True;
    end Clock;

end ACPI_Server_Platform.EC_Ports;
