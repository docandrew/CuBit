-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The Embedded Controller's two ports (data; command, also status) and the
-- register accesses, clock and ownership the EC engine runs on
-- (ACPI_Server_Platform.EC_Engine).
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_EC_Types;
with ACPI_Server_Platform.Devices;

private package ACPI_Server_Platform.EC_Ports
    with SPARK_Mode,
         Abstract_State => (Pair with Part_Of => Hardware),   --  the two ports, once known
         Initializes    => Pair
is

    use type AML.Word;

    function Known return Boolean
        with Global => (Input => Pair);

    --  Sets them once (later calls change nothing).
    procedure Set (Data : Devices.Port_Number; Command : Devices.Port_Number)
        with Global => (In_Out => Pair);

    procedure Read
        (Register : ACPI_EC_Types.Read_Register;
         Value    : out ACPI_EC_Types.Byte;
         Result   : out ACPI_EC_Types.Access_Result)
        with Global => (Input => Pair, In_Out => Devices.State);

    procedure Write
        (Register : ACPI_EC_Types.Write_Register;
         Value    : ACPI_EC_Types.Byte;
         Result   : out ACPI_EC_Types.Access_Result)
        with Global => (Input => Pair, In_Out => Devices.State);

    procedure Clock (Now : out ACPI_EC_Types.Microseconds; Available : out Boolean)
        with Global => (Input => Devices.State);

    --  The service owns the EC alone (no other driver reaches its ports).
    --  Firmware sharing it (_GLK) is not handled yet: see SERVICE-DESIGN.md.
    function Owned return Boolean is (True)
        with Global => null;

    Timer_Units_Per_Microsecond : constant := 10;

    function Microseconds_Now return ACPI_EC_Types.Microseconds is
        (ACPI_EC_Types.Microseconds (Devices.Clock / Timer_Units_Per_Microsecond))
        with Global => (Input => Devices.State);

end ACPI_Server_Platform.EC_Ports;
