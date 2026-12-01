-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The raw hardware under acpi.svc's platform: ports, physical memory, PCI
-- configuration space, the FACS lock word, the clock and the log. One spec,
-- a body per build: the native one goes through the launch grant's handles
-- (each enforces its own range in the kernel); the hosted one
-- (tests/acpi-server) simulates the hardware.
--
-- @description
-- Every policy is the platform's (ACPI_Server_Platform's body, SPARK and
-- shared by both builds): these only move data, and say when they could
-- not (Done False: no grant covers it, or the hardware refused). None of
-- them waits, and each returns (Always_Terminates: assumed of each body).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

private package ACPI_Server_Platform.Devices
    with SPARK_Mode,
         Abstract_State => (State with Part_Of => Hardware),   --  the granted hardware, and the log
         Initializes    => State
is

    use type Interfaces.Unsigned_16;

    subtype Port_Number is Interfaces.Unsigned_16;

    --  A PCI function's place, as ECAM addresses it.
    Max_Bus      : constant := 255;
    Max_Device   : constant := 31;
    Max_Function : constant := 7;
    Config_Bytes : constant := 4_096;   --  one function's extended configuration space

    subtype Bus_Number      is Natural range 0 .. Max_Bus;
    subtype Device_Number   is Natural range 0 .. Max_Device;
    subtype Function_Number is Natural range 0 .. Max_Function;
    subtype Config_Offset   is Natural range 0 .. Config_Bytes - 1;
    subtype Segment_Number  is Interfaces.Unsigned_16;

    --  The clock, in AML's 100 ns Timer units: monotonic.
    function Clock return AML.Word
        with Global => (Input => State);

    procedure Read_Port
        (Port  : Port_Number;
         Width : ACPI_FADT.Transactions.Access_Width;
         Datum : out AML.Word;
         Done  : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    procedure Write_Port
        (Port  : Port_Number;
         Width : ACPI_FADT.Transactions.Access_Width;
         Datum : AML.Word;
         Done  : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    --  Physical memory the grant covers (NVS, the FACS page, MMIO the
    --  tables describe), mapped by the body as needed.
    procedure Read_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Done    : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    procedure Write_Memory
        (Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Done    : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    --  One function's configuration space, through the ECAM window the
    --  grant holds for its segment (read only).
    procedure Read_Config
        (Segment : Segment_Number;
         Bus     : Bus_Number;
         Device  : Device_Number;
         Func    : Function_Number;
         Offset  : Config_Offset;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Done    : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    --  The FACS Global Lock word: whether there is one, a read, and one
    --  atomic compare-and-exchange (Swapped: the word was Expected and is
    --  now Replacement; Seen: what it held). Done False: the exchange may
    --  or may not have happened.
    function Has_Lock_Word return Boolean
        with Global => (Input => State);

    procedure Read_Lock_Word (Item : out Interfaces.Unsigned_32; Done : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    procedure Exchange_Lock_Word
        (Expected    : Interfaces.Unsigned_32;
         Replacement : Interfaces.Unsigned_32;
         Seen        : out Interfaces.Unsigned_32;
         Swapped     : out Boolean;
         Done        : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    --  Sets GBL_RLS (PM1 control): firmware waiting for the lock may take it.
    procedure Signal_Lock_Release (Done : out Boolean)
        with Global => (In_Out => State),
             Always_Terminates;

    --  A line for the service log.
    procedure Log (Text : String)
        with Global => (In_Out => State),
             Always_Terminates;

end ACPI_Server_Platform.Devices;
