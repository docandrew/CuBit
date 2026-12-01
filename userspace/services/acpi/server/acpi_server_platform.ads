-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- What acpi.svc's AML machine reaches the platform through: the clock, the
-- operation regions, the FACS Global Lock, and where AML's Debug and Fatal
-- go. One spec, a body per build: the native one drives the hardware the
-- service was granted; the hosted one (tests/acpi-server) simulates it.
--
-- @description
-- A region access the provider cannot make now answers Busy and does
-- nothing; the provider then says, through Ready, when that space can be
-- tried again (the EC finished its transaction, firmware released the
-- Global Lock on GBL_RLS, a PCI region's route is known). The machine never
-- waits itself; the service resumes what waited.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_FADT.Transactions;
with AML;

package ACPI_Server_Platform with SPARK_Mode is

    --  The platform's clock, in AML's 100 ns Timer units.
    function Read_Timer return AML.Word;

    --  One datum of an operation region. Region is the OperationRegion's
    --  node (0 for none), Space its address space ID, Address the datum's.
    procedure Read_Region
        (Region  : Natural;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out AML.Word;
         Outcome : out AML.Region_Outcome);

    procedure Write_Region
        (Region  : Natural;
         Space   : AML.Byte;
         Address : AML.Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : AML.Word;
         Outcome : out AML.Region_Outcome);

    --  The FACS Global Lock (Take, or release): Busy while firmware holds it.
    procedure Global_Lock (Take : Boolean; Outcome : out AML.Region_Outcome);

    --  Whether a space a provider answered Busy for can be tried again.
    function Ready (Space : AML.Byte) return Boolean;

    --  Store (x, Debug) and Fatal (Type, Code, Arg): reported, never acted on.
    procedure Debug_Output (Text : String);
    procedure Report_Fatal (Kind : AML.Byte; Code : AML.Word; Argument : AML.Word);

end ACPI_Server_Platform;
