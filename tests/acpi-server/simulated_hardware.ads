-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The state of the hosted devices under acpi.svc's platform
-- (acpi_server_platform-devices.adb here), open to the tests: the
-- simulated EC's cells, the FACS lock word and firmware's hold on it, and
-- how many times the platform signalled GBL_RLS.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with AML;

package Simulated_Hardware is

    EC_Cells : array (AML.Byte) of AML.Byte := [others => 0];

    --  WR_EC commands the simulated EC carried out.
    EC_Writes : Natural := 0;

    --  Owned bit 1 (value 2), pending bit 0 (value 1): ACPI 6.5, 5.2.10.1.
    Lock_Word       : Interfaces.Unsigned_32 := 0;
    Release_Signals : Natural := 0;

    --  Steps of the EC's status register reads that report IBF (input
    --  buffer full) before each byte is taken: a slow EC.
    EC_Slowness : Natural := 0;

    --  Idle turns firmware keeps the FACS lock for (0: it does not hold it).
    Firmware_Lock_Turns : Natural := 0;

    --  A function's configuration byte (the simulation's, read only).
    function Config_Byte (Device : Natural; Func : Natural; Offset : Natural) return AML.Byte is
        (AML.Byte ((Device * 8 + Func + Offset) mod 256));

end Simulated_Hardware;
