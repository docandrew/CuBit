-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The EC transaction engine over the Embedded Controller's ports.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma SPARK_Mode;

with ACPI_EC_Engine;
with ACPI_Server_Platform.EC_Ports;

private package ACPI_Server_Platform.EC_Engine is new ACPI_EC_Engine
    (Read  => ACPI_Server_Platform.EC_Ports.Read,
     Write => ACPI_Server_Platform.EC_Ports.Write,
     Clock => ACPI_Server_Platform.EC_Ports.Clock,
     Owned => ACPI_Server_Platform.EC_Ports.Owned);
