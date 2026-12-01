-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's PCI routes: for a PCI_Config region an access waits on, its
-- function's segment, bus, device and function, found as ACPICA's
-- AcpiEvPciConfigRegionSetup and AcpiHwDerivePciId find them.
--
-- @description
-- The root bridge is the region's nearest ancestor whose _HID, or failing
-- that one of whose _CIDs, is PNP0A03 or PNP0A08 (a _HID that cannot be
-- evaluated makes a node no root bridge); with none, the namespace root.
-- Segment and bus are the root bridge's _SEG and _BBN (0 when absent);
-- device and function the region's nearest Device's _ADR. Then each node
-- from below the root bridge down to the region's scope: a Device with an
-- _ADR becomes the function, on the bus that a bridge above it leads to,
-- and if its configuration header says it is a bridge (PCI or CardBus),
-- its primary bus is the function's bus and its secondary bus the one
-- below. Every _HID, _CID, _ADR, _SEG and _BBN is an ordinary execution
-- (Event_Work: an access waits on it), one at a time; Advance is the
-- service loop's. A region removed meanwhile is let go; a configuration
-- byte that cannot be read, a device or function out of range, or a
-- region more than Max_Path nodes below its root bridge refuses the route.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Executions;

package ACPI_Server.Routes
    with SPARK_Mode,
         Abstract_State => Route_State,   --  the region being routed, how far, what it waits for
         Initializes    => Route_State
is

    Max_Path : constant := 32;

    procedure Advance
        with Global => (In_Out => (Route_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

end ACPI_Server.Routes;
