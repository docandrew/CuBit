-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's power sources: the lid (PNP0C0D _LID), the AC adapter
-- (ACPI0003 _PSR) and the batteries (PNP0C0A _STA, _BIX or else _BIF,
-- _BST), sampled by ordinary executions into the cached views the observer
-- pages are encoded from (ACPI_Cached_Power_Values,
-- ACPI_Cached_Battery_Values).
--
-- @description
-- Found from the device table (ACPI_Server.Devices) once it is built. A
-- sampling pass reads every source in turn, one execution at a time; a
-- pass is wanted at the start, when a source's device is notified (0x80
-- status, 0x81 information), and when a reader asks for values younger
-- than the last pass. A pass that ends publishes both views with a new
-- generation, the time it ended stamped on them. Nothing is guessed: a
-- method that fails or answers what its decoder refuses leaves its source
-- Failure (or the battery Acquisition_Failed with the reason), never a
-- made-up value.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Cached_Battery_Values;
with ACPI_Cached_Power_Values;
with ACPI_Source_Paths;
with ACPI_Server.Devices;
with ACPI_Server.Executions;
with ACPI_Server_Platform;

package ACPI_Server.Power_Sources
    with SPARK_Mode,
         Abstract_State => Source_State,
         Initializes    => Source_State
is

    --  Finds the sources in the device table (once it is built; again after
    --  a rebuild), and wants a pass.
    procedure Discover
        with Global => (In_Out => Source_State, Input => Devices.Device_State);

    --  A source's device was notified, or a reader wants fresher values.
    procedure Want_Pass
        with Global => (In_Out => Source_State);

    --  Whether Node is one of the sources' devices (its Notify wants a pass).
    function Is_Source (Node : Core.Node_Index) return Boolean
        with Global => (Input => Source_State);

    --  Collects the execution under way if it ended, starts the next read.
    procedure Advance
        with Global => (In_Out => (Source_State, Executions.Execution_State, Executions.Data),
                        Input  => ACPI_Server_Platform.Hardware),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    --  A pass is under way or wanted.
    function Busy return Boolean
        with Global => (Input => Source_State);

    --  The published views (their Revision is the generation they were
    --  published in) and the generation itself (0 before the first pass).
    function Power return ACPI_Cached_Power_Values.Snapshot
        with Global => (Input => Source_State);

    function Batteries return ACPI_Cached_Battery_Values.View
        with Global => (Input => Source_State);

    function Generation return ACPI_Cached_Power_Values.Generation
        with Global => (Input => Source_State);

    --  Canonical namespace paths (e.g. "\_SB_.PCI0.LPCB.EC0_.BAT0") captured
    --  when the published views were stamped (observer page 23).
    function AC_Path return ACPI_Source_Paths.Path
        with Global => (Input => Source_State);

    function Battery_Path (Index : ACPI_Cached_Battery_Values.Slot) return ACPI_Source_Paths.Path
        with Global => (Input => Source_State);

end ACPI_Server.Power_Sources;
