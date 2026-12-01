-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's startup: the firmware's tables loaded in order, then the
-- namespace initialized as ACPICA's AcpiNsInitializeDevices does it: \_INI,
-- \_SB._INI, _REG for each PCI_Config region, then every device's _STA and
-- _INI, depth first.
--
-- @description
-- Each load and each method is an ordinary execution (Setup_Work), which
-- can wait like any other (on a region, a lock, a Sleep); the walk goes on
-- from where it stood when that one ends. Advance is the service loop's: it
-- collects what ended and starts the next. Order and rules (ACPICA's
-- nsinit.c, evregion.c):
--   * A Device, Processor or Thermal zone is visited only if an _INI lies
--     in its subtree (one whose parent is such a node); other subtrees are
--     skipped whole.
--   * _STA absent: present and functioning. _STA failing: its children are
--     still walked, its _INI not run. Not present but functioning: children
--     walked, no _INI. Neither: the subtree is skipped.
--   * \_SB's own _INI runs before the walk, not in it.
--   * _REG (PCI_Config, connect) runs once per PCI_Config region, from the
--     region's scope; SystemMemory, SystemIO and DataTable regions get none
--     (ACPICA: always available). EC's _REG runs when the EC is set up.
--   * A failing _INI or _REG is logged; the walk goes on.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Executions;
with ACPI_Server.GPIO_Admission;

package ACPI_Server.Startup
    with SPARK_Mode,
         Abstract_State => Startup_State,   --  the tables to load, the walk's place, what it waits for
         Initializes    => Startup_State
is

    Max_Tables : constant := 64;

    --  Adds a table (its handle from Executions.Add_Table) to load, in the
    --  order given: the DSDT first, then the SSDTs (Accepted False: too many).
    procedure Add_Table (Handle : Core.Object_Index; Accepted : out Boolean)
        with Global => (In_Out => Startup_State);

    --  Collects the execution the startup waits for if it ended, and starts
    --  the next step; Finished once the walk is done.
    procedure Advance (Finished : out Boolean)
        with Global => (In_Out => (Startup_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware, GPIO_Admission.Admission_State)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    function Done return Boolean
        with Global => (Input => Startup_State);

end ACPI_Server.Startup;
