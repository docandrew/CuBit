-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's PCI interrupt routing (ACPI 6.5, 6.2.13 _PRT; 6.2.14 PCI
-- interrupt link devices; 5.8.1 _PIC): which GSI each PCI device's INTx
-- pin reaches, with its trigger and polarity, as Linux's acpi_pci_irq and
-- pci_link resolve it.
--
-- @description
-- Once the namespace's startup and the device table are done: \_PIC (1)
-- (the APIC model) if the firmware has it, so _PRT describes APIC routing;
-- then every device with a _PRT (root bridges, and the bridges below them)
-- has it read. A row names a device (its _ADR's device number), a pin
-- (INTA .. INTD), and either a GSI (source 0, the index is the GSI) or a
-- link device and an index selecting a resource descriptor of its _CRS.
-- Each link's _CRS is read once; that descriptor (Extended Interrupt, or
-- the small IRQ form) gives the GSI (its first interrupt), trigger,
-- polarity and sharing. A link
-- that answers no interrupt, or that the decoders refuse, leaves its rows
-- unresolved (logged; no _PRS/_SRS allocation is made, which only the PIC
-- model needs). At most Max_Routes rows are kept.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Devices;
with ACPI_Server.Executions;

package ACPI_Server.Interrupt_Routes
    with SPARK_Mode,
         Abstract_State => Route_State,
         Initializes    => Route_State
is

    Max_Routes : constant := 256;

    subtype Route_Count is Natural range 0 .. Max_Routes;
    subtype Route_Index is Positive range 1 .. Max_Routes;

    subtype Device_Number is AML.Word range 0 .. 31;
    subtype Pin_Number    is AML.Word range 0 .. 3;   --  INTA .. INTD

    type Route is record
        Bridge     : Core.Node_Index := Core.No_Node;   --  the device whose _PRT holds the row
        Device     : Device_Number := 0;
        Pin        : Pin_Number := 0;
        Link       : Core.Node_Index := Core.No_Node;   --  No_Node: a fixed GSI
        Index      : AML.Word := 0;                     --  the link's _CRS descriptor
        Resolved   : Boolean := False;
        GSI        : AML.Word := 0;
        Edge       : Boolean := False;                  --  else level
        Active_Low : Boolean := False;                  --  else active high
        Shared     : Boolean := False;
    end record;

    --  Starts reading the routes (again, from the start; a pass under way
    --  finishes first).
    procedure Start
        with Global => (In_Out => Route_State);

    --  Collects the execution under way if it ended, starts the next read;
    --  Finished once every route is read.
    procedure Advance (Finished : out Boolean)
        with Global => (In_Out => (Route_State, Executions.Execution_State, Executions.Data),
                        Input  => Devices.Device_State),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    function Count return Route_Count
        with Global => (Input => Route_State);

    function Get (Index : Route_Index) return Route
        with Global => (Input => Route_State),
             Pre    => Index <= Count;

    --  Rows the table had no room for.
    function Dropped return Natural
        with Global => (Input => Route_State);

end ACPI_Server.Interrupt_Routes;
