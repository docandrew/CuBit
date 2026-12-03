-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's host-bridge windows for devmgr: each PCI root bridge's _SEG,
-- _BBN and _CRS (ACPI 6.5, 6.5.6 _SEG, 6.5.5 _BBN, 6.2.2 _CRS), decoded by
-- the existing resource decoders (ACPI_Host_Bridge_Resources) and
-- projected into the wire rows devmgr reads (ACPI_Host_Bridge_Wire), with
-- the snapshot header (ACPI_Host_Bridge_Snapshot) each root is sent with.
--
-- @description
-- Once the device table is built, every device whose _HID or _CID is
-- PNP0A03 or PNP0A08 is a root (at most Max_Roots). Its _SEG and _BBN are
-- read when present (absent: segment 0, base bus 0, as ACPI says); its
-- _CRS (a Buffer, at most Max_Source bytes) is decoded whole, or the root
-- is Failed with the reason (an evaluation that failed, no _CRS, the wrong
-- result type, a descriptor the decoders refuse, too many descriptors).
-- These are firmware's claims; devmgr decides what to grant.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Firmware_Tables;
with ACPI_Host_Bridge_Snapshot;
with ACPI_Host_Bridge_Wire;
with ACPI_Server.Devices;
with ACPI_Server.Executions;

package ACPI_Server.Host_Bridges
    with SPARK_Mode,
         Abstract_State => Bridge_State,
         Initializes    => Bridge_State
is

    package S renames ACPI_Host_Bridge_Snapshot;
    package W renames ACPI_Host_Bridge_Wire;

    Max_Roots  : constant := 8;
    Max_Rows   : constant := 64;     --  descriptors of one _CRS
    Max_Source : constant := 2_048;  --  bytes of one _CRS

    subtype Root_Count is Natural range 0 .. Max_Roots;
    subtype Root_Index is Positive range 1 .. Max_Roots;
    subtype Row_Count  is Natural range 0 .. Max_Rows;
    subtype Source_Length is Natural range 0 .. Max_Source;

    --  Starts reading the roots (again, from the start; a pass under way
    --  finishes first).
    procedure Start
        with Global => (In_Out => Bridge_State);

    --  Collects the execution under way if it ended, starts the next read;
    --  Finished once every root is read.
    procedure Advance (Finished : out Boolean)
        with Global => (In_Out => (Bridge_State, Executions.Execution_State, Executions.Data),
                        Input  => Devices.Device_State),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    function Count return Root_Count
        with Global => (Input => Bridge_State);

    --  A root's header (its Root_ID is its index; Sequence 1), its rows and
    --  its _CRS bytes (the rows' source-name offsets point into them).
    function Header (Index : Root_Index) return S.Header
        with Global => (Input => Bridge_State),
             Pre    => Index <= Count;

    function Rows_Of (Index : Root_Index) return Row_Count
        with Global => (Input => Bridge_State),
             Pre    => Index <= Count;

    function Row (Index : Root_Index; Number : Positive) return W.Row
        with Global => (Input => Bridge_State),
             Pre    => Index <= Count and then Number <= Rows_Of (Index);

    function Source_Of (Index : Root_Index) return Source_Length
        with Global => (Input => Bridge_State),
             Pre    => Index <= Count;

    function Source_Byte (Index : Root_Index; Offset : Positive) return Firmware_Tables.Byte
        with Global => (Input => Bridge_State),
             Pre    => Index <= Count and then Offset <= Source_Of (Index);

    --  The root's device node (for the log).
    function Node_Of (Index : Root_Index) return Core.Node_Index
        with Global => (Input => Bridge_State),
             Pre    => Index <= Count;

end ACPI_Server.Host_Bridges;
