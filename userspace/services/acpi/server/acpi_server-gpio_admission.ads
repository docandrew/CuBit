-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's GPIO bootstrap admission (ACPI-POOL-001 step 1b,
-- CuBit.GPIO_Bootstrap_Exchange): before any device _INI, the identified
-- Intel GPIO controller (_HID INTC1057 or INTC1055) is observed once (its
-- _UID, _STA and _CRS) and described to devmgr (GPIO_Bootstrap_Payload),
-- which may adopt its memory spans as platform-pool members; device _INI
-- (which may touch GPIO pads) waits for the answer.
--
-- @description
-- Run by the startup walk after the tables are loaded. The first device
-- (in namespace order) whose _HID, data or method, is one of the IDs is
-- the controller. _STA absent is 0Fh (Default_STA). _CRS's 32-bit fixed
-- memory ranges are the spans (at most GPIO_Bootstrap_Payload.Max_Spans),
-- its first Extended Interrupt (a consumer, no resource source) the
-- interrupt; other descriptors are not part of the request. The path is
-- the controller's name segments from the root; the table, the one that
-- declared it (AML.Core.Machine.Defining_Table). No _INI has run yet, so
-- the initializer history is empty. A controller whose request would not
-- be valid (no span, a path deeper than the payload holds, an unknown
-- table) is logged and not sent. No controller: nothing to admit.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with GPIO_Bootstrap_Payload;
with ACPI_Server.Executions;
with ACPI_Server_Platform;

package ACPI_Server.GPIO_Admission
    with SPARK_Mode,
         Abstract_State => Admission_State,
         Initializes    => Admission_State
is

    package P renames GPIO_Bootstrap_Payload;

    --  Starts the observation (the startup walk does, once the tables are
    --  loaded). Epoch is this process's own word (CuBit's lifetime stamp).
    procedure Start (Epoch : Interfaces.Unsigned_64)
        with Global => (In_Out => Admission_State);

    --  Collects the execution under way, starts the next read. Finished
    --  once the observation is over and, when there is a request, it was
    --  released (Release) after devmgr's answer.
    procedure Advance (Finished : out Boolean)
        with Global => (In_Out => (Admission_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    --  A request is ready and waits for devmgr's answer.
    function Ready return Boolean
        with Global => (Input => Admission_State);

    function Request return P.Request
        with Global => (Input => Admission_State),
             Pre    => Ready;

    --  devmgr answered (or the request could not be sent): startup goes on.
    procedure Release
        with Global => (In_Out => Admission_State);

    --  The controller was described (a request was ready); HID offers name
    --  it by the same identity (Described_Request) and node.
    function Described return Boolean
        with Global => (Input => Admission_State);

    function Described_Request return P.Request
        with Global => (Input => Admission_State),
             Pre    => Described;

    function Controller_Node return Core.Node_Index
        with Global => (Input => Admission_State);

end ACPI_Server.GPIO_Admission;
