-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's events: the fixed events and General Purpose Events an SCI
-- signals, the GPE methods they run, and the Notify requests AML makes,
-- gathered into one ring for the service's subscribers.
--
-- @description
-- As ACPICA (evgpe.c, evgpeblk.c, evevent.c):
--   * Arming clears every status and enables, then enables the fixed
--     events the FADT says are fixed hardware (power and sleep buttons;
--     GBL for the Global Lock) and each GPE with a method (\_GPE._Lxx or
--     _Exx) that no device's _PRW names (a wake GPE is armed for sleep,
--     not run at work).
--   * On an SCI, a fixed event whose status and enable are set is cleared
--     and recorded (GBL_STS tells the platform firmware let the Global
--     Lock go). A GPE whose status and enable are set is disabled; an edge
--     GPE's status is cleared at once; its method runs as an Event_Work
--     execution, one at a time; after it a level GPE's status is cleared,
--     and the GPE is enabled again. A GPE with no method stays disabled.
--   * Each Notify the machine queued becomes a record in the ring; a Bus
--     Check or Device Check (values 0, 1) also asks for the device table to
--     be rebuilt. A full ring merges a record into one of the same kind,
--     node and value (counting it), and counts what it cannot merge: none
--     is lost unseen.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Devices;
with ACPI_Server.Executions;

package ACPI_Server.Events
    with SPARK_Mode,
         Abstract_State => Event_State,   --  GPE states, the arming's place, the ring
         Initializes    => Event_State
is

    Max_Gpes : constant := 256;   --  _Lxx/_Exx name 00 .. FF

    subtype Gpe_Number is Natural range 0 .. Max_Gpes - 1;

    --  The FADT's facts: GPE1's first number, and which buttons are fixed
    --  hardware (FADT flags PWR_BUTTON, SLP_BUTTON clear), and whether the
    --  FACS has a Global Lock.
    procedure Configure (Gpe1_Base : Gpe_Number; Power_Button, Sleep_Button, Global_Lock : Boolean)
        with Global => (In_Out => Event_State);

    --  Arms the event hardware, after the device table is built (its _PRW
    --  reads can wait like any evaluation): Finished once armed.
    procedure Arm (Finished : out Boolean)
        with Global => (In_Out => (Event_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware),
                        Input  => Devices.Device_State),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    --  An SCI came: reads what fired and starts its handling.
    procedure Handle_SCI
        with Global => (In_Out => (Event_State, ACPI_Server_Platform.Hardware));

    --  Runs the pending GPE methods, finishes those that ended, and takes
    --  the machine's Notify requests into the ring.
    procedure Advance
        with Global => (In_Out => (Event_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    --  Before entering a sleep state (ACPICA's AcpiHwLegacySleep): every
    --  status cleared (WAK_STS too), every GPE disabled, then the GPEs armed
    --  for wake enabled. A _PRW only says a GPE can wake; one is armed only
    --  when asked (ACPICA's AcpiSetGpeWakeMask; Linux arms none by default,
    --  and the power exchange arms none for S5): none is, yet. The fixed
    --  events' enables stay (the power button wakes).
    procedure Arm_For_Sleep
        with Global => (In_Out => (Event_State, ACPI_Server_Platform.Hardware));

    ---------------------------------------------------------------------------
    --  The ring.
    ---------------------------------------------------------------------------

    type Event_Kind is (Notify, Power_Button, Sleep_Button);

    type Event is record
        Kind       : Event_Kind := Notify;
        Node       : Core.Node_Index := Core.No_Node;
        Generation : AML.Word := 0;
        Value      : AML.Word := 0;
        Merged     : Natural := 0;   --  like records merged into this one
    end record;

    procedure Take_Event (Item : out Event; Found : out Boolean)
        with Global => (In_Out => Event_State);

    --  Records that could be neither kept nor merged, in all.
    function Lost return Natural
        with Global => (Input => Event_State);

    --  Whether a Bus or Device Check asked for the device table again
    --  (cleared by Take_Rebuild).
    procedure Take_Rebuild (Wanted : out Boolean)
        with Global => (In_Out => Event_State);

    --  For tests and inspection: whether a GPE is enabled now, and whether
    --  it has a method, is a wake GPE.
    function Enabled (Number : Gpe_Number) return Boolean
        with Global => (Input => Event_State);

    function Wakes (Number : Gpe_Number) return Boolean
        with Global => (Input => Event_State);

    --  Whether GPE Number fired during the latest Handle_SCI call.
    function Last_SCI_Gpe_Fired (Number : Gpe_Number) return Boolean
        with Global => (Input => Event_State);

end ACPI_Server.Events;
