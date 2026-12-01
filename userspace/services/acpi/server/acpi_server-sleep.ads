-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's sleep entry (ACPI 6.5, 7.3, 16.1): preparing for a sleep
-- state (\_TTS, the \_Sx sleep types, \_PTS) and entering it through the
-- PM1 control registers, as ACPICA's AcpiEnterSleepStatePrep and
-- AcpiHwLegacySleep.
--
-- @description
-- Prepare: the \_Sn package (its first element is SLP_TYPa, its second
-- SLP_TYPb, or with one element its next byte; none: the state is not
-- supported and nothing runs), then \_TTS (n) if present (as Linux, before
-- the preparation proper), then \_PTS (n) if present; each an ordinary
-- execution. Enter: events armed for sleep (only wake GPEs on, every
-- status cleared), then PM1a and PM1b control written twice: their
-- SLP_TYP, then SLP_TYP with SLP_EN (two writes, as ACPICA, for hardware
-- that needs the type before the enable).
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Events;
with ACPI_Server.Executions;

package ACPI_Server.Sleep
    with SPARK_Mode,
         Abstract_State => Sleep_State,   --  the state being prepared, its sleep types, the step
         Initializes    => Sleep_State
is

    subtype Sleep_Number is Natural range 0 .. 5;   --  S0 .. S5

    type Preparation is (Preparing, Ready, Not_Supported);

    procedure Begin_Prepare (State : Sleep_Number)
        with Global => (In_Out => Sleep_State);

    procedure Advance (Result : out Preparation)
        with Global => (In_Out => (Sleep_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    --  Enters the prepared state (Entered False: not Ready, or a register
    --  could not be written). For S5 the machine powers off on the second
    --  write; this returns only if it did not.
    procedure Enter (Entered : out Boolean)
        with Global => (In_Out => (Sleep_State, Events.Event_State, ACPI_Server_Platform.Hardware));

    --  The sleep types the last preparation read (SLP_TYPa, SLP_TYPb).
    function Type_A_Of return AML.Word
        with Global => (Input => Sleep_State);

    function Type_B_Of return AML.Word
        with Global => (Input => Sleep_State);

end ACPI_Server.Sleep;
