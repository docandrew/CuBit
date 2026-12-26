-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc natively: its start (the firmware's tables from the snapshot,
-- the FADT's fixed hardware, ACPI mode, the namespace's startup, the
-- device table, the events armed, the SCI opened) and its one loop
-- (requests, the SCI, the executions), until a Stop.
--
-- @description
-- One thread. Each turn: a kernel notice (a Stop ends the loop), the SCI
-- (its events read, the line acknowledged), the service's own work (the
-- startup walk, the device table, the events, PCI routes, the executions
-- a turn each), a request, and otherwise a wait until the next timed
-- wake, the SCI or a request. Requests served: power.svc's exchange
-- (CuBit.Power_Event_Exchange: Button_Watch, Prepare_To_Sleep,
-- Enter_Sleep_State), answered at once or kept (Save_Reply) and answered
-- when their work ends.
-------------------------------------------------------------------------------
pragma Ada_2022;

package ACPI_Server_Native is

    --  Runs the service via CuBit.Foundation.Service; Stopped: it ended on a Stop.
    procedure Run (Stopped : out Boolean);

end ACPI_Server_Native;
