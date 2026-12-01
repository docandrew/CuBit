-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's HID-over-I2C offers (CuBit.HID_Offer_Exchange,
-- HID_Offer_Payload): after device _INI, each enabled device compatible
-- with PNP0C50 (HID over I2C) is described to devmgr: its I2C connection,
-- its GPIO interrupt, the two controllers they name, and the HID
-- descriptor register its _DSM reports. devmgr checks every claim against
-- its own facts (its PCI inventory, the GPIO controller it admitted) and
-- decides what to launch.
--
-- @description
-- Candidates come from the device table (_HID or _CID PNP0C50 or ACPI0C50,
-- _STA present and enabled). A candidate's _CRS must hold exactly one I2C
-- serial bus connection and exactly one GPIO interrupt connection
-- (Microsoft's HID-over-I2C enumeration rules); its _DSM (UUID
-- 3CDFF6F7-4267-4555-AD05-B30A3D8938DE, revision 1, function 1) answers the
-- descriptor register. The connections' resource sources resolve as ACPI
-- names do (absolute, parent prefixes, or a single segment searched up the
-- scopes). The I2C controller's PCI place is its _ADR (device table) and
-- the _SEG and _BBN of the root bridge it sits under directly
-- (Host_Bridges); anything else is sent unresolved, which devmgr refuses.
-- The GPIO controller must be the one GPIO admission described, whose
-- identity the offer repeats. A candidate that breaks a rule is logged
-- and not offered. At most Max_Offers are kept.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with HID_Offer_Payload;
with ACPI_Server.Executions;
with ACPI_Server.Devices;
with ACPI_Server.Host_Bridges;
with ACPI_Server.GPIO_Admission;
with ACPI_Server_Platform;

package ACPI_Server.HID_Offers
    with SPARK_Mode,
         Abstract_State => Offer_State,
         Initializes    => Offer_State
is

    package HP renames HID_Offer_Payload;

    Max_Offers : constant := 4;

    subtype Offer_Count is Natural range 0 .. Max_Offers;
    subtype Offer_Index is Positive range 1 .. Max_Offers;

    --  Starts a pass over the device table (Epoch: this process's word).
    procedure Start (Epoch : Interfaces.Unsigned_64)
        with Global => (In_Out => Offer_State);

    --  Collects the execution under way if it ended, starts the next read;
    --  Finished once every candidate is read.
    procedure Advance (Finished : out Boolean)
        with Global => (In_Out => (Offer_State, Executions.Execution_State, Executions.Data,
                                   ACPI_Server_Platform.Hardware),
                        Input  => (Devices.Device_State, Host_Bridges.Bridge_State,
                                   GPIO_Admission.Admission_State)),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent;

    function Count return Offer_Count
        with Global => (Input => Offer_State);

    --  Each kept offer was one HID_Offer_Payload accepts when kept (the
    --  sender checks again before encoding).
    function Offer (Index : Offer_Index) return HP.Request
        with Global => (Input => Offer_State),
             Pre    => Index <= Count;

end ACPI_Server.HID_Offers;
