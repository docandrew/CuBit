-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The state of the hosted devices under acpi.svc's platform
-- (acpi_server_platform-devices.adb here), open to the tests: the
-- simulated EC's cells, the FACS lock word, the event registers and the
-- word writes to them (PM1 control: sleep entry, GBL_RLS).
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;
with AML;

package Simulated_Hardware is

    EC_Cells : array (AML.Byte) of AML.Byte := [others => 0];

    --  Events the simulated EC holds for QR_EC (16#84#), first to last; it
    --  sets SCI_EVT while it holds one (ACPI 6.5, 12.2.1, 12.3.5).
    Max_EC_Queries : constant := 16;

    EC_Queries     : array (1 .. Max_EC_Queries) of AML.Byte := [others => 0];
    EC_Query_Count : Natural range 0 .. Max_EC_Queries := 0;

    --  WR_EC commands the simulated EC carried out.
    EC_Writes : Natural := 0;

    --  Owned bit 1 (value 2), pending bit 0 (value 1): ACPI 6.5, 5.2.10.1.
    Lock_Word : Interfaces.Unsigned_32 := 0;

    --  The CMOS: 256 cells (two banks), each pair's index register as last
    --  written (bit 7 is NMI's mask), and the writes AML made (cell, value).
    CMOS_Cells    : array (AML.Byte) of AML.Byte := [others => 0];
    CMOS_Index    : array (Boolean) of AML.Byte := [others => 0];   --  True: the extended pair
    Max_CMOS_Writes : constant := 16;

    type CMOS_Write is record
        Cell  : AML.Byte := 0;
        Value : AML.Byte := 0;
    end record;

    CMOS_Writes      : array (1 .. Max_CMOS_Writes) of CMOS_Write;
    CMOS_Write_Count : Natural range 0 .. Max_CMOS_Writes := 0;

    --  Steps of the EC's status register reads that report IBF (input
    --  buffer full) before each byte is taken: a slow EC.
    EC_Slowness : Natural := 0;

    --  Idle turns firmware keeps the FACS lock for (0: it does not hold it).
    Firmware_Lock_Turns : Natural := 0;

    --  The fixed event registers (PM1 event and GPE blocks) as ports
    --  Event_Base ..: a status byte clears the bits written as 1 (ACPI 6.5,
    --  4.8.1); others hold what is written. Tests raise status bits here.
    Event_Base : constant := 16#400#;
    Event_Size : constant := 16#40#;

    subtype Event_Offset is Natural range 0 .. Event_Size - 1;

    Event_Ports : array (Event_Offset) of AML.Byte := [others => 0];
    Status_Byte : array (Event_Offset) of Boolean := [others => False];

    --  Word writes to the event ports, in order (PM1 control: the sleep
    --  entry's two writes).
    Max_Word_Writes : constant := 16;

    type Word_Write is record
        Port  : Natural := 0;
        Datum : AML.Word := 0;
    end record;

    Word_Writes : array (1 .. Max_Word_Writes) of Word_Write;
    Word_Count  : Natural range 0 .. Max_Word_Writes := 0;

    --  The PCI-to-PCI bridges: their place, and the bus below them.
    type Bridge is record
        Bus, Device, Func : Natural;
        Secondary         : Natural;
    end record;

    Bridges : constant array (1 .. 1) of Bridge := [1 => (Bus => 16#10#, Device => 28, Func => 0, Secondary => 16#20#)];

    Header_Type_Offset   : constant := 16#0E#;
    Primary_Bus_Offset   : constant := 16#18#;
    Secondary_Bus_Offset : constant := 16#19#;
    PCI_Bridge_Header    : constant := 1;

    --  A function's configuration byte (the simulation's, read only): a
    --  bridge's header type and buses; else, by the offset's place in its
    --  DWORD, the bus, device, function, and offset: a DWORD read at 0 shows
    --  which function the route reached.
    function Config_Byte (Bus : Natural; Device : Natural; Func : Natural; Offset : Natural) return AML.Byte is
        (if (for some B of Bridges => B.Bus = Bus and then B.Device = Device and then B.Func = Func)
           and then Offset in Header_Type_Offset | Primary_Bus_Offset | Secondary_Bus_Offset
         then (case Offset is
                   when Header_Type_Offset => PCI_Bridge_Header,
                   when Primary_Bus_Offset => AML.Byte (Bus),
                   when others => AML.Byte (Bridges (1).Secondary))
         elsif Offset = Header_Type_Offset then 0
         else (case Offset mod 4 is
                   when 0 => AML.Byte (Bus mod 256),
                   when 1 => AML.Byte (Device mod 256),
                   when 2 => AML.Byte (Func mod 256),
                   when others => AML.Byte (Offset mod 256)));

end Simulated_Hardware;
