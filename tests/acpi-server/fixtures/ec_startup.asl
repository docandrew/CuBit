/*
 * acpi.svc startup test: the Embedded Controller found by its _HID, its
 * ports from its _CRS (IO 0x62, then 0x66), and _REG (EmbeddedControl,
 * connect) for its region after the device walk, as Linux's DSDT EC probe:
 * its _INI still sees ECON 0, and afterwards AML reaches the EC.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ECSTART", 1)
{
    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Device (LPCB)
            {
                Name (_ADR, 0x001F0000)
                Device (EC0)
                {
                    Name (_HID, EisaId ("PNP0C09"))
                    Name (_CRS, ResourceTemplate ()
                    {
                        IO (Decode16, 0x0062, 0x0062, 0x00, 0x01)
                        IO (Decode16, 0x0066, 0x0066, 0x00, 0x01)
                    })
                    Name (ECON, Zero)
                    Method (_REG, 2)
                    {
                        Debug = Concatenate ("EC0 _REG ", ToHexString (Arg0))
                        If (Arg0 == 3) { ECON = Arg1 }
                    }
                    Method (_INI) { Debug = Concatenate ("EC0 _INI ECON ", ToHexString (ECON)) }
                    OperationRegion (ERAM, EmbeddedControl, 0, 0xFF)
                    Field (ERAM, ByteAcc, NoLock, Preserve) { Offset (0x10), BAT0, 8 }
                }
            }
        }
    }

    Method (TECR)
    {
        If (\_SB.PCI0.LPCB.EC0.ECON)
        {
            \_SB.PCI0.LPCB.EC0.BAT0 = 0x42
            Return (\_SB.PCI0.LPCB.EC0.BAT0)
        }
        Return (0xFFFF)
    }
}
