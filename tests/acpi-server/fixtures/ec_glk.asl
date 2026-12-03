/*
 * acpi.svc startup test: ec_startup's Embedded Controller with a nonzero
 * _GLK (ACPI 6.5, 6.5.9): each EC transaction holds the Global Lock, so
 * while firmware holds the FACS lock an EC field access waits until
 * firmware lets it go, where ec_startup's goes ahead.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ECGLK", 1)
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
                    Name (_GLK, One)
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
