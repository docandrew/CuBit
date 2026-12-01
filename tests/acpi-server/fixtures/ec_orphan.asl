/*
 * acpi.svc startup test: an EC whose _HID is a method and whose region is
 * outside its scope (its _REG then runs on its own, as ACPICA's
 * AcpiEvExecuteOrphanRegMethod), and a Fixed IO descriptor for the
 * command port.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ECORPH", 1)
{
    Scope (\_SB)
    {
        Device (EC0)
        {
            Method (_HID) { Return (EisaId ("PNP0C09")) }
            Name (_CRS, ResourceTemplate ()
            {
                IO (Decode16, 0x0062, 0x0062, 0x00, 0x01)
                FixedIO (0x0066, 0x01)
            })
            Name (ECON, Zero)
            Method (_REG, 2)
            {
                Debug = Concatenate ("EC0 orphan _REG ", ToHexString (Arg0))
                If (Arg0 == 3) { ECON = Arg1 }
            }
        }

        OperationRegion (ERAM, EmbeddedControl, 0, 0xFF)
        Field (ERAM, ByteAcc, NoLock, Preserve) { Offset (0x20), FAN0, 8 }
    }

    Method (TECR)
    {
        If (\_SB.EC0.ECON)
        {
            \_SB.FAN0 = 0x24
            Return (\_SB.FAN0)
        }
        Return (0xFFFF)
    }
}
