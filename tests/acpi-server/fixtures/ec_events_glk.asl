/*
 * acpi.svc EC events test: ec_events with a nonzero _GLK on the EC: the
 * service's own QR_EC transactions hold the Global Lock (ACPI 6.5, 6.5.9),
 * so while firmware holds the FACS lock they wait, and run once firmware
 * lets it go. Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ECEVGLK", 1)
{
    Scope (\_SB)
    {
        Device (BAT0) { Name (_HID, EisaId ("PNP0C0A")) }
        Device (EC0)
        {
            Name (_HID, EisaId ("PNP0C09"))
            Name (_GLK, One)
            Name (_CRS, ResourceTemplate ()
            {
                IO (Decode16, 0x0062, 0x0062, 0x00, 0x01)
                IO (Decode16, 0x0066, 0x0066, 0x00, 0x01)
            })
            Name (_GPE, 0x16)
            Method (_Q20) { Debug = "Q20"
                            Notify (\_SB.BAT0, 0x81) }
            Method (_Q31) { Debug = "Q31" }
        }
    }
}
