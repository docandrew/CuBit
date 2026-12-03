/*
 * acpi.svc EC events test: the EC's GPE (its _GPE, 0x16) fires with two
 * events queued in the EC (0x20, 0x31): each QR_EC answer runs its _Qxx,
 * until the EC has none (QR_EC answers 0); then the GPE is enabled again.
 * Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ECEVENT", 1)
{
    Scope (\_SB)
    {
        Device (BAT0) { Name (_HID, EisaId ("PNP0C0A")) }
        Device (EC0)
        {
            Name (_HID, EisaId ("PNP0C09"))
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
