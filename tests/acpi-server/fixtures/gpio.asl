/*
 * acpi.svc GPIO bootstrap admission test: the Intel GPIO controller (its
 * _HID a method answering INTC1057, as some firmware writes it) is observed
 * before any _INI: _UID (a string), _STA absent (0Fh), _CRS's two 32-bit
 * fixed memory ranges and its Extended Interrupt; the path and the table
 * (this DSDT, its OEM table ID) go with it. An _INI that would touch the
 * GPIO registers prints when it runs: after the observation. Expected lines
 * are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT ", "GPIOADMT", 1)
{
    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Device (TPD0)
            {
                Name (_HID, "PNP0C50")
                Method (_INI) { Debug = "TPD0 _INI" }
            }
        }
        Device (GPI0)
        {
            Method (_HID) { Return ("INTC1057") }
            Name (_UID, "GPI0")
            Name (_CRS, ResourceTemplate ()
            {
                Memory32Fixed (ReadWrite, 0xFD6E0000, 0x00010000)
                Memory32Fixed (ReadWrite, 0xFD6D0000, 0x00010000)
                Interrupt (ResourceConsumer, Level, ActiveLow, Shared, , , ) { 0x0000000E }
            })
        }
    }
}
