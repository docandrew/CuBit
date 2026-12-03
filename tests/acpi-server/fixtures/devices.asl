/*
 * acpi.svc device table test: each kind of ID as ACPICA gives it: an EISA
 * _HID, a string _HID, a method _HID, a _CID package of EISA and string
 * IDs, a lone _CID, integer and string _UIDs, _ADR, _STA absent (0x0F), a
 * method _STA, a failing _STA (0), a Processor and a Thermal zone.
 * Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "DEVICES", 1)
{
    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Name (_CID, EisaId ("PNP0A03"))
            Name (_UID, Zero)
            Device (GFX0) { Name (_ADR, 0x00020000) }
        }
        Device (BAT0)
        {
            Name (_HID, EisaId ("PNP0C0A"))
            Name (_UID, "BAT-1")
            Method (_STA) { Return (0x1F) }
        }
        Device (TPD0)
        {
            Name (_HID, "ELAN0001")
            Name (_CID, Package () { EisaId ("PNP0C50"), "ACPI0C50" })
            Name (_UID, 0x2A)
        }
        Device (MHID)
        {
            Method (_HID) { Return ("CUBT0001") }
            Method (_STA) { Local1 = Zero
                            Return (1 / Local1) }
        }
    }
    Scope (\_PR) { Processor (CPU0, 0, 0x00000000, 0) { Name (_HID, "ACPI0007") } }
    Scope (\_TZ) { ThermalZone (TZ00) { Name (_UID, 7) } }
}
