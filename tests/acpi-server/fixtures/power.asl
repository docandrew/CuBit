/*
 * acpi.svc power sources test: a lid (PNP0C0D, open), an AC adapter
 * (ACPI0003, online), a battery with _BIX (revision 1) and _BST
 * (discharging), a battery not present (_STA without bit 4), and a battery
 * with only _BIF (in mA and mAh) and _BST (charging). Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "POWER", 1)
{
    Scope (\_SB)
    {
        Device (LID0)
        {
            Name (_HID, EisaId ("PNP0C0D"))
            Method (_LID) { Return (One) }
        }
        Device (ADP1)
        {
            Name (_HID, "ACPI0003")
            Method (_PSR) { Return (One) }
        }
        Device (BAT0)
        {
            Name (_HID, EisaId ("PNP0C0A"))
            Name (_UID, One)
            Method (_STA) { Return (0x1F) }
            Method (_BIX)
            {
                Return (Package ()
                {
                    1, 0, 50000, 48000, 1, 11400, 2500, 500, 120, 95000,
                    0xFFFFFFFF, 0xFFFFFFFF, 1000, 1000, 100, 100,
                    "MODEL", "SERIAL", "LION", "OEM", 0
                })
            }
            Method (_BST) { Return (Package () { 1, 10000, 36500, 11000 }) }
        }
        Device (BAT1)
        {
            Name (_HID, EisaId ("PNP0C0A"))
            Name (_UID, 2)
            Method (_STA) { Return (0x0F) }
        }
        Device (BAT2)
        {
            Name (_HID, EisaId ("PNP0C0A"))
            Name (_UID, 3)
            Method (_BIF)
            {
                Return (Package ()
                {
                    1, 4000, 3900, 1, 11100, 400, 100, 10, 10, "M", "S", "T", "O"
                })
            }
            Method (_BST) { Return (Package () { 2, 500, 3000, 12000 }) }
        }
    }
}
