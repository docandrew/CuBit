/*
 * acpi.svc request test: results encoded for clients (an integer, a
 * string, a buffer, a nested package), and roles: Inspect may read data
 * and call _BST but not other methods; a stale generation is refused.
 * Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "REQUEST", 1)
{
    Name (NINT, 0x1122)
    Name (NSTR, "AB")
    Name (NBUF, Buffer () { 0xDE, 0xAD })
    Name (NPKG, Package () { 0x07, Package () { "Z" } })
    Scope (\_SB)
    {
        Device (BAT0)
        {
            Name (_HID, EisaId ("PNP0C0A"))
            Method (_BST) { Return (Package () { 1, 2, 3, 4 }) }
            Method (_ON) { Return (0x33) }
        }
    }
}
