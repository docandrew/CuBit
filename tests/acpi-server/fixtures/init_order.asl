/*
 * acpi.svc startup test: the order of \_INI, \_SB._INI, _REG and each
 * device's _STA and _INI, against acpiexec's own initialization of the
 * same table (run_tests.sh compares the Debug lines). Covers: a device
 * with no _INI below it (skipped whole, its _STA never run); _STA absent
 * (present); not present but functioning (children walked, no _INI);
 * neither (subtree skipped); _STA failing (children walked, no _INI); a
 * Processor and a Thermal zone; _REG for a PCI_Config region and none
 * for SystemMemory; \_SB's _INI before the walk and not in it.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "INITORD", 1)
{
    Method (_INI) { Debug = "root _INI" }

    Scope (\_SB)
    {
        Method (_INI) { Debug = "_SB _INI" }

        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Method (_STA) { Debug = "PCI0 _STA"
                            Return (0x0F) }
            Method (_INI) { Debug = "PCI0 _INI" }
            Method (_REG, 2) { Debug = Concatenate ("PCI0 _REG ", ToHexString (Arg0)) }
            OperationRegion (PCFG, PCI_Config, 0, 0x100)
            OperationRegion (MEMR, SystemMemory, 0x2000, 0x10)

            Device (DEV1)
            {
                Name (_ADR, 0x00010000)
                Method (_INI) { Debug = "DEV1 _INI" }
            }

            Device (NINI)   /* nothing below has an _INI: never visited */
            {
                Name (_ADR, 0x02)
                Method (_STA) { Debug = "NINI _STA (wrong)"
                                Return (0x0F) }
            }

            Device (FUNC)   /* not present, functioning: children only */
            {
                Name (_ADR, 0x03)
                Method (_STA) { Debug = "FUNC _STA"
                                Return (0x08) }
                Method (_INI) { Debug = "FUNC _INI (wrong)" }
                Device (KID1) { Name (_ADR, 0x01) Method (_INI) { Debug = "KID1 _INI" } }
            }

            Device (GONE)   /* neither: subtree skipped */
            {
                Name (_ADR, 0x04)
                Method (_STA) { Debug = "GONE _STA"
                                Return (0x00) }
                Device (KID2) { Name (_ADR, 0x02) Method (_INI) { Debug = "KID2 _INI (wrong)" } }
            }

            Device (FAIL)   /* _STA fails: children walked, no _INI */
            {
                Name (_ADR, 0x05)
                Method (_STA) { Debug = "FAIL _STA"
                                Local1 = Zero
                                Local0 = 1 / Local1
                                Return (0x0F) }
                Method (_INI) { Debug = "FAIL _INI (wrong)" }
                Device (KID3) { Name (_ADR, 0x03) Method (_INI) { Debug = "KID3 _INI" } }
            }
        }

        Device (DEV2) { Name (_HID, "CUBT0002") Method (_INI) { Debug = "DEV2 _INI" } }
    }

    Scope (\_PR) { Processor (CPU0, 0, 0x00000000, 0) { Method (_INI) { Debug = "CPU0 _INI" } } }
    Scope (\_TZ) { ThermalZone (TZ00) { Method (_INI) { Debug = "TZ00 _INI" } } }
}
