/*
 * acpi.svc events test: GPE methods under \_GPE, wake GPEs named by _PRW
 * (a package and a method) that are not enabled at work, a level and an
 * edge GPE firing with the power button, and Notify (one a Bus Check).
 * Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "EVENTS", 1)
{
    Scope (\_SB)
    {
        Device (BAT0) { Name (_HID, EisaId ("PNP0C0A")) }
        Device (LID0)
        {
            Name (_HID, EisaId ("PNP0C0D"))
            Name (_PRW, Package () { 0x07, 3 })
        }
        Device (XHC0)
        {
            Name (_ADR, 0x00140000)
            Method (_PRW) { Return (Package () { 0x0D, 4 }) }
        }
    }

    Scope (\_GPE)
    {
        Method (_L03) { Debug = "L03"
                        Notify (\_SB.BAT0, 0x80) }
        Method (_E05) { Debug = "E05"
                        Notify (\_SB, 0x00) }
        Method (_L07) { Debug = "L07 (a wake GPE: wrong)" }
        Method (_L0D) { Debug = "L0D (a wake GPE: wrong)" }
        Method (_L1A) { Debug = "L1A (did not fire: wrong)" }
    }
}
