/*
 * acpi.svc sleep test: preparing S5 (\_S5 types, \_TTS, \_PTS in that
 * order) and entering it (PM1 control written with SLP_TYP, then with
 * SLP_EN; no GPE left enabled: a _PRW GPE can wake, but none is armed);
 * S3 has no \_S3: not supported.
 * Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SLEEP", 1)
{
    Name (\_S5, Package () { 0x05, 0x05, Zero, Zero })
    Method (_TTS, 1) { Debug = Concatenate ("TTS ", ToHexString (Arg0)) }
    Method (_PTS, 1) { Debug = Concatenate ("PTS ", ToHexString (Arg0)) }

    Scope (\_SB)
    {
        Device (LID0)
        {
            Name (_HID, EisaId ("PNP0C0D"))
            Name (_PRW, Package () { 0x07, 3 })
        }
    }

    Scope (\_GPE)
    {
        Method (_L03) { Debug = "L03" }
        Method (_L07) { Debug = "L07" }
    }
}
