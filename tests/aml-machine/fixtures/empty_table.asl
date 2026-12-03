/*
 * Run with --error-method. This fixture is an SSDT, so the runner first
 * loads acpiexec's own DSDT, a table with a header and no body, through
 * the install-then-load path acpi.svc uses (Install_Table, Load_Installed):
 * an empty table loads and runs nothing, as in ACPICA, and the tables
 * after it load too. Found through ASLTS functional/external, whose
 * payload has no DSDT. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "SSDT", 2, "CUBIT", "EMPTYTBL", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:empty_table:MN00:PASS:" })

    Name (LDED, 0x5A)

    Method (MN00, 0, Serialized)
    {
        If (LDED != 0x5A)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
