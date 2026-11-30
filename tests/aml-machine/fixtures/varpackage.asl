/*
 * VarPackage (ACPI 6.5, 19.6.104): a Package whose element count is a
 * TermArg evaluated at run time. Checks the count, the given elements,
 * and a count larger than the initializer list. Any mismatch counts in
 * ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "VARPKG", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:varpackage:MN00:PASS:" })

    Method (MN00, 0, Serialized)
    {
        Local0 = 3
        Local1 = Package (Local0) { 0x10, 0x20 }

        If (SizeOf (Local1) != 3)
        {
            ERRS++
        }

        If (DerefOf (Local1 [1]) != 0x20)
        {
            ERRS++
        }

        Name (P2, Package (Local0 + 1) { 1, 2, 3, 4 })

        If (SizeOf (P2) != 4)
        {
            ERRS++
        }

        If (DerefOf (P2 [3]) != 4)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
