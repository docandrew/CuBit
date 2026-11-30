/*
 * Run with --error-method. A String converts implicitly to an Integer as
 * ACPICA's AcpiUtImplicitStrtoul64 does: leading white space, a 0x prefix
 * and leading zeros are skipped, then hex digits up to the first other
 * character, at most as many as the integer width holds. A Match start
 * index past the package is AE_AML_PACKAGE_LIMIT. Found through ASLTS
 * exceptions/exc m153/m155. The strings sit in a package so iasl cannot
 * fold the conversions at compile time. Each expected value is what ACPICA
 * produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "STRTOINT", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:string_integer:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Name (STRS, Package ()
    {
        "0x1111", "  0X00ab", "0000000000000000000012", "12345678901234567", "xyz", "\t7"
    })

    Name (VALS, Package ()
    {
        0x1111, 0xAB, 0x12, 0x1234567890123456, 0, 7
    })

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    Method (MN00, 0, Serialized)
    {
        Local1 = 0

        While (Local1 < SizeOf (STRS))
        {
            Local0 = DerefOf (STRS [Local1])

            If ((Local0 + 0) != DerefOf (VALS [Local1]))
            {
                ERRS++
            }

            Local1++
        }

        Local0 = Match (Package (1) { 0 }, MTR, 0, MTR, 0, 1)

        If (EXC0 != 2 || EX00 != 0x3012)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
