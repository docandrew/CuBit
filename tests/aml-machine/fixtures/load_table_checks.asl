/*
 * Run with --error-method. LoadTable's checks, in ACPICA's order
 * (AcpiExLoadTableOp, AcpiTbFindTable): an OEMID over 6 characters is
 * AE_AML_STRING_LIMIT; a Signature that is not a name segment is
 * AE_BAD_SIGNATURE; no matching table yields 0 without an exception; a
 * RootPath with a segment over four characters is AE_BAD_PATHNAME, and a
 * ParameterPath that names nothing AE_NOT_FOUND; a table already loaded
 * (this DSDT) is AE_ALREADY_EXISTS. Found through ASLTS functional/table
 * TLT0.tste and exceptions/exc_tbl TLT1.tst9/tstc. Each expected value is
 * what ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "LOADTBL", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:load_table_checks:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Name (PLDT, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    /* Checks that exactly Arg0 exceptions arose, the last one Arg1. */
    Method (CHEK, 2)
    {
        If (EXC0 != Arg0 || (Arg0 != 0 && EX00 != Arg1))
        {
            ERRS++
        }

        EXC0 = 0
    }

    Method (MN00, 0, Serialized)
    {
        LoadTable ("DSDT", "TOOLONGID", "", "\\", "", 1)
        CHEK (1, 0x3011)
        LoadTable ("ds", "", "", "\\", "", 1)
        CHEK (1, 0x2001)

        If (LoadTable ("XYZW", "", "", "\\", "", 1) != 0)
        {
            ERRS++
        }

        CHEK (0, 0)
        LoadTable ("DSDT", "", "", "\\ABCDE", "", 1)
        CHEK (1, 0x1003)
        LoadTable ("DSDT", "", "", "\\", "\\NONE", 1)
        CHEK (1, 0x0005)
        LoadTable ("DSDT", "", "", "\\", "\\PLDT", 1)
        CHEK (1, 0x0007)

        If (PLDT != 0)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
