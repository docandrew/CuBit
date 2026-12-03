/*
 * Run with --error-method. An exception in module-level code is reported
 * and the table load goes on past the statement that raised it (ACPICA's
 * AcpiPsParseLoop "ignoring error and continuing table load"): the
 * Buffer's initializer bytes are skipped as data, never run as code, and
 * only the failure and the Buffer's missing size are reported. The Name
 * whose Buffer failed is not declared in CuBit; ACPICA declares it, a
 * Buffer whose arguments could not run, so that is not checked here. Found through ASLTS bdemo 162. Each
 * expected value is what ACPICA produces. Any mismatch counts in ERRS,
 * which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "MODFAIL", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:module_level_failure:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Method (_ERR, 3, NotSerialized)
    {
        If (EXC0 == 0)
        {
            EX00 = Arg0
        }

        EXC0++
        Return (0)
    }

    Name (I000, 10)

    /* Its initializer, run as code, would be Store (One, ...) and others. */
    Name (BUF0, Buffer (I000 / 0)
    {
        0x70, 0x01, 0x5C, 0x49, 0x30, 0x30, 0x31, 0xFF
    })

    Name (AFTR, 0x55)

    Method (MN00, 0, Serialized)
    {
        If (EXC0 != 2 || EX00 != 0x300C)
        {
            ERRS++
        }

        If (AFTR != 0x55)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
