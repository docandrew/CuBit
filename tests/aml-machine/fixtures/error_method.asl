/*
 * The hosted-only \_ERR routing (run_aml --error-method), as acpiexec's
 * exception handler does for ASLTS: an AML exception calls
 * \_ERR (code, name, thread); \_ERR returning 0 lets the method go on past
 * the failed operator. Checks the code and name recorded, that execution
 * continued, and that the count of exceptions is exact. Any mismatch
 * counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ERRMETH", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:error_method:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Name (EX01, "")

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EX01 = Arg1
        EXC0++
        Return (0)
    }

    Method (MN00, 0, Serialized)
    {
        Local0 = 1
        Local1 = 0
        Local2 = (Local0 / Local1)

        If (EXC0 != 1)
        {
            ERRS++
        }

        If (EX00 != 0x300C)
        {
            ERRS++
        }

        If (EX01 != "AE_AML_DIVIDE_BY_ZERO")
        {
            ERRS++
        }

        Return (ERRS)
    }
}
