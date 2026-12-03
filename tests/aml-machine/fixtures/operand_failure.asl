/*
 * Run with --error-method. Reading an uninitialized Local as an operand is
 * AE_AML_UNINITIALIZED_LOCAL once: the operator that needed it fails with
 * it, as ACPICA fails an operator while resolving its operands, and is not
 * reported again for a missing operand; only an outer operator that needed
 * its result reports AE_AML_NO_RETURN_VALUE. Local0++ reports the
 * uninitialized Local, not a type error. Found through ASLTS
 * exceptions/exc m147/m150. Each expected value is what ACPICA produces.
 * Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "OPNDFAIL", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:operand_failure:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    /* Checks that exactly Arg0 exceptions arose, the last one Arg1. */
    Method (CHEK, 2)
    {
        If (EXC0 != Arg0 || EX00 != Arg1)
        {
            ERRS++
        }

        EXC0 = 0
    }

    Method (M000, 1)
    {
        If (Arg0)
        {
            Local0 = 0
        }

        Local0++
        CHEK (1, 0x3005)
        Local5 = Local0 [0]
        CHEK (1, 0x3005)
        Local5 = Local0 + 1
        CHEK (1, 0x3005)
        Local5 = SizeOf (Local0)
        CHEK (2, 0x3012)
    }

    Method (MN00, 0, Serialized)
    {
        M000 (0)
        Return (ERRS)
    }
}
