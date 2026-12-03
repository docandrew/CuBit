/*
 * Run with --error-method. Compile with -f: iasl rejects the wrong kinds,
 * as ASLTS's badasl relies on. Acquire takes a Mutex and Wait an Event: given
 * the other kind, each is refused at once (AE_AML_OPERAND_TYPE) and never
 * waits, even with a timeout of for ever (0xFFFF). A machine that waited
 * on the wrong kind blocked for ever here (found through ASLTS
 * complex/badasl m103). Each expected value is what ACPICA produces.
 * Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SYNCKIND", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:sync_object_kinds:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Event (EVT0)
    Mutex (MTX0, 0)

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
        Acquire (EVT0, 0xFFFF)
        CHEK (1, 0x3003)
        Wait (MTX0, 0xFFFF)
        CHEK (1, 0x3003)
        Return (ERRS)
    }
}
