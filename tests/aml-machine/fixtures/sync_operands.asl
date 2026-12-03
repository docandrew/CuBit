/*
 * Run with --error-method. Acquire and Release take a Mutex; Signal, Reset
 * and Wait an Event: anything else is AE_AML_OPERAND_TYPE (ACPICA
 * ARGI_MUTEX, ARGI_EVENT), and Acquire or Wait then yields no value.
 * DerefOf of a Local or Arg holding neither a reference nor a String is
 * AE_TYPE (ACPICA's "unknown class in reference"). Found through ASLTS
 * exceptions/exc_operand2 m4b1. Each expected value is what ACPICA
 * produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SYNCOPND", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:sync_operands:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Mutex (MTX0, 0)
    Event (EVT0)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    /* Checks that exactly Arg0 exceptions arose, the last one Arg1. */
    Method (CHEK, 2)
    {
        If (EXC0 != Arg0)
        {
            ERRS++
        }

        If (Arg0 != 0 && EX00 != Arg1)
        {
            ERRS++
        }

        EXC0 = 0
    }

    Method (M002, 1)
    {
        Local1 = DerefOf (Arg0)
        CHEK (2, 0x3012)
        Release (Arg0)
        CHEK (1, 0x3003)
        Reset (Arg0)
        CHEK (1, 0x3003)
        Signal (Arg0)
        CHEK (1, 0x3003)
        Local1 = Acquire (Arg0, 0)
        CHEK (2, 0x3012)
        Local1 = Wait (Arg0, 0)
        CHEK (2, 0x3012)
    }

    Method (M003, 2)
    {
        Local0 = Acquire (Arg0, 0xFFFF)
        Release (Arg0)
        Signal (Arg1)
        Local0 = Wait (Arg1, 0)
        Reset (Arg1)
        CHEK (0, 0)
    }

    Method (MN00, 0, Serialized)
    {
        Local0 = 7
        Local1 = DerefOf (Local0)
        CHEK (2, 0x3012)
        M002 (0x76543210)
        M003 (MTX0, EVT0)
        Return (ERRS)
    }
}
