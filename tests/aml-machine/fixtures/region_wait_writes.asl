/*
 * Run with --error-method. Hosted runner only: its space 0x99 waits as an
 * EC does (every other access is answered Busy: nothing done), and space
 * 0x9A reads how many accesses were really done at each address of 0x99.
 * Stores to field units are made after their operator computes, one a
 * step, and a store that meets Busy goes on from where it stopped: Store,
 * Increment (a read, then a write), Divide (two targets), CopyObject, a
 * store through an Arg holding a reference, DerefOf of a reference to a
 * field, and an IndexField write (the index register written before each
 * datum) each do every datum exactly once, with the right values, and the
 * method sees no exception. Any mismatch counts in ERRS, which MN00
 * returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "REGWAITW", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:region_wait_writes:MN00:PASS:" })

    Name (EXC0, 0)

    OperationRegion (WRGN, 0x99, 0, 0x20)
    OperationRegion (CRGN, 0x9A, 0, 0x20)

    Field (WRGN, ByteAcc, NoLock, Preserve)
    {
        W0, 16,
        W1, 8,
        W2, 8,
        W3, 8,
        W4, 8,
        W5, 8,
        W6, 8,
        Offset (0x10),
        IDX0, 8,
        DAT0, 8
    }

    IndexField (IDX0, DAT0, ByteAcc, NoLock, Preserve)
    {
        IFW0, 16
    }

    Field (CRGN, ByteAcc, NoLock, Preserve)
    {
        C0, 8, C1, 8, C2, 8, C3, 8, C4, 8, C5, 8, C6, 8, C7, 8,
        Offset (0x10),
        CIDX, 8,
        CDAT, 8
    }

    Method (_ERR, 3, NotSerialized)
    {
        EXC0++
        Return (0)
    }

    /* Stores through its Arg: the caller passed a reference to a field. */
    Method (PUTA, 1, NotSerialized)
    {
        Arg0 = 0x77
    }

    Method (MN00, 0, Serialized)
    {
        W0 = 0x1234
        W1++
        W1++
        Divide (17, 5, W2, W3)
        CopyObject (0x5A, W4)
        PUTA (RefOf (W5))
        Local0 = DerefOf (RefOf (W6))
        IFW0 = 0xBEEF

        /* Every datum done once: two increments are a read and a write each. */
        If (C0 != 1 || C1 != 1 || C2 != 4 || C3 != 1 || C4 != 1 || C5 != 1 || C6 != 1 || C7 != 1)
        {
            ERRS++
        }

        If (CIDX != 2 || CDAT != 2)
        {
            ERRS++
        }

        /* And the right values. */
        If (W0 != 0x1234 || W1 != 2 || W2 != 2 || W3 != 3 || W4 != 0x5A || W5 != 0x77 || Local0 != 0)
        {
            ERRS++
        }

        If (EXC0 != 0)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
