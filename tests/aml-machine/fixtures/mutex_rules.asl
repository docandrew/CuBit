/*
 * Run with --error-method. Mutexes and Serialized methods follow ACPICA's
 * rules for one evaluation: Acquire is refused (AE_AML_MUTEX_ORDER) when
 * the evaluation's sync level is above the Mutex's, and raises it to the
 * Mutex's; its holder may take it again; Release of a Mutex not held is
 * AE_AML_MUTEX_NOT_ACQUIRED, and of one whose level is not the current
 * one AE_AML_MUTEX_ORDER. Calling a Serialized method whose SyncLevel is
 * below the current level is refused; a Serialized method may call itself.
 * Found through ASLTS exceptions/exc m142 and functional/synchronization.
 * Each expected value is what ACPICA produces. Any mismatch counts in
 * ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "MUTEXRUL", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:mutex_rules:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Name (DEPT, 0)

    Mutex (MX01, 1)
    Mutex (MX03, 3)
    Mutex (MX05, 5)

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

    Method (S002, 0, Serialized, 2)
    {
        Local0 = Acquire (MX01, 0)
        Release (MX01)
    }

    Method (S007, 0, Serialized, 7)
    {
        S002 ()
    }

    Method (S004, 1, Serialized, 4)
    {
        DEPT++

        If (Arg0)
        {
            S004 (Arg0 - 1)
        }
    }

    Method (MN00, 0, Serialized)
    {
        /* Up the levels, again at the top, then refused going down. */
        If (Acquire (MX01, 0xFFFF) != 0 || Acquire (MX05, 0) != 0 || Acquire (MX05, 0) != 0)
        {
            ERRS++
        }

        CHEK (0, 0)
        Local0 = Acquire (MX03, 0)
        CHEK (2, 0x3012)

        /* MX01 is not the newest; MX05 twice, then not held. */
        Release (MX01)
        CHEK (1, 0x3015)
        Release (MX05)
        Release (MX05)
        CHEK (0, 0)
        Release (MX05)
        CHEK (1, 0x3016)
        Release (MX01)
        CHEK (0, 0)

        /* Level 7 calling level 2: refused; recursion is allowed. */
        S007 ()
        CHEK (1, 0x3015)
        S004 (2)

        If (DEPT != 3)
        {
            ERRS++
        }

        CHEK (0, 0)
        Return (ERRS)
    }
}
