/*
 * Run with --error-method --threads 2 (acpiexec: thr,2,1): two executions
 * each call MN00 (2, id, index) over one namespace, switching only where
 * one blocks.
 *
 * - A Mutex held across a Sleep by one execution makes the other's Acquire
 *   wait: with a short timeout it times out (True); with none it gets the
 *   Mutex once released and sees what the holder wrote under it.
 * - MKNM is NotSerialized but declares a name and sleeps inside: both
 *   executions call it at once. Auto-serialization (ACPICA's
 *   AcpiDsAutoSerializeMethod) makes the second wait, so neither gets
 *   AE_ALREADY_EXISTS.
 *
 * Each expected value is what ACPICA produces. Any mismatch counts in
 * ERRS, which MN00 returns; any exception counts in EXC0.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "THRLOCKS", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:thread_locks:MN00:PASS:" })

    Name (EXC0, 0)
    Name (DONE, 0)
    Name (SEEN, 0)
    Mutex (MTX0, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EXC0++
        Return (0)
    }

    Method (MKNM, 1, NotSerialized)
    {
        Name (TEMP, 0)
        TEMP = Arg0
        Sleep (20)

        If (TEMP != Arg0)
        {
            ERRS++
        }
    }

    Method (MN00, 3, NotSerialized)
    {
        If (Arg2 == 0)
        {
            /* First in: hold the Mutex across a Sleep. */
            Acquire (MTX0, 0xFFFF)
            Sleep (100)
            SEEN = 0x5A
            Release (MTX0)
        }
        Else
        {
            /* Runs once the first sleeps: the Mutex is held. */
            If (!Acquire (MTX0, 10))
            {
                ERRS++
                Release (MTX0)
            }

            If (Acquire (MTX0, 0xFFFF))
            {
                ERRS++
            }

            If (SEEN != 0x5A)
            {
                ERRS++
            }

            Release (MTX0)
        }

        MKNM (Arg2)
        DONE++

        If (EXC0 != 0)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
