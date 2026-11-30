/*
 * Run with --error-method. Sleep and a Wait that times out take at least
 * their time on the Timer (100 ns ticks); an Event counts its signals,
 * each Wait takes one (yielding 0) and Reset forgets them; with none, a
 * Wait times out (True). A Stall over 255 microseconds is
 * AE_AML_OPERAND_VALUE, as in ACPICA. The machine never waits itself: it
 * stops blocked and the runner resumes it. Found through ASLTS
 * complex/operand M031/M033/M06B/M06D. Each expected value is what ACPICA
 * produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SLEEPWT", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:sleep_wait:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    Method (MN00, 0, Serialized)
    {
        Event (EVT0)

        /* Sleep (20 ms) and a 20 ms Wait each take at least 200000 ticks. */
        Local0 = Timer
        Sleep (20)
        Local1 = Timer

        If ((Local1 - Local0) < 200000)
        {
            ERRS++
        }

        Local0 = Timer
        Local2 = Wait (EVT0, 20)
        Local1 = Timer

        If (Local2 == 0 || (Local1 - Local0) < 200000)
        {
            ERRS++
        }

        /* Two signals satisfy two Waits; the third times out at once. */
        Signal (EVT0)
        Signal (EVT0)

        If (Wait (EVT0, 0) != 0 || Wait (EVT0, 0) != 0 || Wait (EVT0, 0) == 0)
        {
            ERRS++
        }

        Signal (EVT0)
        Reset (EVT0)

        If (Wait (EVT0, 0) == 0)
        {
            ERRS++
        }

        Stall (50)
        Local3 = 300
        Stall (Local3)

        If (EXC0 != 1 || EX00 != 0x3004)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
