/*
 * Run with --error-method. Compile with -f: iasl rejects a Notify of an
 * Integer, which the machine must refuse itself. Notify (Object, Value)
 * as ACPICA's: a Device, Processor or ThermalZone takes one; any other
 * object is AE_AML_OPERAND_TYPE. Requests are queued for the service in
 * order; 300 of them in one method (more than the hosted runner's queue
 * of 256) all go through: the method waits for room rather than drop
 * one. Each expected value is what ACPICA produces. Any mismatch counts
 * in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "NOTIFYQ", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:notify_queue:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Name (INT0, 0)

    Device (DEV0)
    {
    }

    Processor (PRC0, 0, 0, 0)
    {
    }

    ThermalZone (TZ00)
    {
    }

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
        Notify (DEV0, 0x80)
        Notify (PRC0, 0x81)
        Notify (TZ00, 0x82)
        CHEK (0, 0)
        Notify (INT0, 0x80)
        CHEK (1, 0x3003)

        Local0 = 0

        While (Local0 < 300)
        {
            Notify (DEV0, Local0)
            Local0++
        }

        CHEK (0, 0)
        Return (ERRS)
    }
}
