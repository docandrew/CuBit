/*
 * Run with --error-method. Store's source must be data or a reference
 * (ACPICA's ARGI_DATAREFOBJ): storing a Device, Event, Mutex or Method
 * object (here put in Locals by CopyObject) is AE_AML_OPERAND_TYPE and
 * leaves the target as it was; CopyObject takes any of them. Found through
 * ASLTS exceptions/exc_result2 (m689/m020 NL, LL). Each expected value is
 * what ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "STORESRC", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:store_source_type:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Device (DV00)
    {
        Name (_ADR, 0)
    }

    Event (EV00)
    Mutex (MX00, 0)

    Method (MMM0)
    {
        Return ("abc")
    }

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    Method (MN00, 0, Serialized)
    {
        Local4 = 7
        CopyObject (DV00, Local5)
        CopyObject (EV00, Local6)
        CopyObject (MX00, Local7)
        CopyObject (DerefOf (RefOf (MMM0)), Local1)
        Local4 = Local5
        Local4 = Local6
        Local4 = Local7
        Local4 = Local1

        If (EXC0 != 4 || EX00 != 0x3003 || Local4 != 7)
        {
            ERRS++
        }

        CopyObject (Local1, Local2)

        If (ObjectType (Local5) != 6 || ObjectType (Local2) != 8 || EXC0 != 4)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
