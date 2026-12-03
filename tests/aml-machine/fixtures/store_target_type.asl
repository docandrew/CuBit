/*
 * Run with --error-method. A Store (or an operator's result) into a named
 * Device, Event, Mutex, OperationRegion, PowerResource, Processor or
 * ThermalZone, or into a named Package from anything but a Package, is
 * AE_AML_TARGET_TYPE and leaves the object as it was, as ACPICA's
 * AcpiExStoreObjectToNode has it; a Package stored into a Package replaces
 * it, and CopyObject replaces any of them. Found through ASLTS
 * exceptions/exc_result2 m693. Each expected value is what ACPICA
 * produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "STORETGT", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:store_target_type:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Device (DV00)
    {
        Name (_ADR, 0)
    }

    Event (EV00)
    Mutex (MX00, 0)
    Name (PK00, Package (1) { 1 })
    Name (PK01, Package (1) { 1 })

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    /* Stores through a reference, which iasl cannot check. */
    Method (STOR, 1)
    {
        Store (1, Arg0)
    }

    Method (COPY, 1)
    {
        CopyObject ("replaced", Arg0)
    }

    Method (STRP, 1)
    {
        Store (Package (2) { 1, 2 }, Arg0)
    }

    Method (ADDT, 1)
    {
        Add (1, 2, Arg0)
    }

    Method (MN00, 0, Serialized)
    {
        STOR (RefOf (DV00))
        STOR (RefOf (EV00))
        STOR (RefOf (MX00))
        ADDT (RefOf (DV00))
        STOR (RefOf (PK00))

        If (EXC0 != 5 || EX00 != 0x3023)
        {
            ERRS++
        }

        If (ObjectType (DV00) != 6 || ObjectType (EV00) != 7 || ObjectType (MX00) != 9 || SizeOf (PK00) != 1)
        {
            ERRS++
        }

        STRP (RefOf (PK01))

        If (SizeOf (PK01) != 2 || EXC0 != 5)
        {
            ERRS++
        }

        /* CopyObject through the same Arg reference replaces the Device. */
        COPY (RefOf (DV00))

        If (ObjectType (DV00) != 2 || EXC0 != 5)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
