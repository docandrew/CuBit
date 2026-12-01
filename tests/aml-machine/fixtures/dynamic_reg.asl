/*
 * Run with --error-method. Once the namespace is initialized, an
 * OperationRegion a method creates in a space with a handler has its
 * scope's _REG (space, 1) run before the next statement, as ACPICA's
 * AcpiEvInitializeRegion does; a region declared at load time does not
 * (its _REG runs from the service's startup walk). Found through ASLTS
 * bdemo 217. Each expected value is what ACPICA produces. Any mismatch
 * counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "DYNREG", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:dynamic_reg:MN00:PASS:" })

    Name (REGS, 0)
    Name (SPAC, 0xFF)
    Name (CONN, 0xFF)

    /* Arg0 must equal Arg1. */
    Method (SAME, 2)
    {
        If (Arg0 != Arg1)
        {
            ERRS++
        }
    }

    Device (DEV0)
    {
        Name (_HID, "CUBT0001")

        Method (_REG, 2)
        {
            SPAC = Arg0
            CONN = Arg1
            REGS++
        }

        OperationRegion (R000, SystemMemory, 0x1000, 0x10)
    }

    Method (M000, 0, Serialized)
    {
        Method (_REG, 2)
        {
            SPAC = Arg0
            CONN = Arg1
            REGS++
        }

        OperationRegion (R001, SystemIO, 0x80, 1)
        SAME (REGS, 1)
        SAME (SPAC, 1)
        SAME (CONN, 1)
    }

    Method (MN00, 0, Serialized)
    {
        /* DEV0's region, declared at load, ran no _REG here. */
        SAME (REGS, 0)
        M000 ()
        SAME (REGS, 1)
        Return (ERRS)
    }
}
