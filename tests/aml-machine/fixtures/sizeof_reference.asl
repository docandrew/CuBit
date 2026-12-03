/*
 * Run with --error-method. SizeOf measures what its operand finally names,
 * as ACPICA's AcpiExResolveMultiple finds it: through RefOf and Index
 * references and chains of them; a field unit, buffer field or byte of a
 * Buffer is AE_AML_OPERAND_TYPE. A Return whose operand failed returns
 * nothing at once and reports nothing more; only a caller that uses the
 * result reports AE_AML_NO_RETURN_VALUE. Found through ASLTS
 * complex/result rcopyobject (m689/m020). Each expected value is what
 * ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SIZEOFRF", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:sizeof_reference:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Name (AFTR, 0)

    OperationRegion (R000, SystemMemory, 0x0100, 0x0100)

    Field (R000, ByteAcc, NoLock, Preserve)
    {
        F000, 31
    }

    Name (BUF0, Buffer (6) { 1, 2, 3, 4, 5, 6 })
    Name (PKG0, Package (3) { 1, "ab", Buffer (2) {} })
    Name (STR0, "hello")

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

    Method (SIZE, 1)
    {
        Return (SizeOf (Arg0))
        AFTR++
    }

    Method (MN00, 0, Serialized)
    {
        If (SIZE (RefOf (PKG0)) != 3 || SIZE (Index (PKG0, 1)) != 2)
        {
            ERRS++
        }

        Local0 = RefOf (STR0)
        Local1 = RefOf (Local0)

        If (SizeOf (Local0) != 5 || SizeOf (Local1) != 5)
        {
            ERRS++
        }

        CHEK (0, 0)
        Local2 = SizeOf (F000)
        CHEK (2, 0x3012)

        /* An uninitialized Local is reported as such. */
        If (ERRS == 0x7FFF)
        {
            Local3 = 0
        }

        Local4 = SizeOf (Local3)
        CHEK (2, 0x3012)

        /* The failed Return returns at once, reporting nothing more. */
        SIZE (Index (BUF0, 1))
        CHEK (1, 0x3003)

        If (AFTR != 0)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
