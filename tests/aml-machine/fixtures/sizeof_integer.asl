/*
 * SizeOf an Integer is the integer width in bytes (8 in a revision 2
 * table), as in ACPICA (AcpiGbl_IntegerByteWidth); a field unit passed as
 * an Arg is read first, so a narrow one sizes as an Integer and a wide one
 * as a Buffer. Found through ASLTS complex/misc m120/m122. Each expected
 * value is what ACPICA produces. Any mismatch counts in ERRS, which MN00
 * returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SIZEOFIN", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:sizeof_integer:MN00:PASS:" })

    OperationRegion (R000, SystemMemory, 0x0100, 0x0100)

    Field (R000, ByteAcc, NoLock, Preserve)
    {
        F000, 31,
        F005, 65
    }

    Method (M000, 1)
    {
        Return (SizeOf (Arg0))
    }

    Method (MN00, 0, Serialized)
    {
        Local0 = 5

        If (SizeOf (Local0) != 8)
        {
            ERRS++
        }

        If (M000 (F000) != 8)
        {
            ERRS++
        }

        If (M000 (F005) != 9)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
