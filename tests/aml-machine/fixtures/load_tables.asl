/*
 * Run with --error-method. Load (Object, Target) as ACPICA's AcpiExLoadOp
 * has it: a table read from a Buffer, or from a SystemMemory region its
 * code wrote, is loaded, its names appear, and the Target (a name or a
 * Local holding an Integer) becomes True; the same table again is
 * AE_ALREADY_EXISTS and leaves the Target alone; a source shorter than a
 * header is AE_INVALID_TABLE_LENGTH; any other region space is
 * AE_AML_OPERAND_TYPE; Unload of an Integer is AE_AML_OPERAND_TYPE (Load
 * gives no handle). Each expected value is what ACPICA produces. Any
 * mismatch counts in ERRS, which MN00 returns.
 *
 * TBL0 is this SSDT, compiled by iasl 20260408 with its OEM table ID set
 * to FIXTURE1 and its checksum fixed up:
 *     DefinitionBlock ("", "SSDT", 2, "CUBIT", "FIXTURE1", 1)
 *     {
 *         Name (\SUB0, 0x1234)
 *     }
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "LOADTBLS", 1)
{
    External (\SUB0, IntObj)

    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:load_tables:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Name (TBL0, Buffer ()
    {
        0x53, 0x53, 0x44, 0x54, 0x2D, 0x00, 0x00, 0x00, 0x02, 0x6B, 0x43, 0x55,
        0x42, 0x49, 0x54, 0x00, 0x46, 0x49, 0x58, 0x54, 0x55, 0x52, 0x45, 0x31,
        0x01, 0x00, 0x00, 0x00, 0x49, 0x4E, 0x54, 0x4C, 0x08, 0x04, 0x26, 0x20,
        0x08, 0x5C, 0x53, 0x55, 0x42, 0x30, 0x0B, 0x34, 0x12
    })

    Name (SHRT, Buffer (10) {})
    Name (HNDL, 0)

    OperationRegion (RAM0, SystemMemory, 0x100000, 45)

    Field (RAM0, ByteAcc, NoLock, Preserve)
    {
        BLOB, 360
    }

    OperationRegion (IO00, SystemIO, 0x80, 45)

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
        Local0 = 5
        Load (TBL0, Local0)

        If (Local0 != Ones || \SUB0 != 0x1234)
        {
            ERRS++
        }

        CHEK (0, 0)
        HNDL = 0x77
        Load (TBL0, HNDL)
        CHEK (1, 0x0007)

        If (HNDL != 0x77)
        {
            ERRS++
        }

        /* The same bytes through memory are the same table. */
        BLOB = TBL0
        Load (RAM0, HNDL)
        CHEK (1, 0x0007)
        Load (SHRT, HNDL)
        CHEK (1, 0x2005)
        Load (IO00, HNDL)
        CHEK (1, 0x3003)
        Unload (HNDL)
        CHEK (1, 0x3003)
        Return (ERRS)
    }
}
