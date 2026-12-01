/*
 * Run with --error-method. A BankField's bank value or an IndexField's
 * index must fit its selector register: one the register would truncate
 * selects another bank or datum, so the access is refused with
 * AE_AML_REGISTER_LIMIT (ACPICA's AcpiExRegisterOverflow), and a value
 * that fits is accepted. ACPICA reports a failed read twice (resolving
 * the field, then the Store's operand); CuBit once: a refusal is checked
 * as at least one report, the last AE_AML_REGISTER_LIMIT. Found through ASLTS bdemo 177 and 178. Each
 * expected value is what ACPICA produces. Any mismatch counts in ERRS,
 * which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "REGLIMIT", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:register_limit:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    /* Checks that none arose (Arg0 0), or some, the last one Arg1. */
    Method (CHEK, 2)
    {
        If (Arg0 == 0 && EXC0 != 0 || Arg0 != 0 && (EXC0 == 0 || EX00 != Arg1))
        {
            ERRS++
        }

        EXC0 = 0
        EX00 = 0
    }

    OperationRegion (R000, SystemMemory, 0x100, 0x100)
    Field (R000, ByteAcc, NoLock, Preserve)
    {
        BNK0, 2,
        IDX0, 2,
        , 4,
        DAT0, 8
    }

    /* Bank value 4 does not fit two bits; 3 does. */
    BankField (R000, BNK0, 4, ByteAcc, NoLock, Preserve)
    {
        Offset (8),
        BKF0, 8
    }

    BankField (R000, BNK0, 3, ByteAcc, NoLock, Preserve)
    {
        Offset (8),
        BKF1, 8
    }

    /* A two-bit index register: datum 4 is beyond it. */
    IndexField (IDX0, DAT0, ByteAcc, NoLock, Preserve)
    {
        IXF0, 8,
        , 24,
        IXF1, 8
    }

    Method (MN00, 0, Serialized)
    {
        Local0 = BKF0
        CHEK (1, 0x3019)
        BKF0 = 1
        CHEK (1, 0x3019)
        Local0 = BKF1
        CHEK (0, 0)
        Local0 = IXF0
        CHEK (0, 0)
        Local0 = IXF1
        CHEK (1, 0x3019)
        Return (ERRS)
    }
}
