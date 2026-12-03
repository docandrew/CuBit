/*
 * Run with --error-method. Hosted runner only: its space 0x99 waits as an
 * EC does (every other access is answered Busy: nothing done), and space
 * 0x9A reads how many accesses were really done at each address of 0x99.
 * A field read that meets Busy waits and goes on from where it stopped:
 * every datum of a four-byte field, of a field read as a package element,
 * and of an IndexField (whose index register is written before each datum
 * of data) is done exactly once. The method sees no exception. Any mismatch
 * counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "REGWAITR", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:region_wait_reads:MN00:PASS:" })

    Name (EXC0, 0)

    OperationRegion (WRGN, 0x99, 0, 0x20)
    OperationRegion (CRGN, 0x9A, 0, 0x20)

    Field (WRGN, ByteAcc, NoLock, Preserve)
    {
        FLD0, 32,
        FLD1, 8,
        Offset (0x10),
        IDX0, 8,
        DAT0, 8
    }

    IndexField (IDX0, DAT0, ByteAcc, NoLock, Preserve)
    {
        IFL0, 16
    }

    Field (CRGN, ByteAcc, NoLock, Preserve)
    {
        CNT0, 8, CNT1, 8, CNT2, 8, CNT3, 8,
        CNT4, 8,
        Offset (0x10),
        CNTI, 8,
        CNTD, 8
    }

    Method (_ERR, 3, NotSerialized)
    {
        EXC0++
        Return (0)
    }

    Method (MN00, 0, Serialized)
    {
        Local0 = FLD0
        Local1 = Package (2) { FLD1, 0 }

        If (CNT0 != 1 || CNT1 != 1 || CNT2 != 1 || CNT3 != 1 || CNT4 != 1)
        {
            ERRS++
        }

        /* Two datums of data, each behind an index write. */
        Local2 = IFL0

        If (CNTI != 2 || CNTD != 2)
        {
            ERRS++
        }

        If (EXC0 != 0)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
