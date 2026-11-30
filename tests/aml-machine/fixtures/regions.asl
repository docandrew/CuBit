/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Operation regions and field units, self-checking: each check that fails
 * counts in ERRS and marks the record FAIL. Runs on run_aml and acpiexec.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "REGIONS", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:machine:regions:M000:PASS:" })

    Method (CHEK, 2, NotSerialized)
    {
        If (Arg0 != Arg1)
        {
            ERRS++
            Debug = Concatenate ("mismatch, expected ", ToHexString (Arg1))
        }
    }

    OperationRegion (MEM0, SystemMemory, 0x1000, 0x40)
    Field (MEM0, ByteAcc, NoLock, Preserve)
    {
        B000, 8,
        B001, 8,
            , 4,
        N000, 4,
        W000, 16,
        Offset (0x08),
        D000, 32,
        Q000, 64,
        Offset (0x20),
        L000, 128
    }

    Field (MEM0, DWordAcc, NoLock, WriteAsOnes)
    {
        Offset (0x30),
        O000, 4
    }

    Field (MEM0, DWordAcc, NoLock, WriteAsZeros)
    {
        Offset (0x34),
        Z000, 4
    }

    /* An index/data register pair over I/O, and a field behind it. */
    OperationRegion (IO00, SystemIO, 0x70, 0x02)
    Field (IO00, ByteAcc, NoLock, Preserve)
    {
        IDX0, 8,
        DAT0, 8
    }

    IndexField (IDX0, DAT0, ByteAcc, NoLock, Preserve)
    {
        Offset (0x10),
        I000, 8,
        I001, 16
    }

    /* A bank selector and two banks over one window. */
    OperationRegion (BNK0, SystemMemory, 0x2000, 0x10)
    Field (BNK0, ByteAcc, NoLock, Preserve)
    {
        SEL0, 8
    }

    BankField (BNK0, SEL0, 0x01, ByteAcc, NoLock, Preserve)
    {
        Offset (0x04),
        K001, 8
    }

    BankField (BNK0, SEL0, 0x02, ByteAcc, NoLock, Preserve)
    {
        Offset (0x04),
        K002, 8
    }

    Method (MN00, 0, NotSerialized)
    {
        /* Ordinary fields round-trip, and neighbours are preserved. */
        B000 = 0x5A
        B001 = 0xA5
        N000 = 0x0C
        W000 = 0xBEEF
        D000 = 0x12345678
        Q000 = 0x0123456789ABCDEF
        CHEK (B000, 0x5A)
        CHEK (B001, 0xA5)
        CHEK (N000, 0x0C)
        CHEK (W000, 0xBEEF)
        CHEK (D000, 0x12345678)
        CHEK (Q000, 0x0123456789ABCDEF)

        /* A field wider than an integer reads as a Buffer. */
        L000 = Buffer (0x10) { 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08,
                               0x09, 0x0A, 0x0B, 0x0C, 0x0D, 0x0E, 0x0F, 0x10 }
        Local0 = L000
        CHEK (ObjectType (Local0), 0x03)
        CHEK (SizeOf (Local0), 0x10)
        CHEK (DerefOf (Local0 [0x0F]), 0x10)

        /* Update rules fill the rest of the datum. */
        O000 = 0x03
        Field (MEM0, DWordAcc, NoLock, Preserve)
        {
            Offset (0x30),
            O001, 32,
            Z001, 32
        }
        CHEK (O001, 0xFFFFFFF3)
        Z001 = 0xFFFFFFFF
        Z000 = 0x05
        CHEK (Z001, 0x05)

        /* IndexField: each datum's offset goes to IDX0 and the datum
         * through DAT0. Hosted regions are plain memory, not a real
         * index/data device, so check the registers each datum leaves. */
        I000 = 0x42
        CHEK (IDX0, 0x10)
        CHEK (DAT0, 0x42)
        I001 = 0x1234
        CHEK (IDX0, 0x12)
        CHEK (DAT0, 0x12)

        /* BankField: each bank selects its own window. */
        K001 = 0x11
        CHEK (SEL0, 0x01)
        K002 = 0x22
        CHEK (SEL0, 0x02)

        /* DataTableRegion over this table's own header. */
        DataTableRegion (HDR0, "DSDT", "", "")
        Field (HDR0, AnyAcc, NoLock, Preserve)
        {
            SIG0, 32,
            LEN0, 32,
            REV0, 8
        }
        CHEK (SIG0, 0x54445344)
        CHEK (REV0, 0x02)

        If (ERRS)
        {
            RP0P [0] = ":STST:machine:regions:M000:FAIL:"
        }

        Debug = DerefOf (RP0P [0])
        Return (ERRS)
    }
}
