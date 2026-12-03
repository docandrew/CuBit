/*
 * Run with --error-method --test-tables. A DataTableRegion maps the oldest
 * installed table with its signature, OEM ID and OEM table ID, an empty ID
 * matching any (ACPICA's AcpiTbFindTable), and every table is installed
 * before any loads, so module-level code finds acpiexec's SSDT1 and SSDT2
 * already. An ID too long is AE_AML_STRING_LIMIT; no match is
 * AE_NOT_FOUND. The IDs given here fill their header fields with their
 * NUL: ACPICA compares the whole field and reads past a shorter AML
 * string, so a shorter one's match is undefined there (CuBit reads the
 * missing bytes as NUL). Found through ASLTS bdemo 223. Each expected value is what
 * ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "TBLREGN", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:table_region:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    /* Checks that exactly Arg0 exceptions arose, the last one Arg1. */
    Method (CHEK, 2)
    {
        If (EXC0 != Arg0 || EX00 != Arg1)
        {
            ERRS++
        }

        EXC0 = 0
        EX00 = 0
    }

    /* Arg0 must equal Arg1. */
    Method (SAME, 2)
    {
        If (Arg0 != Arg1)
        {
            ERRS++
        }
    }

    /* The oldest SSDT: its OEM table ID's last byte, '1' for SSDT1. */
    DataTableRegion (DR00, "SSDT", "", "")
    Field (DR00, ByteAcc, NoLock, Preserve)
    {
        Offset (20),
        ID00, 8
    }

    Method (MN00, 0, Serialized)
    {
        SAME (ID00, 0x31)
        CHEK (0, 0)

        /* This table by its IDs: its OEM table ID's last byte, 'N'. */
        DataTableRegion (DR01, "DSDT", "CUBIT", "TBLREGN")
        Field (DR01, ByteAcc, NoLock, Preserve)
        {
            Offset (22),
            ID01, 8
        }

        SAME (ID01, 0x4E)
        CHEK (0, 0)

        DataTableRegion (DR02, "SSDT", "NoSuch", "")
        CHEK (1, 0x0005)
        DataTableRegion (DR03, "SSDT", "TooLongId", "")
        CHEK (1, 0x3011)
        Return (ERRS)
    }
}
