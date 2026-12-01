/*
 * acpi.svc CMOS test: an RTC device (PNP0B00) with a SystemCMOS region:
 * its _REG (SystemCMOS, connect) runs from the startup walk; AML reads the
 * RTC's seconds and NVRAM, writes NVRAM (a byte, and a 16-bit field, two byte accesses), and its
 * writes to the RTC's registers and to the FADT's century cell are
 * refused (AE_NOT_EXIST: no handler takes them), as ACPI_CMOS_Transactions
 * keeps them read only. Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "CMOSTEST", 1)
{
    Scope (\_SB)
    {
        Device (RTC0)
        {
            Name (_HID, EisaId ("PNP0B00"))
            Name (CONN, Zero)

            Method (_REG, 2)
            {
                Debug = Concatenate ("RTC0 _REG ", ToHexString (Arg0))
                If (Arg0 == 5) { CONN = Arg1 }
            }

            OperationRegion (CMS0, SystemCMOS, 0, 0x80)
            Field (CMS0, ByteAcc, NoLock, Preserve)
            {
                SECS, 8,
                Offset (0x32),
                CENT, 8,
                Offset (0x40),
                NVR0, 8,
                NVR1, 8,
                NVRW, 16
            }
        }
    }

    /* Reads: the seconds, NVRAM; the connection _REG made. */
    Method (TCRD)
    {
        Return ((\_SB.RTC0.CONN << 16) | (\_SB.RTC0.SECS << 8) | \_SB.RTC0.NVR0)
    }

    /* NVRAM written, a byte and a word, and read back. */
    Method (TCWR)
    {
        \_SB.RTC0.NVR1 = 0x5A
        \_SB.RTC0.NVRW = 0xBEEF
        Return ((\_SB.RTC0.NVR1 << 16) | \_SB.RTC0.NVRW)
    }

    /* The RTC's seconds: read only. */
    Method (TCSS)
    {
        \_SB.RTC0.SECS = 0
    }

    /* The century: read only. */
    Method (TCCE)
    {
        \_SB.RTC0.CENT = 0x21
    }
}
