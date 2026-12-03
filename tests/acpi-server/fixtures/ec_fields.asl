/*
 * acpi.svc platform test: AML reads and writes an Embedded Controller's
 * cells through the platform (hosted: the simulated EC behind 0x62/0x66),
 * byte, word and qword fields, each byte its own EC transaction. With a
 * slow EC each access waits (Busy) and is resumed. Expected results are in
 * run_tests.sh. The WordAcc and QWordAcc fields break ACPI 6.5 (12.3: EC
 * regions are ByteAcc), so iasl refuses them unless forced (-f), but AML
 * can hold them: they test the platform's multi-byte path.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ECFIELD", 1)
{
    Device (EC0)
    {
        Name (_HID, EisaId ("PNP0C09"))
        OperationRegion (ERAM, EmbeddedControl, 0, 0xFF)
        Field (ERAM, ByteAcc, NoLock, Preserve)
        {
            Offset (0x10), B1, 8, B2, 8,
            Offset (0x20), W1, 16
        }
        Field (ERAM, WordAcc, NoLock, Preserve)
        {
            Offset (0x30), W2, 16
        }
        Field (ERAM, QWordAcc, NoLock, Preserve)
        {
            Offset (0x40), Q1, 64
        }
    }

    Method (TBYT) { \EC0.B1 = 0x5A
                    \EC0.B2 = 0xA5
                    Return ((\EC0.B1 << 8) | \EC0.B2) }
    Method (TWRD) { \EC0.W1 = 0x1234
                    \EC0.W2 = 0xBEEF
                    Return ((\EC0.W1 << 16) | \EC0.W2) }
    Method (TQWD) { \EC0.Q1 = 0x0102030405060708
                    Return (\EC0.Q1) }

    /* Run together: each writes then reads its own cells, interleaved with
     * the others' transactions; a reply given to the wrong access shows. */
    Method (TCC1) { Local0 = 0
                    While (Local0 < 8) { \EC0.B1 = Local0 + 0x10
                                         Local1 = \EC0.B1
                                         If (Local1 != (Local0 + 0x10)) { Return (Local1) }
                                         Local0++ }
                    Return (0xC1) }
    Method (TCC2) { Local0 = 0
                    While (Local0 < 8) { \EC0.B2 = Local0 + 0x20
                                         Local1 = \EC0.B2
                                         If (Local1 != (Local0 + 0x20)) { Return (Local1) }
                                         Local0++ }
                    Return (0xC2) }
    Method (TCC3) { Local0 = 0
                    While (Local0 < 8) { \EC0.W1 = Local0 + 0x3030
                                         Local1 = \EC0.W1
                                         If (Local1 != (Local0 + 0x3030)) { Return (Local1) }
                                         Local0++ }
                    Return (0xC3) }

    /* Run together: each writes the same value to the same cell 8 times;
     * every write is its own WR_EC (16 in all), none taken for another's. */
    Method (TSW1) { Local0 = 0
                    While (Local0 < 8) { \EC0.B1 = 0x55
                                         Local0++ }
                    Return (0x51) }
    Method (TSW2) { Local0 = 0
                    While (Local0 < 8) { \EC0.B1 = 0x55
                                         Local0++ }
                    Return (0x52) }
}
