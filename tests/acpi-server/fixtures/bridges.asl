/*
 * acpi.svc host-bridge windows test: a root bridge (PNP0A08) whose _CRS
 * has a bus range, an I/O window and a memory window, and a second root
 * (PNP0A03 by _CID) with _SEG and _BBN but no _CRS (Failed,
 * Missing_Resources). Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BRIDGES", 1)
{
    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Name (_CID, EisaId ("PNP0A03"))
            Name (_SEG, Zero)
            Name (_BBN, Zero)
            Name (_CRS, ResourceTemplate ()
            {
                WordBusNumber (ResourceProducer, MinFixed, MaxFixed, PosDecode,
                    0x0000, 0x0000, 0x00FF, 0x0000, 0x0100)
                WordIO (ResourceProducer, MinFixed, MaxFixed, PosDecode, EntireRange,
                    0x0000, 0x0D00, 0xFFFF, 0x0000, 0xF300)
                DWordMemory (ResourceProducer, PosDecode, MinFixed, MaxFixed, NonCacheable, ReadWrite,
                    0x00000000, 0xC0000000, 0xFEBFFFFF, 0x00000000, 0x3EC00000)
            })
        }
        Device (PCI1)
        {
            Name (_HID, "ACPI0016")
            Name (_CID, EisaId ("PNP0A03"))
            Name (_SEG, One)
            Name (_BBN, 0x80)
        }
    }
}
