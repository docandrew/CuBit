/*
 * CuBit.ACPI_IO_Regions test: which OperationRegions the launcher grants
 * acpi.svc as I/O windows. Taken: SystemIO with constant offset and length
 * (Zero, Byte, Word, DWord prefixes; a dual-name path; a parent prefix).
 * Not taken: SystemMemory; an offset AML computes (a Name, an expression);
 * a length past 255 ports; the PCI configuration ports (counted as refused).
 * Expected output is in run.sh.
 */
DefinitionBlock ("", "SSDT", 2, "CUBIT ", "IOREGION", 1)
{
    Name (PBAS, 0x0600)
    OperationRegion (DBG0, SystemIO, 0x0402, One)            // byte, one port
    OperationRegion (PMIO, SystemIO, 0x0400, 0x10)           // byte length
    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            OperationRegion (PCST, SystemIO, 0xAE00, 0x14)   // word offset
            OperationRegion (\_SB.PCI0.HPIO, SystemIO, 0x0000AF00, 0x20)   // dual name, dword
            Device (LPCB)
            {
                Name (_ADR, 0x001F0000)
                OperationRegion (^LPIO, SystemIO, 0x0800, 0x80)   // parent prefix
                OperationRegion (ZRO0, SystemIO, Zero, 0x08)      // ZeroOp offset
            }
        }
    }
    OperationRegion (MEM0, SystemMemory, 0xFED00000, 0x400)  // not I/O
    OperationRegion (DYN0, SystemIO, PBAS, 0x10)             // a Name: computed
    OperationRegion (DYN1, SystemIO, Add (PBAS, 0x20), 0x10) // an expression
    OperationRegion (BIG0, SystemIO, 0x1000, 0x100)          // 256 ports: too long
    OperationRegion (PCIC, SystemIO, 0x0CF8, 0x08)           // PCI config: refused
}
