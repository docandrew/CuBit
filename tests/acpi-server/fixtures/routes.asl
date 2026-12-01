/*
 * acpi.svc route test: each PCI_Config region's function, found as ACPICA
 * finds it (run_tests.sh has the expected values: a DWORD the simulated
 * configuration space gives at offset 0 is 0x03 F D B for bus B, device D
 * and function F, and bus 0x10 device 28 is a PCI-to-PCI bridge to bus
 * 0x20).
 *   VDV1: under a PNP0A08 root bridge (_BBN 0x10): bus 0x10, dev 5, fn 3.
 *   VDV2: behind the bridge BRG1 (dev 28 on bus 0x10): bus 0x20, dev 0, fn 2.
 *   VD7:  root bridge by a _CID package holding "PNP0A03" (its _HID is
 *         another), _BBN 0x30: bus 0x30, dev 7, fn 0.
 *   VD8:  root bridge by an EISA _HID, _BBN a method returning 0x40:
 *         bus 0x40, dev 8, fn 1.
 *   VD9:  no root bridge above: the namespace root (bus 0): dev 9, fn 0.
 *   TLR1, TLR2: a method-local region in DEV1, then one in D7: the second
 *         reuses the first's namespace node (freed when its method
 *         returned), and must not take its route.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ROUTES", 1)
{
    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Name (_SEG, 0)
            Name (_BBN, 0x10)
            Device (DEV1)
            {
                Name (_ADR, 0x00050003)
                OperationRegion (PC1, PCI_Config, 0, 0x100)
                Field (PC1, DWordAcc, NoLock, Preserve) { VDV1, 32 }
                Method (MREG)
                {
                    OperationRegion (LR, PCI_Config, 0, 0x100)
                    Field (LR, DWordAcc, NoLock, Preserve) { LV, 32 }
                    Return (LV)
                }
            }
            Device (BRG1)
            {
                Name (_ADR, 0x001C0000)
                Device (DEV2)
                {
                    Name (_ADR, 0x00000002)
                    OperationRegion (PC2, PCI_Config, 0, 0x100)
                    Field (PC2, DWordAcc, NoLock, Preserve) { VDV2, 32 }
                }
            }
        }

        Device (HOST)
        {
            Name (_HID, "ACPI0001")
            Name (_CID, Package () { "CUBT0001", "PNP0A03" })
            Name (_BBN, 0x30)
            Device (D7)
            {
                Name (_ADR, 0x00070000)
                OperationRegion (PC7, PCI_Config, 0, 0x100)
                Field (PC7, DWordAcc, NoLock, Preserve) { VD7, 32 }
                Method (MREG)
                {
                    OperationRegion (LR, PCI_Config, 0, 0x100)
                    Field (LR, DWordAcc, NoLock, Preserve) { LV, 32 }
                    Return (LV)
                }
            }
        }

        Device (HOS2)
        {
            Name (_HID, EisaId ("PNP0A03"))
            Method (_BBN) { Return (0x40) }
            Device (D8)
            {
                Name (_ADR, 0x00080001)
                OperationRegion (PC8, PCI_Config, 0, 0x100)
                Field (PC8, DWordAcc, NoLock, Preserve) { VD8, 32 }
            }
        }

        Device (NORT)
        {
            Name (_ADR, 0x00090000)
            OperationRegion (PC9, PCI_Config, 0, 0x100)
            Field (PC9, DWordAcc, NoLock, Preserve) { VD9, 32 }
        }
    }

    Method (TVD1) { Return (\_SB.PCI0.DEV1.VDV1) }
    Method (TVD2) { Return (\_SB.PCI0.BRG1.DEV2.VDV2) }
    Method (TVD7) { Return (\_SB.HOST.D7.VD7) }
    Method (TVD8) { Return (\_SB.HOS2.D8.VD8) }
    Method (TVD9) { Return (\_SB.NORT.VD9) }
    Method (TLR1) { Return (\_SB.PCI0.DEV1.MREG ()) }
    Method (TLR2) { Return (\_SB.HOST.D7.MREG ()) }
}
