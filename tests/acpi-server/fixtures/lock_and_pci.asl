/*
 * acpi.svc platform test: \_GL while firmware holds the FACS lock (the
 * take waits until GBL_STS), a LockRule Lock field (the access takes \_GL
 * the same way), and a PCI_Config region whose route the service must give
 * first (the access waits until it does). Expected results are in
 * run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "LOCKPCI", 1)
{
    OperationRegion (GLR, SystemMemory, 0x1000, 4)
    Field (GLR, DWordAcc, Lock, Preserve) { GLF, 32 }

    Device (PCI0)
    {
        Name (_HID, EisaId ("PNP0A08"))
        Name (_BBN, 0)
        Device (D03)
        {
            Name (_ADR, 0x00030001)
            OperationRegion (PCFG, PCI_Config, 0, 0x100)
            Field (PCFG, DWordAcc, NoLock, Preserve) { VDID, 32 }
        }
    }

    Method (TGLK)
    {
        Local0 = Acquire (\_GL, 0xFFFF)
        Release (\_GL)
        Return (Local0)
    }

    Method (TGLF)
    {
        GLF = 0x77
        Return (GLF)
    }

    Method (TPCI) { Return (\PCI0.D03.VDID) }
}
