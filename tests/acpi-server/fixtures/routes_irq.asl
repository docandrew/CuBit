/*
 * acpi.svc interrupt routing test (ACPI 6.5, 6.2.13 _PRT, 6.2.14 link
 * devices, 5.8.1 _PIC): \_PIC is called with 1 before _PRT is read, and
 * _PRT answers by the model it was given. Rows: a fixed GSI (source 0);
 * a link with an Extended Interrupt _CRS (level, active low, shared);
 * a link's second interrupt descriptor (index 1, a method _CRS); a link whose
 * _CRS is the small IRQ form (edge, high: IRQ 11); a link with no
 * interrupt (unresolved); a malformed row (skipped); and a bridge below
 * the root with its own _PRT. Expected lines are in run_tests.sh.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "IRQROUTE", 1)
{
    Name (PICM, Zero)
    Method (_PIC, 1)
    {
        PICM = Arg0
        Debug = Concatenate ("_PIC ", ToHexString (Arg0))
    }

    Scope (\_SB)
    {
        Device (LNKA)
        {
            Name (_HID, EisaId ("PNP0C0F"))
            Name (_UID, One)
            Name (_CRS, ResourceTemplate ()
            {
                Interrupt (ResourceConsumer, Level, ActiveLow, Shared, , , ) { 0x10 }
            })
        }
        Device (LNKB)
        {
            Name (_HID, EisaId ("PNP0C0F"))
            Name (_UID, 2)
            Method (_CRS, 0)
            {
                Return (ResourceTemplate ()
                {
                    Interrupt (ResourceConsumer, Edge, ActiveHigh, Exclusive, , , ) { 0x14 }
                    Interrupt (ResourceConsumer, Edge, ActiveHigh, Exclusive, , , ) { 0x15 }
                })
            }
        }
        Device (LNKC)
        {
            Name (_HID, EisaId ("PNP0C0F"))
            Name (_UID, 3)
            Name (_CRS, ResourceTemplate () { IRQNoFlags () { 11 } })
        }
        Device (LNKD)
        {
            Name (_HID, EisaId ("PNP0C0F"))
            Name (_UID, 4)
            Name (_CRS, ResourceTemplate () { IO (Decode16, 0x60, 0x60, 0, 1) })
        }

        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Name (_CID, EisaId ("PNP0A03"))
            Method (_PRT, 0)
            {
                If (PICM)
                {
                    Return (Package ()
                    {
                        Package () { 0x0001FFFF, 0, 0, 0x17 },
                        Package () { 0x0002FFFF, 1, LNKA, 0 },
                        Package () { 0x0003FFFF, 2, LNKB, 1 },
                        Package () { 0x0004FFFF, 3, LNKC, 0 },
                        Package () { 0x0005FFFF, 0, LNKD, 0 },
                        Package () { 0x0006FFFF, 0, 0 }
                    })
                }

                Return (Package () { Package () { 0x0001FFFF, 0, 0, 9 } })
            }

            Device (RP01)
            {
                Name (_ADR, 0x001C0000)
                Name (_PRT, Package ()
                {
                    Package () { 0xFFFF, 0, LNKA, 0 }
                })
            }
        }
    }
}
