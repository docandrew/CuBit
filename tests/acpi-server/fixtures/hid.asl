/*
 * acpi.svc HID-over-I2C offer test: after device _INI, each enabled
 * PNP0C50 device with one I2C connection and one GPIO interrupt is offered
 * to devmgr. TPD0 names both controllers by absolute paths; TPD1 by single
 * segments searched up the scopes; TPD2 has two GPIO interrupts (not
 * offered); TPD3 is disabled (_STA 0, not a candidate); TPD4's GPIO
 * interrupt names a controller GPIO admission did not describe (not
 * offered). The _DSM answers the descriptor register only for the
 * HID-over-I2C UUID, revision 1, function 1. Expected lines are in
 * run_tests.sh.
 */
DefinitionBlock ("", "SSDT", 2, "CUBIT ", "HIDOFFRT", 1)
{
    Scope (\_SB)
    {
        Device (GPI0)
        {
            Method (_HID) { Return ("INTC1057") }
            Name (_UID, 1)
            Name (_CRS, ResourceTemplate ()
            {
                Memory32Fixed (ReadWrite, 0xFD6E0000, 0x00010000)
                Interrupt (ResourceConsumer, Level, ActiveLow, Shared, , , ) { 0x0000000E }
            })
        }
        Device (GPI9)
        {
            Name (_HID, "INTC9999")
        }
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Name (_SEG, 0)
            Name (_BBN, 0)
            Device (I2C0)
            {
                Name (_ADR, 0x00150000)
                Device (TPD0)
                {
                    Name (_HID, "ELAN0001")
                    Name (_CID, "PNP0C50")
                    Name (_CRS, ResourceTemplate ()
                    {
                        I2cSerialBusV2 (0x0015, ControllerInitiated, 400000, AddressingMode7Bit,
                                        "\\_SB.PCI0.I2C0", 0x00, ResourceConsumer, , Exclusive, )
                        GpioInt (Level, ActiveLow, ExclusiveAndWake, PullDefault, 0x0000,
                                 "\\_SB.GPI0", 0x00, ResourceConsumer, , ) { 0x0017 }
                    })
                    Method (_DSM, 4)
                    {
                        If (Arg0 == ToUUID ("3cdff6f7-4267-4555-ad05-b30a3d8938de"))
                        {
                            If (Arg2 == 1) { Return (0x20) }
                        }
                        Return (Buffer (1) { 0 })
                    }
                }
            }
            Device (I2C1)
            {
                Name (_ADR, 0x00150001)
                Device (TPD1)
                {
                    Name (_HID, "SYNA0002")
                    Name (_CID, Package () { "ACPI0C50", EisaId ("PNP0C50") })
                    Name (_CRS, ResourceTemplate ()
                    {
                        I2cSerialBusV2 (0x002C, ControllerInitiated, 1000000, AddressingMode7Bit,
                                        "I2C1", 0x00, ResourceConsumer, , Exclusive, )
                        GpioInt (Edge, ActiveHigh, Exclusive, PullUp, 0x0000,
                                 "GPI0", 0x00, ResourceConsumer, , ) { 0x0005 }
                    })
                    Method (_DSM, 4)
                    {
                        If (Arg0 == ToUUID ("3cdff6f7-4267-4555-ad05-b30a3d8938de"))
                        {
                            If (Arg1 == 1)
                            {
                                If (Arg2 == 1) { Return (0x01) }
                            }
                        }
                        Return (Buffer (1) { 0 })
                    }
                }
                Device (TPD2)
                {
                    Name (_HID, "ELAN0002")
                    Name (_CID, "PNP0C50")
                    Name (_CRS, ResourceTemplate ()
                    {
                        I2cSerialBusV2 (0x0016, ControllerInitiated, 400000, AddressingMode7Bit,
                                        "\\_SB.PCI0.I2C1", 0x00, ResourceConsumer, , Exclusive, )
                        GpioInt (Level, ActiveLow, Exclusive, PullDefault, 0x0000,
                                 "\\_SB.GPI0", 0x00, ResourceConsumer, , ) { 0x0018 }
                        GpioInt (Level, ActiveLow, Exclusive, PullDefault, 0x0000,
                                 "\\_SB.GPI0", 0x00, ResourceConsumer, , ) { 0x0019 }
                    })
                    Method (_DSM, 4) { Return (0x20) }
                }
                Device (TPD3)
                {
                    Name (_HID, "ELAN0003")
                    Name (_CID, "PNP0C50")
                    Name (_STA, 0)
                }
                Device (TPD4)
                {
                    Name (_HID, "ELAN0004")
                    Name (_CID, "PNP0C50")
                    Name (_CRS, ResourceTemplate ()
                    {
                        I2cSerialBusV2 (0x0017, ControllerInitiated, 400000, AddressingMode7Bit,
                                        "\\_SB.PCI0.I2C1", 0x00, ResourceConsumer, , Exclusive, )
                        GpioInt (Level, ActiveLow, Exclusive, PullDefault, 0x0000,
                                 "\\_SB.GPI9", 0x00, ResourceConsumer, , ) { 0x001A }
                    })
                    Method (_DSM, 4) { Return (0x20) }
                }
            }
        }
    }
}
