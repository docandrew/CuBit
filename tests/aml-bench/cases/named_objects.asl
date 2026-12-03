/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: named-object stores and loads through a deep path.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 100000)
    Name (GVAR, 0)

    Scope (\_SB)
    {
        Device (PCI0)
        {
            Name (_HID, EisaId ("PNP0A08"))
            Device (LPCB)
            {
                Name (_ADR, 0x001F0000)
                Device (EC0)
                {
                    Name (_HID, EisaId ("PNP0C09"))
                    Name (VAL0, 0)
                }
            }
        }
    }

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        While (Local0 < ITER)
        {
            \_SB.PCI0.LPCB.EC0.VAL0 = Local0
            Local1 += \_SB.PCI0.LPCB.EC0.VAL0
            GVAR++
            Local0++
        }
        SUM0 = (Local1 + GVAR)
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return ((4999950000 + ITER))
    }
}
