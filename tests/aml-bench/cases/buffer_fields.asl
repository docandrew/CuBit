/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: buffer fields and buffer Index, the shape of ASLTS bfield.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 50000)
    Name (BUF0, Buffer (256) {})
    CreateDWordField (BUF0, 0x10, DW00)
    CreateField (BUF0, 0x203, 0x0D, FB13)

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        While (Local0 < ITER)
        {
            DW00 = Local0
            Local1 += DW00
            FB13 = Local0
            Local1 += FB13
            Local2 = ((Local0 & 0x3F) + 0x80)
            BUF0 [Local2] = (Local0 & 0xFF)
            Local1 += DerefOf (BUF0 [Local2])
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return (1458004104)
    }
}
