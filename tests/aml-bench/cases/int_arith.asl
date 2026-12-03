/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: integer arithmetic and logic on Locals in a While loop.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 200000)

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        While (Local0 < ITER)
        {
            Local1 = ((Local1 + (Local0 & 0xFF)) ^ (Local0 << 1))
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return (0x000000000163C320)
    }
}
