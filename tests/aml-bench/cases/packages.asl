/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: Package creation, element store, DerefOf and SizeOf.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 50000)

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        While (Local0 < ITER)
        {
            Local2 = Package (0x08) { 1, 2, 3, "s", Buffer (One) { 0x01 }, 6, 7, 8 }
            Local2 [0] = Local0
            Local1 += (DerefOf (Local2 [0]) + SizeOf (Local2))
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return (1250375000)
    }
}
