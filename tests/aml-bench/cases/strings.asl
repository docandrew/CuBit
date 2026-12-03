/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: string Concatenate and SizeOf.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 50000)

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        Local3 = "ABCDEFGH"
        While (Local0 < ITER)
        {
            Local2 = Concatenate (Local3, "xy")
            Local1 += SizeOf (Local2)
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return ((ITER * 10))
    }
}
