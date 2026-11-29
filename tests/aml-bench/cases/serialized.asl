/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: Serialized method calls (implicit mutex per invocation).
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 50000)

    Method (SER0, 1, Serialized)
    {
        Return ((Arg0 + 1))
    }

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        While (Local0 < ITER)
        {
            Local1 = SER0 (Local1)
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return (ITER)
    }
}
