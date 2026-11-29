/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: method invocation with two arguments and a return value.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "BENCH", 1)
{
    Include ("common.asi")

    Name (ITER, 100000)

    Method (ADD2, 2, NotSerialized)
    {
        Return ((Arg0 + Arg1))
    }

    Method (BRUN, 0, NotSerialized)
    {
        Local0 = 0
        Local1 = 0
        While (Local0 < ITER)
        {
            Local1 = ADD2 (Local1, Local0)
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return (4999950000)
    }
}
