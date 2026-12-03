/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Speed suite: If/ElseIf chains and Switch-free branching.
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
            Local2 = (Local0 % 5)
            If (Local2 == 0)
            {
                Local1 += 1
            }
            ElseIf (Local2 == 1)
            {
                Local1 += 3
            }
            ElseIf (Local2 == 2)
            {
                Local1 += 5
            }
            Else
            {
                Local1 += 7
            }
            Local0++
        }
        SUM0 = Local1
    }

    Method (CHK0, 0, NotSerialized)
    {
        Return (920000)
    }
}
