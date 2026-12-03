/*
 * CuBitOS
 * Copyright (C) 2026 Jon Andrew
 *
 * Integer and logical operators, self-checking (regression: Not and the
 * FindSet operators once read the wrong operand). Runs on run_aml and
 * acpiexec.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "OPS", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:machine:operators:M000:PASS:" })

    /* Inputs as names, so iasl cannot fold the expressions away. */
    Name (V00, 0x00)
    Name (V01, 0x01)
    Name (V02, 0x02)
    Name (V04, 0x04)
    Name (V05, 0x05)
    Name (V06, 0x06)
    Name (V07, 0x07)
    Name (V0F, 0x0F)
    Name (V10, 0x10)
    Name (H100, 0x100)
    Name (DECV, 0x1234)
    Name (V22, 0x22)
    Name (V2B, 0x2B)
    Name (V3C, 0x3C)
    Name (BCDV, 0x4660)
    Name (V80, 0x80)
    Name (VF0, 0xF0)
    Name (VFF, 0xFF)

    Method (CHEK, 3, NotSerialized)
    {
        If (Arg0 != Arg1)
        {
            ERRS++
            Debug = Concatenate (Arg2, Concatenate (" got ", ToHexString (Arg0)))
        }
    }

    Method (MN00, 0, NotSerialized)
    {
        Local0 = V01
        CHEK (~Local0, 0xFFFFFFFFFFFFFFFE, "Not")
        CHEK (FindSetLeftBit (V80), 0x08, "FindSetLeftBit")
        CHEK (FindSetRightBit (V80), 0x08, "FindSetRightBit")
        CHEK (FindSetLeftBit (V00), 0x00, "FindSetLeftBit zero")
        CHEK ((V10 + V22), 0x32, "Add")
        CHEK ((V10 - V22), 0xFFFFFFFFFFFFFFEE, "Subtract")
        CHEK ((V07 * V06), 0x2A, "Multiply")
        Divide (V2B, V05, Local1, Local2)
        CHEK (Local1, 0x03, "Divide remainder")
        CHEK (Local2, 0x08, "Divide quotient")
        CHEK ((V2B % V05), 0x03, "Mod")
        CHEK ((V01 << V04), 0x10, "ShiftLeft")
        CHEK ((H100 >> V04), 0x10, "ShiftRight")
        CHEK ((VF0 & V3C), 0x30, "And")
        CHEK ((VF0 | V0F), 0xFF, "Or")
        CHEK ((VFF ^ V0F), 0xF0, "Xor")
        CHEK (NAnd (VFF, V0F), 0xFFFFFFFFFFFFFFF0, "NAnd")
        CHEK (NOr (VF0, V0F), 0xFFFFFFFFFFFFFF00, "NOr")
        CHEK ((V01 && V02), Ones, "LAnd")
        CHEK ((V00 || V02), Ones, "LOr")
        CHEK (!V00, Ones, "LNot")
        CHEK ((V05 != V05), Zero, "LNotEqual")
        CHEK ((V05 >= V05), Ones, "LGreaterEqual")
        CHEK ((V05 <= V04), Zero, "LLessEqual")
        CHEK (ToBCD (DECV), 0x4660, "ToBCD")
        CHEK (FromBCD (BCDV), 0x1234, "FromBCD")

        If (ERRS)
        {
            RP0P [0] = ":STST:machine:operators:M000:FAIL:"
        }

        Return (ERRS)
    }
}
