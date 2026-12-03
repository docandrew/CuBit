/*
 * An Else belongs to the If in the same package. When an If/ElseIf chain
 * ends exactly where the enclosing If's body ends, the Else opcode that
 * follows belongs to the enclosing If, not to the inner chain: running it
 * would take the outer Else after the outer If already ran (a bug found
 * through ASLTS functional/control ctl2.asl). Each expected value is what
 * ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "ELSESCOP", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:else_scope:MN00:PASS:" })

    Method (M040, 1)
    {
        Store (0x71, Local0)

        If (LLessEqual (Arg0, 26))
        {
            Store (0, Local0)

            If (LEqual (Arg0, 24))
            {
                Store (24, Local0)
            }
            ElseIf (LEqual (Arg0, 25))
            {
                Store (25, Local0)
            }
        }
        ElseIf (LEqual (Arg0, 27))
        {
            Store (27, Local0)
        }
        Else
        {
            Store (301, Local0)
        }

        Return (Local0)
    }

    Method (MN00, 0, Serialized)
    {
        If (M040 (0) != 0)
        {
            ERRS++
        }

        If (M040 (24) != 24)
        {
            ERRS++
        }

        If (M040 (27) != 27)
        {
            ERRS++
        }

        If (M040 (40) != 301)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
