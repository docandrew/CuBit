/*
 * Match compares with the match object as the left operand, so a package
 * element converts to the object's type (ACPICA AcpiExDoMatch), and iasl
 * compiles Case into such a Match against the Switch value held in a
 * Buffer (0) temporary, which a Store gives the source's length
 * (AcpiExStoreBufferToBuffer). Found through ASLTS complex/operand oconst
 * M038/M039. Each expected value is what ACPICA produces. Any mismatch
 * counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "MATCHORD", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:match_order:MN00:PASS:" })

    Name (B0, Buffer (0) {})

    Method (MN00, 0, Serialized)
    {
        If (Match (Package (1) { "0321" }, MEQ, Buffer (5) { "0321" }, MTR, 0, 0) != 0)
        {
            ERRS++
        }

        If (Match (Package (1) { 5 }, MEQ, "5", MTR, 0, 0) != Ones)
        {
            ERRS++
        }

        If (Match (Package (1) { Buffer (2) { 1, 2 } }, MEQ, 0x0201, MTR, 0, 0) != 0)
        {
            ERRS++
        }

        If (Match (Package (2) { 1, 7 }, MLT, 5, MTR, 0, 0) != 0)
        {
            ERRS++
        }

        Local1 = 0

        Switch (Buffer (5) { "0321" })
        {
            Case ("0321")
            {
                Local1 = 1
            }
            Default
            {
                Local1 = 2
            }
        }

        If (Local1 != 1)
        {
            ERRS++
        }

        B0 = "abc"

        If (SizeOf (B0) != 4)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
