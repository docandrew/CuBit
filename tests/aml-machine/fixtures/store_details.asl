/*
 * Run with --error-method. Three details of ACPICA's stores and names:
 * a String stored into a buffer field writes its characters, not their
 * value as hex (AcpiExWriteDataToField); a store to an Integer made by
 * Zero, One or Ones does nothing (AOPOBJ_AML_CONSTANT), while a store to
 * any other Integer value is AE_AML_OPERAND_TYPE; and DerefOf of a String
 * path finds the name whatever the path's case (AcpiNsBuildInternalName
 * upper-cases it). Found through ASLTS complex/result rstore (M690 BFldN,
 * IntC) and complex/misc m119. Each expected value is what ACPICA
 * produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "STOREDET", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:store_details:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)

    Name (BUF0, Buffer (8) {})
    CreateField (BUF0, 0, 32, BF00)
    Name (B000, Buffer (3) { 1, 2, 3 })

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    Method (ELEM, 1)
    {
        Return (Index (Package (2) { One, 0x1234 }, Arg0))
    }

    Method (MN00, 0, Serialized)
    {
        BF00 = "FE7C"

        If (DerefOf (BUF0 [0]) != 0x46 || DerefOf (BUF0 [3]) != 0x43)
        {
            ERRS++
        }

        DerefOf (ELEM (0)) = 0x55

        If (EXC0 != 0 || DerefOf (ELEM (0)) != 1)
        {
            ERRS++
        }

        DerefOf (ELEM (1)) = 0x55

        If (EXC0 != 1 || EX00 != 0x3003)
        {
            ERRS++
        }

        Local0 = "b000"

        If (SizeOf (DerefOf (Local0)) != 3)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
