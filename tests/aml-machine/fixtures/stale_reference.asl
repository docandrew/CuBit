/*
 * Run with --error-method. A method's own names go when it returns; a
 * reference to one kept elsewhere (here a package element) must then name
 * nothing, never the node that reuses its slot. MKR0 keeps a reference to
 * its TMP0 in GPKG; MKR1 declares TMP1, which takes the freed slot. Reading
 * through the reference in MKR1 must fail (it is AE_AML_OPERAND_TYPE) and
 * must not yield TMP1's 0x66.
 *
 * Deliberately not ACPICA's behaviour: ACPICA 20260408 reads 0x66 here,
 * TMP1's value through TMP0's dead node (the clobbering this guards
 * against). Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "STALEREF", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:stale_reference:MN00:PASS:" })

    Name (EXC0, 0)
    Name (GPKG, Package (1) { 0 })

    Method (_ERR, 3, NotSerialized)
    {
        EXC0++
        Return (0)
    }

    Method (MKR0, 0, Serialized)
    {
        Name (TMP0, 0x55)
        Store (RefOf (TMP0), Index (GPKG, 0))

        If (DerefOf (DerefOf (Index (GPKG, 0))) != 0x55)
        {
            ERRS++
        }
    }

    Method (MKR1, 0, Serialized)
    {
        Name (TMP1, 0x66)
        Local0 = 0
        Local0 = DerefOf (DerefOf (Index (GPKG, 0)))

        If (Local0 == 0x66 || EXC0 == 0)
        {
            ERRS++
        }
    }

    Method (MN00, 0, Serialized)
    {
        MKR0 ()
        MKR1 ()
        Return (ERRS)
    }
}
