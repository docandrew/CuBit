/*
 * Named objects in packages and CopyObject to fields, as ACPICA has them:
 * a field unit or buffer field named in a Package initializer becomes the
 * value it reads when the package is built, while a named Integer stays
 * the object itself, so a later store shows through; a RefOf stored in an
 * element stays a reference when fetched (ACPI_REFCLASS_REFOF, not
 * ACPI_REFCLASS_NAME); CopyObject to a buffer field writes through it.
 * Found through ASLTS functional/reference m22c/m23f/m26e. Each expected
 * value is what ACPICA produces. Any mismatch counts in ERRS, which MN00
 * returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "PKGNAMES", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:package_names:MN00:PASS:" })

    OperationRegion (R000, SystemMemory, 0x0100, 0x0100)

    Field (R000, ByteAcc, NoLock, Preserve)
    {
        F900, 8
    }

    Name (BUF0, Buffer (4) { 1, 2, 3, 4 })
    CreateByteField (BUF0, 1, BF90)
    Name (I900, 5)
    Device (D900)
    {
        Name (_ADR, 0)
    }
    Name (P912, Package () { F900, BF90, I900, D900 })
    Name (P913, Package (1) {})

    Method (MN00, 0, Serialized)
    {
        If (ObjectType (P912 [0]) != 1 || ObjectType (P912 [1]) != 1 || ObjectType (P912 [3]) != 6)
        {
            ERRS++
        }

        I900 = 9

        If (DerefOf (P912 [2]) != 9)
        {
            ERRS++
        }

        /* A stored RefOf comes back a reference, then the object. */
        P913 [0] = RefOf (I900)
        Local2 = DerefOf (P913 [0])

        If (ObjectType (Local2) != 1 || DerefOf (Local2) != 9)
        {
            ERRS++
        }

        /* CopyObject to a buffer field writes the low byte through. */
        CopyObject (0x9999992B, BF90)

        If (DerefOf (BUF0 [1]) != 0x2B)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
