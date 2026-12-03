/*
 * Run with --error-method. A Package declared while a table loads may name
 * objects declared after it (firmware does: q35's _PRT names its interrupt
 * link devices before declaring them). The names are resolved once the
 * tables are loaded (ACPICA's AcpiNsInitOnePackage): each such element is
 * then a reference to its object; one never declared stays uninitialized.
 * Found through acpi.svc's PCI interrupt routing on q35. Each expected
 * value is what ACPICA produces. Any mismatch counts in ERRS, which MN00
 * returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "FWDPKG", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:forward_package:MN00:PASS:" })

    Name (PKG0, Package () { DEV0, MTH0, INT0, 0x55 })

    Device (DEV0) { Name (_HID, EisaId ("PNP0C0F")) }
    Method (MTH0) { Return (7) }
    Name (INT0, 0x1234)

    /* Arg0 must equal Arg1. */
    Method (SAME, 2)
    {
        If (Arg0 != Arg1)
        {
            ERRS++
        }
    }

    Method (MN00, 0, Serialized)
    {
        SAME (ObjectType (PKG0 [0]), 6)
        SAME (ObjectType (PKG0 [1]), 8)
        SAME (ObjectType (PKG0 [2]), 1)
        SAME (DerefOf (PKG0 [3]), 0x55)
        Return (ERRS)
    }
}
