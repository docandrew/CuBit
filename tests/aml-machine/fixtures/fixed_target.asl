/*
 * Run with --error-method. The explicit conversion operators (ToBCD,
 * FromBCD, ToBuffer, ToDecimalString, ToHexString, ToInteger, ToString)
 * store their result unconverted: a named Integer, String or Buffer of
 * another type takes the result's type (ACPICA's ARGI_FIXED_TARGET,
 * AcpiExConvertToTargetType "store over existing type"), where Store
 * would convert into the target's type. ToInteger of a String is decimal
 * unless it starts 0x (ACPI 6.5 19.6.140). Store to Debug takes any
 * object. Found through ASLTS bdemo 6, 120 and 137. Each expected value is
 * what ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "FIXEDTGT", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:fixed_target:MN00:PASS:" })

    Name (EXC0, 0)

    Method (_ERR, 3, NotSerialized)
    {
        EXC0++
        Return (0)
    }

    /* Arg0 must equal Arg1. */
    Method (SAME, 2)
    {
        If (Arg0 != Arg1)
        {
            ERRS++
        }
    }

    Name (S000, "abcd")
    Name (S001, "abcd")
    Name (I000, 0)
    Name (I001, 0)
    Name (B000, Buffer (2) { 1, 2 })
    Name (S002, "x")
    Name (I002, 5)
    Name (I003, 0)
    Name (P000, Package (2) { 1, "two" })

    Method (MN00, 0, Serialized)
    {
        /* Fixed targets take the result's type. */
        ToBCD (1234, S000)
        SAME (ObjectType (S000), 1)
        SAME (S000, 0x1234)
        FromBCD (0x1234, S001)
        SAME (ObjectType (S001), 1)
        SAME (S001, 1234)
        ToHexString (0x1F, I000)
        SAME (ObjectType (I000), 2)
        SAME (I000, "0x1F")
        ToDecimalString (31, I001)
        SAME (ObjectType (I001), 2)
        SAME (I001, "31")
        ToInteger ("0x10", B000)
        SAME (ObjectType (B000), 1)
        SAME (B000, 16)
        ToBuffer (0x0201, S002)
        SAME (ObjectType (S002), 3)
        SAME (SizeOf (S002), 8)
        ToString (Buffer (3) { 0x41, 0x42, 0 }, Ones, I002)
        SAME (ObjectType (I002), 2)
        SAME (I002, "AB")

        /* Store still converts into the target's type. */
        Store ("0x22", I003)
        SAME (ObjectType (I003), 1)
        SAME (I003, 0x22)

        /* ToInteger of a String: decimal unless it starts 0x. */
        SAME (ToInteger ("123"), 123)
        SAME (ToInteger ("0x123"), 0x123)

        /* Debug takes any object. */
        Debug = P000
        Store (P000, Debug)

        SAME (EXC0, 0)
        Return (ERRS)
    }
}
