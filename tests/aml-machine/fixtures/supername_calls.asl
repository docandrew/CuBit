/*
 * Run with --error-method. A method name in a SuperName or Target operand
 * is a call, with its arguments (ACPICA AcpiPsGetNextNamepath); only in a
 * SimpleName (RefOf, CondRefOf, ObjectType, CopyObject's destination) does
 * it name the method itself. ConcatenateResTemplate checks each template's
 * descriptors as ACPICA does: an unknown type is
 * AE_AML_INVALID_RESOURCE_TYPE, a wrong length AE_AML_BAD_RESOURCE_LENGTH.
 * Found through ASLTS exceptions/exc_operand2 m4b1. Each expected value is
 * what ACPICA produces. Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "SUPRCALL", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:supername_calls:MN00:PASS:" })

    Name (EXC0, 0)
    Name (EX00, 0)
    Name (CNT, 0)
    Name (X000, 7)

    Method (_ERR, 3, NotSerialized)
    {
        EX00 = Arg0
        EXC0++
        Return (0)
    }

    Method (M000, 1)
    {
        CNT = Arg0
        Return (0x89ABCDEF)
    }

    Method (M001, 0)
    {
        Return (RefOf (X000))
    }

    Method (MN00, 0, Serialized)
    {
        /* Called: Acquire of its Integer result is the operand type error. */
        Local1 = Acquire (M000 (5), 0x0000)

        If (CNT != 5)
        {
            ERRS++
        }

        Local1 = Wait (M000 (7), 0)

        If (CNT != 7 || EXC0 != 4)
        {
            ERRS++
        }

        /* Named, not called. */
        If (ObjectType (M000) != 8 || CNT != 7)
        {
            ERRS++
        }

        /* A Store to a call stores through the reference it returns. */
        Store (9, M001 ())

        If (X000 != 9)
        {
            ERRS++
        }

        EXC0 = 0
        ConcatenateResTemplate (0x76543210, Buffer (2) { 0x79, 0x00 }, Local1)

        If (EXC0 != 1 || EX00 != 0x3017)
        {
            ERRS++
        }

        EXC0 = 0
        ConcatenateResTemplate (Buffer (2) { 0x79, 0x00 }, 0x41, Local1)

        If (EXC0 != 1 || EX00 != 0x301F)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
