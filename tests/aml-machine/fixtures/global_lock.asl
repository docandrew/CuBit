/*
 * Run with --error-method. Hosted runner only: its FACS Global Lock is
 * driven and read through space 0x9B (GLMD: 0 always free, 1 always held
 * by firmware, 2 held every other time it is taken; GLTK, GLRL: takes and
 * releases done; GLHD: held now). As ACPICA's AcpiEvAcquireGlobalLock:
 * - a field with LockRule Lock takes \_GL (Mutex and FACS lock) around its
 *   access, waiting while firmware holds the FACS lock, and gives it back;
 * - Acquire (\_GL) takes both, waiting with a timeout; with none, or once
 *   its timeout passes, firmware holding the lock makes it time out (True);
 * - held by AML already, a Lock field nests: the FACS lock is taken and let
 *   go once.
 * Any mismatch counts in ERRS, which MN00 returns.
 */
DefinitionBlock ("", "DSDT", 2, "CUBIT", "GLOBLOCK", 1)
{
    Name (ERRS, 0)
    Name (RMRC, 1)
    Name (RP0P, Package (1) { ":STST:fixture:global_lock:MN00:PASS:" })

    Name (EXC0, 0)

    OperationRegion (MEM0, SystemMemory, 0x2000, 0x10)
    OperationRegion (FACS, 0x9B, 0, 4)

    Field (MEM0, ByteAcc, Lock, Preserve)
    {
        LF0, 8
    }

    Field (FACS, ByteAcc, NoLock, Preserve)
    {
        GLMD, 8, GLTK, 8, GLRL, 8, GLHD, 8
    }

    Method (_ERR, 3, NotSerialized)
    {
        EXC0++
        Return (0)
    }

    Method (MN00, 0, Serialized)
    {
        /* A Lock field: firmware holds the lock first time, then lets go. */
        GLMD = 2
        LF0 = 5

        If (LF0 != 5 || GLHD != 0 || GLTK != GLRL || GLTK != 2)
        {
            ERRS++
        }

        /* Acquire waits for firmware, Release lets go. */
        If (Acquire (\_GL, 0xFFFF) || GLHD != 1)
        {
            ERRS++
        }

        /* Nested: held already, the Lock field takes no FACS lock. */
        Local0 = GLTK
        LF0 = 6

        If (GLTK != Local0 || GLHD != 1)
        {
            ERRS++
        }

        Release (\_GL)

        If (GLHD != 0 || GLTK != GLRL)
        {
            ERRS++
        }

        /* Firmware holds it: no timeout times out at once, and 10 ms after
           ten. */
        GLMD = 1

        If (!Acquire (\_GL, 0) || !Acquire (\_GL, 10) || GLHD != 0)
        {
            ERRS++
        }

        GLMD = 0

        If (EXC0 != 0)
        {
            ERRS++
        }

        Return (ERRS)
    }
}
