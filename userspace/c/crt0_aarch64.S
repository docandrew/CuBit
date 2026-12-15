/*
 * CuBit OS - AArch64 C Runtime Startup
 * Copyright (C) 2026 Jon Andrew
 *
 * Start code of the Ada services and freestanding C programs on AArch64:
 * _start is the shared one (userspace/runtime/start/cubit_start_aarch64.S),
 * which keeps the launch block's lengths and calls __cubit_language_start
 * below. That zeroes BSS, installs the main thread's thread area, runs the
 * C constructors, calls main(), then exits with main's return value.
 */

    .include "cubit_start_aarch64.S"

.section .text
.global __cubit_language_start
.type __cubit_language_start, %function
.weak __cubit_thread_start
.weak __cubit_program_end
.global _exit
.type _exit, %function

__cubit_language_start:
    /* End of the frame pointer list (for debuggers/stack traces): the
     * shared _start cleared x29/x30, so this frame record terminates walks
     * and keeps SP 16-byte aligned. */
    stp     x29, x30, [sp, #-16]!
    mov     x29, sp

    /* Zero BSS section (the launch lengths are initialized data). */
    adrp    x9, __bss_start
    add     x9, x9, :lo12:__bss_start
    adrp    x10, __bss_end
    add     x10, x10, :lo12:__bss_end
    sub     x11, x10, x9
    cmp     x11, #8
    b.lo    .Lbss_bytes
.Lbss_qwords:
    str     xzr, [x9], #8
    sub     x11, x11, #8
    cmp     x11, #8
    b.hs    .Lbss_qwords
.Lbss_bytes:
    cbz     x11, .Lbss_done
    strb    wzr, [x9], #1
    sub     x11, x11, #1
    b       .Lbss_bytes
.Lbss_done:

    /* The main thread's thread pointer (static TLS) and secondary stack
     * (CuBit.Thread_Areas.Start_Main), before any constructor or Ada code
     * can use them. Weak: a program that never uses the secondary stack
     * links none, and TPIDR_EL0 stays zero. */
    ldr     x9, .Lthread_start_addr
    cbz     x9, .Lthread_done
    blr     x9
.Lthread_done:

    /* Run C constructors. */
    adrp    x19, __init_array_start
    add     x19, x19, :lo12:__init_array_start
    adrp    x20, __init_array_end
    add     x20, x20, :lo12:__init_array_end
.Linit_next:
    cmp     x19, x20
    b.hs    .Linit_done
    ldr     x9, [x19], #8
    cbz     x9, .Linit_next
    blr     x9
    b       .Linit_next
.Linit_done:

    /* Call main(argc=0, argv=NULL) */
    mov     x0, xzr
    mov     x1, xzr
    bl      main

    /* main returned: flush console route if linked, then exit with main's
     * return value. */
    mov     w19, w0
    ldr     x9, .Lprogram_end_addr
    cbz     x9, .Lend_done
    blr     x9
.Lend_done:
    mov     w0, w19
    bl      _exit

_exit:
    mov     x8, #7          /* SYSCALL_EXIT = 7 */
    svc     #0
    b       _exit           /* should never return */

    .balign 8
.Lthread_start_addr:
    .quad   __cubit_thread_start
.Lprogram_end_addr:
    .quad   __cubit_program_end
    .size __cubit_language_start, . - __cubit_language_start
