//------------------------------------------------------------------------------
// CuBitOS — AArch64 EL1 Exception Vector Table (VBAR_EL1), interruptReturn,
// and Fault-Recoverable User Memory Access Primitives
//
// 16-entry 2048-byte aligned table saving full GPRs (x0..x30) + ELR_EL1 +
// SPSR_EL1 + SP_EL0 + ESR_EL1 + FAR_EL1 in a 288-byte 16-byte-aligned frame
// and dispatching to Ada (aarch64_handle_exception).
// Lower-EL AArch64 Synchronous SVC #0 (EC = 0x15) routes directly to
// syscallEntry without clobbering x0..x8.
//------------------------------------------------------------------------------

.section .text

.macro vec_stub kind
    .balign 128
    stp     x0, x1, [sp, #-288]!
    mov     x0, #\kind
    b       exc_common
.endm

.balign 2048
.global vector_table
vector_table:
    // Current EL with SP_EL0
    vec_stub 0      // Synchronous
    vec_stub 1      // IRQ / vIRQ
    vec_stub 2      // FIQ / vFIQ
    vec_stub 3      // SError / vSError

    // Current EL with SP_ELx
    vec_stub 4      // Synchronous
    vec_stub 5      // IRQ / vIRQ
    vec_stub 6      // FIQ / vFIQ
    vec_stub 7      // SError / vSError

    // Lower EL using AArch64
    .balign 128     // 8: Synchronous (check EC == 0x15 SVC64 -> syscallEntry)
    str     x9, [sp, #-16]!
    mrs     x9, esr_el1
    ubfx    x9, x9, #26, #6
    cmp     x9, #0x15
    b.eq    .L_svc_from_el0
    ldr     x9, [sp], #16
    stp     x0, x1, [sp, #-288]!
    mov     x0, #8
    b       exc_common

    vec_stub 9      // IRQ / vIRQ
    vec_stub 10     // FIQ / vFIQ
    vec_stub 11     // SError / vSError

    // Lower EL using AArch32
    vec_stub 12     // Synchronous
    vec_stub 13     // IRQ / vIRQ
    vec_stub 14     // FIQ / vFIQ
    vec_stub 15     // SError / vSError

    .balign 128

.L_svc_from_el0:
    ldr     x9, [sp], #16
    b       syscallEntry

exc_common:
    stp     x2,  x3,  [sp, #16]
    stp     x4,  x5,  [sp, #32]
    stp     x6,  x7,  [sp, #48]
    stp     x8,  x9,  [sp, #64]
    stp     x10, x11, [sp, #80]
    stp     x12, x13, [sp, #96]
    stp     x14, x15, [sp, #112]
    stp     x16, x17, [sp, #128]
    stp     x18, x19, [sp, #144]
    stp     x20, x21, [sp, #160]
    stp     x22, x23, [sp, #176]
    stp     x24, x25, [sp, #192]
    stp     x26, x27, [sp, #208]
    stp     x28, x29, [sp, #224]

    mrs     x9,  elr_el1
    mrs     x10, spsr_el1
    mrs     x11, sp_el0
    mrs     x12, esr_el1
    mrs     x13, far_el1
    stp     x30, x9,  [sp, #240]
    stp     x10, x11, [sp, #256]
    stp     x12, x13, [sp, #272]

    // For Lower-EL AArch64 traps/IRQs (Vector_Kind 8..11), also stash a full
    // 31-GPR + ELR/SPSR/SP_EL0 snapshot at kernelStackBase + 16 (Tag = 2) so
    // live hot-swap can resume IRQ-preempted EL0 threads without register loss.
    cmp     x0, #8
    b.lo    .L_exc_call
    cmp     x0, #11
    b.hi    .L_exc_call

    add     x14, sp, #288           // kernelStackTop
    sub     x14, x14, #2, lsl #12   // kernelStackBase
    add     x14, x14, #16           // kernelStackBase + 16
    ldp     x15, x16, [sp, #0]
    stp     x15, x16, [x14, #0]
    ldp     x15, x16, [sp, #16]
    stp     x15, x16, [x14, #16]
    ldp     x15, x16, [sp, #32]
    stp     x15, x16, [x14, #32]
    ldp     x15, x16, [sp, #48]
    stp     x15, x16, [x14, #48]
    ldp     x15, x16, [sp, #64]
    stp     x15, x16, [x14, #64]
    ldp     x15, x16, [sp, #80]
    stp     x15, x16, [x14, #80]
    ldp     x15, x16, [sp, #96]
    stp     x15, x16, [x14, #96]
    ldp     x15, x16, [sp, #112]
    stp     x15, x16, [x14, #112]
    ldp     x15, x16, [sp, #128]
    stp     x15, x16, [x14, #128]
    ldp     x15, x16, [sp, #144]
    stp     x15, x16, [x14, #144]
    ldp     x15, x16, [sp, #160]
    stp     x15, x16, [x14, #160]
    ldp     x15, x16, [sp, #176]
    stp     x15, x16, [x14, #176]
    ldp     x15, x16, [sp, #192]
    stp     x15, x16, [x14, #192]
    ldp     x15, x16, [sp, #208]
    stp     x15, x16, [x14, #208]
    ldp     x15, x16, [sp, #224]
    stp     x15, x16, [x14, #224]
    str     x30, [x14, #240]
    str     x9,  [x14, #248]        // ELR_EL1
    stp     x10, x11, [x14, #256]   // SPSR_EL1, SP_EL0
    mov     x15, #2
    str     x15, [x14, #272]        // Tag = 2 (exc_common EL0)

.L_exc_call:
    // x0 already holds Vector_Kind; pass Frame pointer in x1
    mov     x1, sp
    mov     x29, xzr
    bl      aarch64_handle_exception

    msr     daifset, #15
    ldp     x10, x11, [sp, #256]
    tst     x10, #0xF
    b.ne    .L_exc_restore
    add     x14, sp, #288
    sub     x14, x14, #2, lsl #12
    add     x14, x14, #16
    str     xzr, [x14, #272]        // Clear EL0 extra-regs Tag before eret
.L_exc_restore:
    ldp     x30, x9,  [sp, #240]
    msr     spsr_el1, x10
    msr     elr_el1,  x9
    msr     sp_el0,   x11

    ldp     x28, x29, [sp, #224]
    ldp     x26, x27, [sp, #208]
    ldp     x24, x25, [sp, #192]
    ldp     x22, x23, [sp, #176]
    ldp     x20, x21, [sp, #160]
    ldp     x18, x19, [sp, #144]
    ldp     x16, x17, [sp, #128]
    ldp     x14, x15, [sp, #112]
    ldp     x12, x13, [sp, #96]
    ldp     x10, x11, [sp, #80]
    ldp     x8,  x9,  [sp, #64]
    ldp     x6,  x7,  [sp, #48]
    ldp     x4,  x5,  [sp, #32]
    ldp     x2,  x3,  [sp, #16]
    ldp     x0,  x1,  [sp], #288
    eret

//------------------------------------------------------------------------------
// interruptReturn
//
// Entered from aarch64_forkret with SP pointing to Stackframe.InterruptStackFrame
// (176 bytes at kernelStackTop - 176). Transitions cleanly to EL1h (kernel
// thread) or EL0t (user thread) via eret.
//------------------------------------------------------------------------------
.global interruptReturn
.type interruptReturn, %function
interruptReturn:
    msr     daifset, #15

    ldr     x9,  [sp, #144]         // cs (0 = kernel EL1h, 3 = user EL0t)
    tst     x9,  #3
    b.ne    .L_return_to_el0

    // Kernel thread initial entry (EL1h)
    ldr     x9,  [sp, #136]         // rip -> ELR_EL1
    ldr     x10, [sp, #152]         // rflags -> SPSR_EL1
    bic     x10, x10, #0x3C0        // ensure DAIF unmasked
    bic     x10, x10, #0xF
    orr     x10, x10, #0x4          // EL1h (M[3:0] = 0b0101)
    orr     x10, x10, #0x1
    msr     elr_el1, x9
    msr     spsr_el1, x10

    ldr     x0,  [sp, #48]          // rdi (optional argument)
    add     sp, sp, #176
    eret

.L_return_to_el0:
    ldr     x9,  [sp, #136]         // rip -> ELR_EL1
    ldr     x10, [sp, #152]         // rflags -> SPSR_EL1
    mov     x12, #0x3CF
    bic     x10, x10, x12           // clear M[3:0] (EL0t) and DAIF (unmasked)
    ldr     x11, [sp, #160]         // rsp -> SP_EL0
    msr     elr_el1, x9
    msr     spsr_el1, x10
    msr     sp_el0, x11

    // Check errorCode for Initial_Frame_Tag (0x494E4954 = "INIT")
    ldr     w12, [sp, #128]
    movz    w13, #0x4954
    movk    w13, #0x494E, lsl #16
    cmp     w12, w13
    b.ne    .L_return_el0_regs

    // Initial user process/thread entry: x0 = rdi (argument), x1 = rsi (second)
    ldr     x0, [sp, #48]
    ldr     x1, [sp, #40]
    mov     x2,  xzr
    mov     x3,  xzr
    mov     x4,  xzr
    mov     x5,  xzr
    mov     x6,  xzr
    mov     x7,  xzr
    mov     x8,  xzr
    mov     x9,  xzr
    mov     x10, xzr
    mov     x11, xzr
    mov     x12, xzr
    mov     x13, xzr
    mov     x14, xzr
    mov     x15, xzr
    mov     x16, xzr
    mov     x17, xzr
    mov     x18, xzr
    mov     x19, xzr
    mov     x20, xzr
    mov     x21, xzr
    mov     x22, xzr
    mov     x23, xzr
    mov     x24, xzr
    mov     x25, xzr
    mov     x26, xzr
    mov     x27, xzr
    mov     x28, xzr
    mov     x29, xzr
    mov     x30, xzr
    add     sp, sp, #176
    eret

.L_return_el0_regs:
    // x9 = kernelStackBase + 16
    add     x9, sp, #176
    sub     x9, x9, #2, lsl #12
    add     x9, x9, #16

    // Check ss: 1 = rewound syscall, 2 = IRQ/sync-preempted EL0 frame, 0 = normal
    ldr     x10, [sp, #168]
    cmp     x10, #1
    b.eq    .L_el0_restore_rewound
    cmp     x10, #2
    b.eq    .L_el0_restore_exc

    // ss == 0: normal continuation return (Resume_Call/Receive/Wait/Sleep/Ready)
    ldr     x0,  [sp, #0]
    ldr     x1,  [sp, #48]
    ldr     x2,  [sp, #40]
    ldr     x3,  [sp, #24]
    ldr     x4,  [sp, #56]
    ldr     x5,  [sp, #64]
    ldr     x6,  [sp, #72]
    ldr     x7,  [sp, #88]

    ldr     x10, [x9, #272]
    cmp     x10, #1
    b.ne    .L_el0_no_extra

    // Blocked at syscallEntry: restore x8..x30 intact without losing x24..x28/x30
    str     xzr, [x9, #272]
    ldr     x8,       [x9, #64]
    ldp     x10, x11, [x9, #80]
    ldp     x12, x13, [x9, #96]
    ldp     x14, x15, [x9, #112]
    ldp     x16, x17, [x9, #128]
    ldp     x18, x19, [x9, #144]
    ldp     x20, x21, [x9, #160]
    ldp     x22, x23, [x9, #176]
    ldp     x24, x25, [x9, #192]
    ldp     x26, x27, [x9, #208]
    ldp     x28, x29, [x9, #224]
    ldr     x30,      [x9, #240]
    ldr     x9,       [x9, #72]
    add     sp, sp, #176
    eret

.L_el0_no_extra:
    ldr     x19, [sp, #8]
    ldr     x20, [sp, #80]
    ldr     x21, [sp, #96]
    ldr     x22, [sp, #104]
    ldr     x23, [sp, #112]
    ldr     x29, [sp, #32]
    mov     x8,  xzr
    mov     x9,  xzr
    mov     x10, xzr
    mov     x11, xzr
    mov     x12, xzr
    mov     x13, xzr
    mov     x14, xzr
    mov     x15, xzr
    mov     x16, xzr
    mov     x17, xzr
    mov     x18, xzr
    mov     x24, xzr
    mov     x25, xzr
    mov     x26, xzr
    mov     x27, xzr
    mov     x28, xzr
    mov     x30, xzr
    add     sp, sp, #176
    eret

.L_el0_restore_rewound:
    // Rewound syscall (ss == 1): preserve ALL args x0..x6, x7, and x8 (= intNum)
    str     xzr, [x9, #272]
    ldp     x0,  x1,  [x9, #0]
    ldp     x2,  x3,  [x9, #16]
    ldp     x4,  x5,  [x9, #32]
    ldp     x6,  x7,  [x9, #48]
    ldr     x8,       [sp, #120]
    ldp     x10, x11, [x9, #80]
    ldp     x12, x13, [x9, #96]
    ldp     x14, x15, [x9, #112]
    ldp     x16, x17, [x9, #128]
    ldp     x18, x19, [x9, #144]
    ldp     x20, x21, [x9, #160]
    ldp     x22, x23, [x9, #176]
    ldp     x24, x25, [x9, #192]
    ldp     x26, x27, [x9, #208]
    ldp     x28, x29, [x9, #224]
    ldr     x30,      [x9, #240]
    ldr     x9,       [x9, #72]
    add     sp, sp, #176
    eret

.L_el0_restore_exc:
    // IRQ/sync-preempted EL0 frame (ss == 2): restore all 31 GPRs x0..x30
    str     xzr, [x9, #272]
    ldp     x0,  x1,  [x9, #0]
    ldp     x2,  x3,  [x9, #16]
    ldp     x4,  x5,  [x9, #32]
    ldp     x6,  x7,  [x9, #48]
    ldr     x8,       [x9, #64]
    ldp     x10, x11, [x9, #80]
    ldp     x12, x13, [x9, #96]
    ldp     x14, x15, [x9, #112]
    ldp     x16, x17, [x9, #128]
    ldp     x18, x19, [x9, #144]
    ldp     x20, x21, [x9, #160]
    ldp     x22, x23, [x9, #176]
    ldp     x24, x25, [x9, #192]
    ldp     x26, x27, [x9, #208]
    ldp     x28, x29, [x9, #224]
    ldr     x30,      [x9, #240]
    ldr     x9,       [x9, #72]
    add     sp, sp, #176
    eret
.size interruptReturn, . - interruptReturn

//------------------------------------------------------------------------------
// Fault-Recoverable User Memory Access Primitives (Process.User_Memory /
// Process.Map_Probe) using unprivileged LDTR/STTR (PAN-safe on ARMv8.1+).
//------------------------------------------------------------------------------
.equ USER_LIMIT, 0x0000800000000000

.macro clamp_user_addr reg, len_reg
    mov     x9, #USER_LIMIT
    cmp     \len_reg, x9
    b.hs    99f
    sub     x9, x9, \len_reg
    cmp     \reg, x9
    csel    \reg, \reg, xzr, lo
    b       98f
99:
    mov     \reg, xzr
98:
.endm

.macro bump_user_access_faults
    adrp    x9, cubitUserAccessFaults
    add     x9, x9, :lo12:cubitUserAccessFaults
97:
    ldaxr   x10, [x9]
    add     x10, x10, #1
    stlxr   w11, x10, [x9]
    cbnz    w11, 97b
.endm

.global cubitUserReadProbe
.type cubitUserReadProbe, %function
cubitUserReadProbe:
userReadProbeInsn:
    ldtrb   w1, [x0]
    mov     w0, #0
    ret
userReadProbeFault:
    mov     w0, #1
    ret
.size cubitUserReadProbe, . - cubitUserReadProbe

.global cubitKernelReadProbe
.type cubitKernelReadProbe, %function
cubitKernelReadProbe:
kernelReadProbeInsn:
    ldr     x2, [x0]
    str     x2, [x1]
    mov     w0, #0
    ret
kernelReadProbeFault:
    str     xzr, [x1]
    mov     w0, #1
    ret
.size cubitKernelReadProbe, . - cubitKernelReadProbe

.global cubitCopyFromUser
.type cubitCopyFromUser, %function
cubitCopyFromUser:
    // x0 = dst_kernel, x1 = src_user, x2 = bytes
    clamp_user_addr x1, x2
    cbz     x2, 2f
1:
copyFromUserInsn:
    ldtrb   w3, [x1]
    strb    w3, [x0], #1
    add     x1, x1, #1
    subs    x2, x2, #1
    b.ne    1b
2:
    mov     w0, #0
    ret
copyFromUserFault:
    bump_user_access_faults
    mov     w0, #1
    ret
.size cubitCopyFromUser, . - cubitCopyFromUser

.global cubitCopyToUser
.type cubitCopyToUser, %function
cubitCopyToUser:
    // x0 = dst_user, x1 = src_kernel, x2 = bytes
    clamp_user_addr x0, x2
    cbz     x2, 2f
1:
    ldrb    w3, [x1], #1
copyToUserInsn:
    sttrb   w3, [x0]
    add     x0, x0, #1
    subs    x2, x2, #1
    b.ne    1b
2:
    mov     w0, #0
    ret
copyToUserFault:
    bump_user_access_faults
    mov     w0, #1
    ret
.size cubitCopyToUser, . - cubitCopyToUser

.global cubitUserLoad32
.type cubitUserLoad32, %function
cubitUserLoad32:
    // x0 = user_addr, x1 = out_u32
    mov     x2, #4
    clamp_user_addr x0, x2
userLoad32Insn:
    ldtr    w2, [x0]
    str     w2, [x1]
    mov     w0, #0
    ret
userLoad32Fault:
    bump_user_access_faults
    mov     w0, #1
    ret
.size cubitUserLoad32, . - cubitUserLoad32

.global cubitUserStore32
.type cubitUserStore32, %function
cubitUserStore32:
    // x0 = user_addr, w1 = value
    mov     x2, #4
    clamp_user_addr x0, x2
userStore32Insn:
    sttr    w1, [x0]
    mov     w0, #0
    ret
userStore32Fault:
    bump_user_access_faults
    mov     w0, #1
    ret
.size cubitUserStore32, . - cubitUserStore32

//------------------------------------------------------------------------------
// aarch64_try_user_access_fixup (x0 = ELR_EL1) -> x0 = fixup PC or 0
//------------------------------------------------------------------------------
.global aarch64_try_user_access_fixup
.type aarch64_try_user_access_fixup, %function
aarch64_try_user_access_fixup:
    adrp    x9, .L_fixup_table
    add     x9, x9, :lo12:.L_fixup_table
    adrp    x10, .L_fixup_table_end
    add     x10, x10, :lo12:.L_fixup_table_end
1:
    cmp     x9, x10
    b.hs    2f
    ldp     x11, x12, [x9], #16
    cmp     x0, x11
    b.ne    1b
    mov     x0, x12
    ret
2:
    mov     x0, xzr
    ret
.size aarch64_try_user_access_fixup, . - aarch64_try_user_access_fixup

.section .rodata
.balign 8
.L_fixup_table:
    .quad   userReadProbeInsn,   userReadProbeFault
    .quad   kernelReadProbeInsn, kernelReadProbeFault
    .quad   copyFromUserInsn,    copyFromUserFault
    .quad   copyToUserInsn,      copyToUserFault
    .quad   userLoad32Insn,      userLoad32Fault
    .quad   userStore32Insn,     userStore32Fault
.L_fixup_table_end:
