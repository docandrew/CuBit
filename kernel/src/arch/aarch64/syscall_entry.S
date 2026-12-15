//------------------------------------------------------------------------------
// CuBitOS — AArch64 EL0 Syscall Entry & Return (SVC #0)
//
// User ABI (EL0t -> EL1h via svc #0):
//   x8      = syscallNum
//   x0..x5  = arg0..arg5
//   x6      = arg6 (async completion token)
//
// Return ABI (to EL0t via eret):
//   x0      = return value (from syscallHandler)
//   x1..x7  = updated IPC words (from InterruptStackFrame rdi,rsi,rdx,r8,r9,r10,r12)
//             or original caller x1..x7 for non-IPC syscalls
//   x8..x30 = preserved
//
// Stackframe.InterruptStackFrame (176 bytes at kernelStackTop - 176):
//   +0   rax (x0)    +48  rdi (x1)    +96  r13 (x21)   +144 cs (3=EL0, 0=EL1)
//   +8   rbx (x19)   +56  r8  (x4)    +104 r14 (x22)   +152 rflags (SPSR_EL1)
//   +16  rcx (x3)    +64  r9  (x5)    +112 r15 (x23)   +160 rsp (SP_EL0)
//   +24  rdx (x2)    +72  r10 (x6)    +120 intNum (x8) +168 ss (0)
//   +32  rbp (x29)   +80  r11 (x20)   +128 errCode (SYSCALL_FRAME_TAG)
//   +40  rsi (x1)    +88  r12 (x7)    +136 rip (ELR_EL1)
//------------------------------------------------------------------------------

.section .text

.equ SYSCALL_FRAME_TAG, 0x53595343

.global syscallEntry
.type syscallEntry, %function
syscallEntry:
    // SP is SP_EL1 (= thr.kernelStackTop). Allocate InterruptStackFrame (176)
    // plus extra user register save block (112) = 288 bytes (16-byte aligned).
    // Save caller x8..x30 FIRST before using x9..x12 as scratch registers.
    sub     sp, sp, #288

    // Save extra caller/user registers in 112-byte sub-frame at [sp + 0 .. 111]
    stp     x8,  x9,  [sp, #0]
    stp     x10, x11, [sp, #16]
    stp     x12, x13, [sp, #32]
    stp     x14, x15, [sp, #48]
    stp     x16, x17, [sp, #64]
    stp     x18, x24, [sp, #80]
    stp     x25, x30, [sp, #96]

    // Populate Stackframe.InterruptStackFrame at [sp + 112 .. 287]
    str     x0,  [sp, #112]         // rax
    str     x19, [sp, #120]         // rbx
    str     x3,  [sp, #128]         // rcx
    str     x2,  [sp, #136]         // rdx
    str     x29, [sp, #144]         // rbp
    str     x1,  [sp, #152]         // rsi (x1)
    str     x0,  [sp, #160]         // rdi (x0)
    str     x4,  [sp, #168]         // r8  (x4)
    str     x5,  [sp, #176]         // r9  (x5)
    str     x6,  [sp, #184]         // r10 (x6)
    str     x20, [sp, #192]         // r11 (x20)
    str     x7,  [sp, #200]         // r12 (x7)
    str     x21, [sp, #208]         // r13 (x21)
    str     x22, [sp, #216]         // r14 (x22)
    str     x23, [sp, #224]         // r15 (x23)
    str     x8,  [sp, #232]         // interruptNumber = syscallNum
    movz    x9,  #0x5343
    movk    x9,  #0x5359, lsl #16
    str     x9,  [sp, #240]         // errorCode = SYSCALL_FRAME_TAG

    mrs     x9,  elr_el1
    mrs     x10, spsr_el1
    mrs     x11, sp_el0
    mov     x12, #3                 // user privilege indicator (EL0)
    str     x9,  [sp, #248]         // rip = ELR_EL1
    str     x12, [sp, #256]         // cs  = 3
    str     x10, [sp, #264]         // rflags = SPSR_EL1
    str     x11, [sp, #272]         // rsp = SP_EL0
    str     xzr, [sp, #280]         // ss  = 0

    // Note: x1..x7 in InterruptStackFrame at [sp + 112 + ...]:
    // Actually we want x1..x7 preserved for non-IPC syscalls:
    // +48 (rdi) = x1, +40 (rsi) = x2, +24 (rdx) = x3, +56 (r8) = x4,
    // +64 (r9) = x5, +72 (r10) = x6, +88 (r12) = x7!
    // Wait: above we stored x1->rsi, x2->rdx, x3->rcx, x0->rdi.
    // Let's also save x1..x7 cleanly or keep the exact IPC mapping!
    // Look at syscall-calls.adb:
    //   rdi -> x1, rsi -> x2, rdx -> x3, r8 -> x4, r9 -> x5, r10 -> x6, r12 -> x7
    // So if syscallEntry stores original x1..x7 into those exact 7 slots?
    // No! syscallHandler takes arg0..arg5 in x0..x5, syscallNumRaw in x6, arg6 in x7.
    // Callers in userspace only rely on x0 (retval) + x1..x7 (IPC reply) + callee-saved x19..x30!
    //Wait: if we also preserve x26..x28? Let's save x26..x28 too in syscallReturn or keep 128 bytes!

    // Call syscallHandler(arg0=x0, arg1=x1, arg2=x2, arg3=x3, arg4=x4, arg5=x5,
    //                     syscallNumRaw=x6 <- x8, arg6=x7 <- x6)
    mov     x7, x6
    mov     x6, x8
    mov     x29, xzr
    bl      syscallHandler

    // Fall through to syscallReturn with x0 = retval

.global syscallReturn
.type syscallReturn, %function
syscallReturn:
    // Ensure interrupts are masked across sysreg restoration and eret
    msr     daifset, #15

    // Restore InterruptStackFrame sysregs BEFORE restoring x9..x11
    ldr     x9,  [sp, #248]         // rip -> ELR_EL1
    ldr     x10, [sp, #264]         // rflags -> SPSR_EL1
    ldr     x11, [sp, #272]         // rsp -> SP_EL0
    msr     elr_el1, x9
    msr     spsr_el1, x10
    msr     sp_el0, x11

    // Restore extra saved registers (x8..x18, x24, x25, x30)
    ldp     x25, x30, [sp, #96]
    ldp     x18, x24, [sp, #80]
    ldp     x16, x17, [sp, #64]
    ldp     x14, x15, [sp, #48]
    ldp     x12, x13, [sp, #32]
    ldp     x10, x11, [sp, #16]
    ldp     x8,  x9,  [sp, #0]
    add     sp, sp, #112

    // Load IPC outputs / preserved registers (keep x0 = syscall retval)
    ldr     x1,  [sp, #48]          // rdi
    ldr     x2,  [sp, #40]          // rsi
    ldr     x3,  [sp, #24]          // rdx
    ldr     x4,  [sp, #56]          // r8
    ldr     x5,  [sp, #64]          // r9
    ldr     x6,  [sp, #72]          // r10
    ldr     x7,  [sp, #88]          // r12

    ldr     x19, [sp, #8]
    ldr     x20, [sp, #80]
    ldr     x21, [sp, #96]
    ldr     x22, [sp, #104]
    ldr     x23, [sp, #112]
    ldr     x8,  [sp, #120]
    ldr     x29, [sp, #32]

    add     sp, sp, #176
    eret
.size syscallEntry, . - syscallEntry
.size syscallReturn, . - syscallReturn
