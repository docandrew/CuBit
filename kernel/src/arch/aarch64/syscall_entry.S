//------------------------------------------------------------------------------
// CuBitOS — AArch64 EL0 Syscall Entry & Return (SVC #0)
//
// User ABI (EL0t -> EL1h via svc #0):
//   x8      = syscallNum
//   x0..x5  = arg0..arg5
//   x6      = arg6 (async completion token)
//
// Return ABI (to EL0t via eret):
//   Normal / IPC syscall (ss == 0):
//     x0      = return value (from syscallHandler)
//     x1..x7  = updated IPC words (from InterruptStackFrame rdi,rsi,rdx,r8,r9,r10,r12)
//     x8..x30 = preserved from kernelStackBase + 16 snapshot
//   Rewound syscall (ss == 1, set by Process_Arch.Rewind_Syscall_Entry):
//     x0..x30 = restored intact (with x8 = interruptNumber, ELR_EL1 = svc #0)
//
// Stackframe.InterruptStackFrame (176 bytes at kernelStackTop - 176):
//   +0   rax (x0)    +48  rdi (x0/out1) +96  r13 (x21)   +144 cs (3=EL0, 0=EL1)
//   +8   rbx (x19)   +56  r8  (x4)      +104 r14 (x22)   +152 rflags (SPSR_EL1)
//   +16  rcx (x3)    +64  r9  (x5)      +112 r15 (x23)   +160 rsp (SP_EL0)
//   +24  rdx (x2)    +72  r10 (x6)      +120 intNum (x8) +168 ss (0=norm,1=rewind,2=exc)
//   +32  rbp (x29)   +80  r11 (x20)     +128 errCode (SYSCALL_FRAME_TAG)
//   +40  rsi (x1)    +88  r12 (x7)      +136 rip (ELR_EL1)
//
// Full EL0 Extra-Regs Snapshot (280 bytes at kernelStackBase + 16 = kernelStackTop - 8176):
//   +0..+240 : x0..x30 (31 * 8 B)
//   +248     : ELR_EL1
//   +256     : SPSR_EL1
//   +264     : SP_EL0
//   +272     : Tag (0 = none, 1 = syscallEntry, 2 = exc_common EL0)
//------------------------------------------------------------------------------

.section .text

.equ SYSCALL_FRAME_TAG, 0x53595343

.global syscallEntry
.type syscallEntry, %function
syscallEntry:
    // SP is SP_EL1 (= thr.kernelStackTop = kernelStackBase + 8192).
    // Allocate 112-byte scratch + 176-byte InterruptStackFrame = 288 bytes.
    sub     sp, sp, #288

    // Temporarily stash x9, x10 so we can compute kernelStackBase + 16.
    stp     x9, x10, [sp, #0]
    add     x9, sp, #288            // x9 = kernelStackTop
    sub     x9, x9, #2, lsl #12     // x9 = kernelStackBase (Top - 8192)
    add     x9, x9, #16             // x9 = kernelStackBase + 16

    // Save all 31 user GPRs intact at [kernelStackBase + 16].
    stp     x0,  x1,  [x9, #0]
    stp     x2,  x3,  [x9, #16]
    stp     x4,  x5,  [x9, #32]
    stp     x6,  x7,  [x9, #48]
    str     x8,       [x9, #64]
    stp     x11, x12, [x9, #88]
    stp     x13, x14, [x9, #104]
    stp     x15, x16, [x9, #120]
    stp     x17, x18, [x9, #136]
    stp     x19, x20, [x9, #152]
    stp     x21, x22, [x9, #168]
    stp     x23, x24, [x9, #184]
    stp     x25, x26, [x9, #200]
    stp     x27, x28, [x9, #216]
    stp     x29, x30, [x9, #232]

    ldp     x11, x12, [sp, #0]      // original x9, x10
    stp     x11, x12, [x9, #72]     // save original x9, x10

    mrs     x10, elr_el1
    mrs     x11, spsr_el1
    mrs     x12, sp_el0
    str     x10, [x9, #248]         // saved ELR_EL1
    stp     x11, x12, [x9, #256]    // saved SPSR_EL1, SP_EL0
    mov     x13, #1
    str     x13, [x9, #272]         // Tag = 1 (syscallEntry)

    // Populate Stackframe.InterruptStackFrame at [sp + 112 .. 287]
    str     x0,  [sp, #112]         // rax
    str     x19, [sp, #120]         // rbx
    str     x3,  [sp, #128]         // rcx
    str     x2,  [sp, #136]         // rdx
    str     x29, [sp, #144]         // rbp
    str     x1,  [sp, #152]         // rsi (x1 / arg1)
    str     x0,  [sp, #160]         // rdi (x0 / arg0)
    str     x4,  [sp, #168]         // r8  (x4 / arg4)
    str     x5,  [sp, #176]         // r9  (x5 / arg5)
    str     x6,  [sp, #184]         // r10 (x6 / arg6)
    str     x20, [sp, #192]         // r11 (x20)
    str     x7,  [sp, #200]         // r12 (x7)
    str     x21, [sp, #208]         // r13 (x21)
    str     x22, [sp, #216]         // r14 (x22)
    str     x23, [sp, #224]         // r15 (x23)
    str     x8,  [sp, #232]         // interruptNumber = syscallNum
    movz    x9,  #0x5343
    movk    x9,  #0x5359, lsl #16
    str     x9,  [sp, #240]         // errorCode = SYSCALL_FRAME_TAG

    mov     x13, #3                 // user privilege indicator (EL0)
    str     x10, [sp, #248]         // rip = ELR_EL1
    str     x13, [sp, #256]         // cs  = 3
    str     x11, [sp, #264]         // rflags = SPSR_EL1
    str     x12, [sp, #272]         // rsp = SP_EL0
    str     xzr, [sp, #280]         // ss  = 0 (normal syscall)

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

    // Advance sp to InterruptStackFrame base ([sp + 0 .. 175]).
    add     sp, sp, #112

    // Restore ELR_EL1, SPSR_EL1, SP_EL0 from InterruptStackFrame.
    ldr     x9,  [sp, #136]         // rip -> ELR_EL1
    ldr     x10, [sp, #152]         // rflags -> SPSR_EL1
    ldr     x11, [sp, #160]         // rsp -> SP_EL0
    msr     elr_el1, x9
    msr     spsr_el1, x10
    msr     sp_el0, x11

    // x9 = kernelStackBase + 16; clear Tag = 0 before return.
    add     x9, sp, #176
    sub     x9, x9, #2, lsl #12
    add     x9, x9, #16
    str     xzr, [x9, #272]

    // Check ss == 1 (rewound syscall by Process_Arch.Rewind_Syscall_Entry).
    ldr     x10, [sp, #168]
    cmp     x10, #1
    b.eq    .L_syscall_rewound

    // Normal / IPC return: keep x0 = syscall retval, load x1..x7 from
    // InterruptStackFrame (IPC words), and restore x8..x30 intact.
    ldr     x1,  [sp, #48]          // rdi -> x1
    ldr     x2,  [sp, #40]          // rsi -> x2
    ldr     x3,  [sp, #24]          // rdx -> x3
    ldr     x4,  [sp, #56]          // r8  -> x4
    ldr     x5,  [sp, #64]          // r9  -> x5
    ldr     x6,  [sp, #72]          // r10 -> x6
    ldr     x7,  [sp, #88]          // r12 -> x7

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

.L_syscall_rewound:
    // Rewound syscall: restore ALL arguments x0..x6, x7, and x8 (from
    // interruptNumber) plus x10..x30 and x9, so EL0 re-executes svc #0 cleanly.
    ldp     x0,  x1,  [x9, #0]
    ldp     x2,  x3,  [x9, #16]
    ldp     x4,  x5,  [x9, #32]
    ldp     x6,  x7,  [x9, #48]
    ldr     x8,       [sp, #120]    // interruptNumber = Syscall_Num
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
.size syscallEntry, . - syscallEntry
.size syscallReturn, . - syscallReturn
