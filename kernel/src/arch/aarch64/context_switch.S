//------------------------------------------------------------------------------
// CuBitOS — AArch64 Context Switch & First-Dispatch Trampoline
//
// asm_switch_to (x0 = old_ctx_ptr, x1 = new_ctx):
//   Saves callee-saved registers x19..x30 + SP_EL0 in a 112-byte 16-byte-
//   aligned frame on the current stack, stores sp into *old_ctx_ptr, loads
//   sp from new_ctx, restores SP_EL0 and x19..x30, and returns.
//
// aarch64_forkret:
//   Initial return target for newly created kernel/user threads.
//   At entry, SP points directly to thr.kernelStack.interruptFrame (176 bytes,
//   16-byte aligned). Calls aarch64_process_start (Process.start), then jumps
//   to interruptReturn to eret into the thread's initial EL1h or EL0t frame.
//
// aarch64_fpu_save (x0 = saveArea) / aarch64_fpu_restore (x0 = saveArea):
//   Saves/restores NEON/FP state (q0..q31 at +0..+496, FPCR/FPSR at +512/+516)
//   into the thread's 64-byte-aligned 4096-byte FPUState area.
//------------------------------------------------------------------------------

.section .text

.global asm_switch_to
.type asm_switch_to, %function
asm_switch_to:
    sub     sp, sp, #112
    stp     x19, x20, [sp, #0]
    stp     x21, x22, [sp, #16]
    stp     x23, x24, [sp, #32]
    stp     x25, x26, [sp, #48]
    stp     x27, x28, [sp, #64]
    stp     x29, x30, [sp, #80]
    mrs     x9, sp_el0
    stp     x9, xzr, [sp, #96]

    mov     x9, sp
    str     x9, [x0]
    mov     sp, x1

    ldp     x9, x10, [sp, #96]
    msr     sp_el0, x9
    ldp     x29, x30, [sp, #80]
    ldp     x27, x28, [sp, #64]
    ldp     x25, x26, [sp, #48]
    ldp     x23, x24, [sp, #32]
    ldp     x21, x22, [sp, #16]
    ldp     x19, x20, [sp, #0]
    add     sp, sp, #112
    ret
.size asm_switch_to, . - asm_switch_to

.global aarch64_forkret
.type aarch64_forkret, %function
aarch64_forkret:
    mov     x29, xzr
    bl      aarch64_process_start
    b       interruptReturn
.size aarch64_forkret, . - aarch64_forkret

//------------------------------------------------------------------------------
// aarch64_hotswap_cont_ret
//
// Initial return target for hot-swap resumed user threads on AArch64.
// Entered from asm_switch_to with x19 = continuation Ada procedure address
// and SP pointing to thr.kernelStack.interruptFrame (176 bytes).
//------------------------------------------------------------------------------
.global aarch64_hotswap_cont_ret
.type aarch64_hotswap_cont_ret, %function
aarch64_hotswap_cont_ret:
    mov     x29, xzr
    blr     x19
    b       interruptReturn
.size aarch64_hotswap_cont_ret, . - aarch64_hotswap_cont_ret

.global aarch64_fpu_save
.type aarch64_fpu_save, %function
aarch64_fpu_save:
    stp     q0,  q1,  [x0, #0]
    stp     q2,  q3,  [x0, #32]
    stp     q4,  q5,  [x0, #64]
    stp     q6,  q7,  [x0, #96]
    stp     q8,  q9,  [x0, #128]
    stp     q10, q11, [x0, #160]
    stp     q12, q13, [x0, #192]
    stp     q14, q15, [x0, #224]
    stp     q16, q17, [x0, #256]
    stp     q18, q19, [x0, #288]
    stp     q20, q21, [x0, #320]
    stp     q22, q23, [x0, #352]
    stp     q24, q25, [x0, #384]
    stp     q26, q27, [x0, #416]
    stp     q28, q29, [x0, #448]
    stp     q30, q31, [x0, #480]
    mrs     x1, fpcr
    mrs     x2, fpsr
    str     w1, [x0, #512]
    str     w2, [x0, #516]
    ret
.size aarch64_fpu_save, . - aarch64_fpu_save

.global aarch64_fpu_restore
.type aarch64_fpu_restore, %function
aarch64_fpu_restore:
    ldp     q0,  q1,  [x0, #0]
    ldp     q2,  q3,  [x0, #32]
    ldp     q4,  q5,  [x0, #64]
    ldp     q6,  q7,  [x0, #96]
    ldp     q8,  q9,  [x0, #128]
    ldp     q10, q11, [x0, #160]
    ldp     q12, q13, [x0, #192]
    ldp     q14, q15, [x0, #224]
    ldp     q16, q17, [x0, #256]
    ldp     q18, q19, [x0, #288]
    ldp     q20, q21, [x0, #320]
    ldp     q22, q23, [x0, #352]
    ldp     q24, q25, [x0, #384]
    ldp     q26, q27, [x0, #416]
    ldp     q28, q29, [x0, #448]
    ldp     q30, q31, [x0, #480]
    ldr     w1, [x0, #512]
    ldr     w2, [x0, #516]
    msr     fpcr, x1
    msr     fpsr, x2
    ret
.size aarch64_fpu_restore, . - aarch64_fpu_restore
