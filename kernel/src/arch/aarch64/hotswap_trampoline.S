//------------------------------------------------------------------------------
// CuBitOS — AArch64 W^X Identity-Mapped Kernel Hot-Swap Cutover,
// Layer-1 Abort-Back, and SMP AP Rendezvous Trampoline
//
// Copied at runtime into a dedicated RX physical page (Tramp_Code_Phys)
// identity-mapped in a temporary W^X TTBR0_EL1 hierarchy (Tramp_TTBR0_Phys),
// paired with an identity-mapped RW NX data page (Tramp_Data_Phys).
// Keeping the trampoline identity-mapped in TTBR0_EL1 lets TTBR1_EL1 swap
// cleanly between Kernel A, Kernel B's transition page table, and Kernel B's
// final W^X kernelP4 without break-before-make conflicts on the executing PC.
//
// Tramp_Data layout (base = x0 / x19 = Tramp_Data_Phys, or LINEAR_BASE + Phys):
//   +0x000 : New_TTBR1             (u64) transition TTBR1_EL1 physical address
//   +0x008 : New_Entry_Virt        (u64) new kernel higher-half start VA
//   +0x010 : Handoff_Magic         (u64) "CUBITH01" (0x4355424954483031)
//   +0x018 : Capsule_Phys          (u64) CuBit_Kernel_State physical address
//   +0x020 : Kernel_Phys_Delta     (u64) New_Phys_Base - KERNEL_PHYS (0x40200000)
//   +0x028 : Old_TTBR1             (u64) old kernelRoot physical address (Layer 1)
//   +0x030 : Old_Abort_PC          (u64) old kernel abort-back landing VA
//   +0x038 : Old_Abort_SP          (u64) old kernel saved SP_EL1
//   +0x040 : Old_VBAR_EL1          (u64) old kernel VBAR_EL1
//   +0x048 : Old_TTBR0_EL1         (u64) old TTBR0_EL1
//   +0x050 : Old_TPIDR_EL1         (u64) old PerCPUData TPIDR_EL1
//   +0x058 : Old_CPACR_EL1         (u64) old CPACR_EL1
//   +0x068 : New_Kernel_P4_Phys    (u64) final new kernelP4 (AP rendezvous)
//   +0x070 : AP_Resume_Entry_Virt  (u64) hotswap_ap_resume_stub (AP rendezvous)
//   +0x078 : AP_Release_Epoch      (u64) 0=wait, 1=switch to new, 2=abort back
//   +0x0B0 : AP_Arrived_Mask       (u64) atomic bitmask of parked APs
//   +0x0B8 : AP_Resumed_Mask       (u64) atomic bitmask of resumed APs in Kernel B
//   +0x0C0 : Tramp_TTBR0_Phys      (u64) identity-mapped W^X TTBR0_EL1 root
//   +0x400..+0xC00 : per-AP 32-byte micro-stacks during AP cutover
//   +0xFF0 : BSP temporary trampoline stack top
//------------------------------------------------------------------------------

.section .text

.global hotswap_trampoline_start
.global hotswap_trampoline_abort
.global hotswap_trampoline_ap_park
.global hotswap_trampoline_end
.global hotswap_invoke_and_catch
.global hotswap_call_abort
.global hotswap_call_ap_park
.global hotswap_ap_resume_stub
.global hotswap_mark_ap_resumed

//==============================================================================
// Old-kernel call wrapper (lives in normal kernel .text, NOT copied to tramp):
//   x0 = Tramp_Code_Phys (identity-mapped RX in Tramp_TTBR0_Phys)
//   x1 = Tramp_Data_Phys (identity-mapped RW NX in Tramp_TTBR0_Phys)
//   x2 = Tramp_TTBR0_Phys
//   x3 = Tramp_Data_Linear (LINEAR_BASE + Tramp_Data_Phys)
//==============================================================================
.balign 16
.type hotswap_invoke_and_catch, %function
hotswap_invoke_and_catch:
    mrs     x9, daif
    msr     daifset, #15
    sub     sp, sp, #112
    stp     x19, x20, [sp, #0]
    stp     x21, x22, [sp, #16]
    stp     x23, x24, [sp, #32]
    stp     x25, x26, [sp, #48]
    stp     x27, x28, [sp, #64]
    stp     x29, x30, [sp, #80]
    str     x9,       [sp, #96]

    // Save old kernel EL1 state into Tramp_Data for Layer-1 abort-back.
    mrs     x9, ttbr1_el1
    str     x9, [x3, #0x028]
    adr     x9, .L_abort_landed
    str     x9, [x3, #0x030]
    mov     x9, sp
    str     x9, [x3, #0x038]
    mrs     x9, vbar_el1
    str     x9, [x3, #0x040]
    mrs     x9, ttbr0_el1
    str     x9, [x3, #0x048]
    mrs     x9, tpidr_el1
    str     x9, [x3, #0x050]
    mrs     x9, cpacr_el1
    str     x9, [x3, #0x058]

    // Switch TTBR0_EL1 to the W^X identity-mapped trampoline page table.
    // TTBR1_EL1 still maps Kernel A .text here.
    dsb     ishst
    msr     ttbr0_el1, x2
    isb
    tlbi    vmalle1
    dsb     ish
    isb

    mov     x9, x0                  // Tramp_Code_Phys
    mov     x0, x1                  // arg0 = Tramp_Data_Phys
    br      x9

.L_abort_landed:
    // Returned from Kernel B Phase-A abort-back with Old_TTBR1/VBAR/TPIDR/SP.
    // x0 holds Old_TTBR0_EL1; restore it now that we are back in TTBR1_EL1.
    dsb     ishst
    msr     ttbr0_el1, x0
    isb
    tlbi    vmalle1
    dsb     ish
    isb

    ldr     x9,       [sp, #96]     // saved DAIF
    ldp     x29, x30, [sp, #80]
    ldp     x27, x28, [sp, #64]
    ldp     x25, x26, [sp, #48]
    ldp     x23, x24, [sp, #32]
    ldp     x21, x22, [sp, #16]
    ldp     x19, x20, [sp, #0]
    add     sp, sp, #112
    msr     daif, x9
    isb
    ret
.size hotswap_invoke_and_catch, . - hotswap_invoke_and_catch

//==============================================================================
// New-kernel Phase-A abort-back helper (lives in new kernel .text):
//   x0 = Tramp_Abort_Phys (Tramp_Code_Phys + abort_offset)
//   x1 = Tramp_Data_Phys
//   x2 = Tramp_TTBR0_Phys
//==============================================================================
.balign 16
.type hotswap_call_abort, %function
hotswap_call_abort:
    msr     daifset, #15
    dsb     ishst
    msr     ttbr0_el1, x2
    isb
    tlbi    vmalle1
    dsb     ish
    isb

    mov     x9, x0
    mov     x0, x1
    br      x9
.size hotswap_call_abort, . - hotswap_call_abort

//==============================================================================
// Old-kernel AP park helper (lives in old kernel .text):
//   x0 = AP_Park_Phys (Tramp_Code_Phys + ap_park_offset)
//   x1 = Tramp_Data_Phys
//   x2 = cpuNum (1..MAX_SMP_CPUS-1)
//==============================================================================
.balign 16
.type hotswap_call_ap_park, %function
hotswap_call_ap_park:
    sub     sp, sp, #112
    stp     x19, x20, [sp, #0]
    stp     x21, x22, [sp, #16]
    stp     x23, x24, [sp, #32]
    stp     x25, x26, [sp, #48]
    stp     x27, x28, [sp, #64]
    stp     x29, x30, [sp, #80]
    mrs     x9, ttbr0_el1
    str     x9,       [sp, #96]

    // Read Tramp_TTBR0_Phys via LINEAR_BASE + Tramp_Data_Phys + 0x0C0.
    movz    x9, #0x8000, lsl #32
    movk    x9, #0xFFFF, lsl #48
    add     x9, x9, x1
    ldr     x10, [x9, #0x0C0]

    dsb     ishst
    msr     ttbr0_el1, x10
    isb
    tlbi    vmalle1
    dsb     ish
    isb

    mov     x9, x0                  // AP_Park_Phys
    mov     x0, x1                  // arg0 = Tramp_Data_Phys
    mov     x1, x2                  // arg1 = cpuNum
    blr     x9

    // Only reached if BSP signaled AP_Release_Epoch = 2 (Layer-1 abort-back).
    ldr     x9, [sp, #96]
    dsb     ishst
    msr     ttbr0_el1, x9
    isb
    tlbi    vmalle1
    dsb     ish
    isb

    ldp     x29, x30, [sp, #80]
    ldp     x27, x28, [sp, #64]
    ldp     x25, x26, [sp, #48]
    ldp     x23, x24, [sp, #32]
    ldp     x21, x22, [sp, #16]
    ldp     x19, x20, [sp, #0]
    add     sp, sp, #112
    ret
.size hotswap_call_ap_park, . - hotswap_call_ap_park

//==============================================================================
// New-kernel AP resume entry stub (lives in new kernel .text):
//   x0 = cpuNum (1..MAX_SMP_CPUS-1)
//   x1 = Tramp_Data_Phys
//==============================================================================
.balign 16
.type hotswap_ap_resume_stub, %function
hotswap_ap_resume_stub:
    msr     daifset, #15
    msr     spsel, #1
    isb

    movz    x9, #0x30, lsl #16
    msr     cpacr_el1, x9
    isb

    adrp    x9, vector_table
    add     x9, x9, :lo12:vector_table
    msr     vbar_el1, x9
    isb

    adrp    x9, ap_boot_stacks
    add     x9, x9, :lo12:ap_boot_stacks
    add     x9, x9, x0, lsl #14
    mov     sp, x9

    mov     x29, xzr
    mov     x30, xzr
    bl      apHotSwapResume

.L_ap_hang:
    msr     daifset, #15
    wfi
    b       .L_ap_hang
.size hotswap_ap_resume_stub, . - hotswap_ap_resume_stub

//==============================================================================
// New-kernel AP resumed-mask atomic bit set helper (lives in kernel .text):
//   x0 = Tramp_Data_Linear (LINEAR_BASE + Tramp_Data_Phys)
//   x1 = cpuNum (1..63)
//==============================================================================
.balign 16
.type hotswap_mark_ap_resumed, %function
hotswap_mark_ap_resumed:
    add     x9, x0, #0x0B8
    mov     x10, #1
    lsl     x10, x10, x1
1:
    ldaxr   x11, [x9]
    orr     x11, x11, x10
    stlxr   w12, x11, [x9]
    cbnz    w12, 1b
    ret
.size hotswap_mark_ap_resumed, . - hotswap_mark_ap_resumed

//==============================================================================
// Copied W^X Trampoline Code Page (RX identity-mapped in Tramp_TTBR0_Phys)
//==============================================================================
.balign 16
hotswap_trampoline_start:
    msr     daifset, #15
    msr     spsel, #1
    isb

    mov     x19, x0                 // x19 = Tramp_Data_Phys
    add     sp, x19, #0xFF0         // private trampoline stack

    // Swap TTBR1_EL1 onto Kernel B's transition page table.
    ldr     x9, [x19, #0x000]       // New_TTBR1
    dsb     ishst
    msr     ttbr1_el1, x9
    isb
    tlbi    vmalle1is
    dsb     ish
    isb
    ic      iallu
    dsb     ish
    isb

    // Jump directly to Kernel B's higher-half entry (boot.S:start):
    //   x0 = CUBIT_HOTSWAP_MAGIC ("CUBITH01")
    //   x1 = Capsule_Phys
    //   x2 = Kernel_Phys_Delta
    ldr     x0, [x19, #0x010]
    ldr     x1, [x19, #0x018]
    ldr     x2, [x19, #0x020]
    ldr     x9, [x19, #0x008]
    br      x9

//==============================================================================
// Layer-1 Pre-Resume Abort-Back Entry (inside RX Tramp_Code page)
//   x0 = Tramp_Data_Phys
//==============================================================================
.balign 16
hotswap_trampoline_abort:
    msr     daifset, #15
    msr     spsel, #1
    isb

    mov     x19, x0
    add     sp, x19, #0xFF0

    // Restore Kernel A's TTBR1_EL1.
    ldr     x9, [x19, #0x028]       // Old_TTBR1
    dsb     ishst
    msr     ttbr1_el1, x9
    isb
    tlbi    vmalle1is
    dsb     ish
    isb
    ic      iallu
    dsb     ish
    isb

    // Restore Kernel A's VBAR_EL1, TPIDR_EL1, CPACR_EL1, and saved SP_EL1,
    // pass Old_TTBR0_EL1 in x0, and branch back into .L_abort_landed.
    ldr     x9, [x19, #0x040]
    msr     vbar_el1, x9
    ldr     x9, [x19, #0x050]
    msr     tpidr_el1, x9
    ldr     x9, [x19, #0x058]
    msr     cpacr_el1, x9
    isb

    ldr     x0, [x19, #0x048]       // Old_TTBR0_EL1 (restored inside TTBR1)
    ldr     x9, [x19, #0x038]       // Old_Abort_SP
    mov     sp, x9
    ldr     x9, [x19, #0x030]       // Old_Abort_PC
    br      x9

//==============================================================================
// SMP AP Rendezvous Entry (inside RX Tramp_Code page)
//   x0 = Tramp_Data_Phys
//   x1 = cpuNum (1..63)
//==============================================================================
.balign 16
hotswap_trampoline_ap_park:
    msr     daifset, #15
    sub     sp, sp, #32
    stp     x19, x20, [sp, #0]
    str     x30,      [sp, #16]

    mov     x19, x0                 // x19 = Tramp_Data_Phys
    mov     x20, x1                 // x20 = cpuNum

    // Signal BSP that this AP is safely parked inside the W^X trampoline.
    add     x9, x19, #0x0B0
    mov     x10, #1
    lsl     x10, x10, x20
1:
    ldaxr   x11, [x9]
    orr     x11, x11, x10
    stlxr   w12, x11, [x9]
    cbnz    w12, 1b

.L_ap_wait:
    yield
    add     x9, x19, #0x078
    ldar    x10, [x9]
    cbz     x10, .L_ap_wait

    cmp     x10, #1
    b.eq    .L_ap_forward

    // Epoch = 2: Layer-1 abort-back -> clear arrival bit & return to Kernel A.
    add     x9, x19, #0x0B0
    mov     x10, #1
    lsl     x10, x10, x20
2:
    ldaxr   x11, [x9]
    bic     x11, x11, x10
    stlxr   w12, x11, [x9]
    cbnz    w12, 2b

    ldr     x30,      [sp, #16]
    ldp     x19, x20, [sp, #0]
    add     sp, sp, #32
    ret

.L_ap_forward:
    // Forward cutover into Kernel B using a private 32-byte micro-stack.
    add     x9, x19, #0x420
    add     x9, x9, x20, lsl #5
    mov     sp, x9

    ldr     x9, [x19, #0x068]       // New_Kernel_P4_Phys (Kernel B TTBR1_EL1)
    dsb     ishst
    msr     ttbr1_el1, x9
    isb
    tlbi    vmalle1
    dsb     ish
    isb
    ic      iallu
    dsb     ish
    isb

    mov     x0, x20                 // arg0 = cpuNum
    mov     x1, x19                 // arg1 = Tramp_Data_Phys
    ldr     x9, [x19, #0x070]       // AP_Resume_Entry_Virt
    br      x9

hotswap_trampoline_end:
