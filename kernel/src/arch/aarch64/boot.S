//------------------------------------------------------------------------------
// CuBitOS — AArch64 Kernel Bootstrap Entry (BSP & PSCI Secondary APs)
//
// BSP entry contract (AAPCS64, EL1h, MMU ON, DAIF masked):
//   Cold boot from cubit-boot:
//     x0 = CuBit_Boot_Info.Boot_Magic (0x4355424954423031)
//     x1 = Boot_Info_Phys (physical address of CuBit_Boot_Info.Raw_Block)
//   Hot-swap resume from hotswap_trampoline_start:
//     x0 = CuBit_Boot_Info.Hot_Swap_Magic (0x4355424954483031)
//     x1 = Capsule_Phys (physical address of CuBit_Kernel_State capsule)
//     x2 = Kernel_Phys_Delta (New_Phys_Base - 0x4020_0000, 4 KiB aligned)
//
// AP entry contract from PSCI CPU_ON (physical PC, MMU OFF, DAIF masked):
//   x0 = Context_ID (logical CPU index 1 .. MAX_SMP_CPUS - 1)
//------------------------------------------------------------------------------

.equ CUBIT_HOTSWAP_MAGIC_LO, 0x3031
.equ CUBIT_HOTSWAP_MAGIC_1,  0x5448
.equ CUBIT_HOTSWAP_MAGIC_2,  0x4249
.equ CUBIT_HOTSWAP_MAGIC_HI, 0x4355

.section .data
.balign 8

.global cubit_kernel_phys_delta
cubit_kernel_phys_delta:
    .quad   0

.global aarch64_ap_ttbr0_phys
aarch64_ap_ttbr0_phys:
    .quad   0

.global aarch64_ap_ttbr1_phys
aarch64_ap_ttbr1_phys:
    .quad   0

.global aarch64_ap_mair
aarch64_ap_mair:
    .quad   0

.global aarch64_ap_tcr
aarch64_ap_tcr:
    .quad   0

.section .bss
.balign 16
.global ap_boot_stacks
ap_boot_stacks:
    .space  (7 * 16384)

.section .text
.global start
.type start, %function

start:
    // Ensure all interrupts masked and SP_EL1 selected
    msr     daifset, #15
    msr     spsel, #1
    isb

    // Ensure EL1 FP/SIMD access enabled
    movz    x9, #0x30, lsl #16
    msr     cpacr_el1, x9
    isb

    // Check for CUBITH01 hot-swap resume vs cold boot and publish
    // cubit_kernel_phys_delta BEFORE adainit so Mem_mgr elaboration computes
    // relocated K2P/P2K addresses accurately.
    movz    x9, #CUBIT_HOTSWAP_MAGIC_LO
    movk    x9, #CUBIT_HOTSWAP_MAGIC_1, lsl #16
    movk    x9, #CUBIT_HOTSWAP_MAGIC_2, lsl #32
    movk    x9, #CUBIT_HOTSWAP_MAGIC_HI, lsl #48
    cmp     x0, x9
    b.ne    .L_cold_boot

    cbz     x1, .L_hang
    tst     x1, #7
    b.ne    .L_hang
    tst     x2, #0xFFF
    b.ne    .L_hang
    adrp    x9, cubit_kernel_phys_delta
    add     x9, x9, :lo12:cubit_kernel_phys_delta
    str     x2, [x9]
    b       .L_args_saved

.L_cold_boot:
    adrp    x9, cubit_kernel_phys_delta
    add     x9, x9, :lo12:cubit_kernel_phys_delta
    str     xzr, [x9]

.L_args_saved:
    // Preserve boot arguments in callee-saved registers across adainit
    mov     x19, x0
    mov     x20, x1

    // Set up 64 KiB 16-byte aligned bootstrap stack
    adrp    x9, boot_stack_top
    add     x9, x9, :lo12:boot_stack_top
    mov     sp, x9

    // Install EL1 exception vector table
    adrp    x9, vector_table
    add     x9, x9, :lo12:vector_table
    msr     vbar_el1, x9
    isb

    // Clear frame pointer and link register before Ada elaboration
    mov     x29, xzr
    mov     x30, xzr

    // Elaborate Ada units, then enter kmain(magic, bootInfoPhysical)
    bl      adainit

    mov     x0, x19
    mov     x1, x20
    bl      kmain

.L_hang:
    msr     daifset, #15
    wfi
    b       .L_hang

.size start, . - start

//------------------------------------------------------------------------------
// PSCI CPU_ON Secondary Core Entry (Physical address, MMU OFF)
//   x0 = Context_ID = logical CPU index (1 .. MAX_SMP_CPUS - 1)
//------------------------------------------------------------------------------
.global ap_entry
.type ap_entry, %function
ap_entry:
    msr     daifset, #15
    mov     x19, x0                 // preserve CPU index across EL drop & MMU init

    // Drop EL2 -> EL1h if firmware/PSCI started secondary CPU in EL2
    mrs     x9, CurrentEL
    lsr     x9, x9, #2
    cmp     x9, #2
    b.ne    .L_ap_el1

    mov     x9, #(1 << 31)          // HCR_EL2.RW = 1 (EL1 is AArch64)
    msr     hcr_el2, x9
    msr     hstr_el2, xzr           // do not trap CP15/sysregs from EL1
    msr     mdcr_el2, xzr           // do not trap debug/PMU from EL1
    msr     vttbr_el2, xzr          // stage-2 disabled
    mrs     x9, midr_el1
    msr     vpidr_el2, x9           // expose real MIDR_EL1 to EL1
    mrs     x9, mpidr_el1
    msr     vmpidr_el2, x9          // expose real MPIDR_EL1 to EL1
    movz    x9, #0x33FF             // CPTR_EL2 RES1 + TZ=1, TFP=0 (no FP/SVE trap)
    msr     cptr_el2, x9
    mrs     x9, id_aa64pfr0_el1
    ubfx    x9, x9, #24, #4         // GIC CPU interface sysregs present?
    cbz     x9, .L_ap_no_gic_sre_el2
    mrs     x9, S3_4_C12_C9_5       // ICC_SRE_EL2
    orr     x9, x9, #1              // SRE (bit 0)
    orr     x9, x9, #8              // Enable (bit 3)
    msr     S3_4_C12_C9_5, x9
    isb
.L_ap_no_gic_sre_el2:
    mov     x9, #3                  // CNTHCTL_EL2: EL1PCTEN | EL1PCEN
    msr     cnthctl_el2, x9
    msr     cntvoff_el2, xzr
    movz    x9, #0x0800
    movk    x9, #0x30D0, lsl #16    // SCTLR_EL1 RES1, MMU/caches off
    msr     sctlr_el1, x9
    mov     x9, #0x3C5              // SPSR_EL2: EL1h (0x5) | DAIF (0x3C0)
    msr     spsr_el2, x9
    adr     x9, .L_ap_el1
    msr     elr_el2, x9
    isb
    eret

.L_ap_el1:
    msr     daifset, #15
    msr     spsel, #1
    isb

    // Enable FP/SIMD in EL1
    movz    x9, #0x30, lsl #16
    msr     cpacr_el1, x9
    isb

    // PC-relative loads (while MMU is OFF) of BSP-published translation tables
    adrp    x9, aarch64_ap_mair
    add     x9, x9, :lo12:aarch64_ap_mair
    ldr     x9, [x9]
    msr     mair_el1, x9

    adrp    x9, aarch64_ap_tcr
    add     x9, x9, :lo12:aarch64_ap_tcr
    ldr     x9, [x9]
    msr     tcr_el1, x9

    adrp    x9, aarch64_ap_ttbr0_phys
    add     x9, x9, :lo12:aarch64_ap_ttbr0_phys
    ldr     x9, [x9]
    msr     ttbr0_el1, x9

    adrp    x9, aarch64_ap_ttbr1_phys
    add     x9, x9, :lo12:aarch64_ap_ttbr1_phys
    ldr     x9, [x9]
    msr     ttbr1_el1, x9

    dsb     ish
    isb
    tlbi    vmalle1
    dsb     ish
    isb

    // Load higher-half virtual continuation address before enabling MMU
    ldr     x10, =ap_entry_virt

    // Enable MMU + D-cache + I-cache (M | C | I + RES1 = 0x30D0_1805)
    movz    x9, #0x1805
    movk    x9, #0x30D0, lsl #16
    msr     sctlr_el1, x9
    isb
    ic      iallu
    dsb     ish
    isb

    br      x10
.size ap_entry, . - ap_entry

.global ap_entry_virt
.type ap_entry_virt, %function
ap_entry_virt:
    // Install higher-half EL1 vector table
    adrp    x9, vector_table
    add     x9, x9, :lo12:vector_table
    msr     vbar_el1, x9
    isb

    // Select per-AP 16 KiB stack: ap_boot_stacks + (cpu_num * 16384)
    adrp    x9, ap_boot_stacks
    add     x9, x9, :lo12:ap_boot_stacks
    add     x9, x9, x19, lsl #14
    mov     sp, x9

    mov     x29, xzr
    mov     x30, xzr
    mov     w0, w19
    bl      apEnter
    b       .L_hang
.size ap_entry_virt, . - ap_entry_virt

//------------------------------------------------------------------------------
// aarch64_clean_dcache_poc (addr : System.Address; len : Unsigned_64)
// Cleans & invalidates D-cache lines to PoC for [x0, x0 + x1).
//------------------------------------------------------------------------------
.global aarch64_clean_dcache_poc
.type aarch64_clean_dcache_poc, %function
aarch64_clean_dcache_poc:
    cbz     x1, 2f
    mrs     x9, ctr_el0
    ubfx    x9, x9, #16, #4
    mov     x10, #4
    lsl     x10, x10, x9            // D-cache min line size
    add     x1, x0, x1
    sub     x11, x10, #1
    bic     x0, x0, x11
1:
    dc      civac, x0
    add     x0, x0, x10
    cmp     x0, x1
    b.lo    1b
    dsb     sy
    isb
2:
    ret
.size aarch64_clean_dcache_poc, . - aarch64_clean_dcache_poc

.global aarch64_flush_icache_all
.type aarch64_flush_icache_all, %function
aarch64_flush_icache_all:
    dsb     ish
    ic      ialluis
    dsb     ish
    isb
    ret
.size aarch64_flush_icache_all, . - aarch64_flush_icache_all

//------------------------------------------------------------------------------
// Freestanding memory helpers required by GCC/GNAT on bare metal
//------------------------------------------------------------------------------

.weak memcpy
.type memcpy, %function
memcpy:
    mov     x9, x0
    cbz     x2, 2f
1:
    ldrb    w3, [x1], #1
    strb    w3, [x9], #1
    subs    x2, x2, #1
    b.ne    1b
2:
    ret
.size memcpy, . - memcpy

.weak memmove
.type memmove, %function
memmove:
    cmp     x0, x1
    b.eq    3f
    cbz     x2, 3f
    b.lo    1f
    add     x9, x1, x2
    cmp     x0, x9
    b.hs    1f
    // Overlapping backward copy
    add     x9, x0, x2
    add     x10, x1, x2
2:
    ldrb    w3, [x10, #-1]!
    strb    w3, [x9, #-1]!
    subs    x2, x2, #1
    b.ne    2b
    ret
1:
    // Non-overlapping or dst < src forward copy
    mov     x9, x0
4:
    ldrb    w3, [x1], #1
    strb    w3, [x9], #1
    subs    x2, x2, #1
    b.ne    4b
3:
    ret
.size memmove, . - memmove

.weak memset
.type memset, %function
memset:
    mov     x9, x0
    cbz     x2, 2f
1:
    strb    w1, [x9], #1
    subs    x2, x2, #1
    b.ne    1b
2:
    ret
.size memset, . - memset

.weak memcmp
.type memcmp, %function
memcmp:
    cbz     x2, 2f
1:
    ldrb    w3, [x0], #1
    ldrb    w4, [x1], #1
    subs    w5, w3, w4
    b.ne    3f
    subs    x2, x2, #1
    b.ne    1b
2:
    mov     w0, #0
    ret
3:
    mov     w0, w5
    ret
.size memcmp, . - memcmp

//------------------------------------------------------------------------------
// Stubs for shared Ada imports (Msr_Safe, 128-bit logical right shift)
//------------------------------------------------------------------------------
.global cubitWrmsrSafe
.type cubitWrmsrSafe, %function
cubitWrmsrSafe:
    mov     w0, #1
    ret
.size cubitWrmsrSafe, . - cubitWrmsrSafe

.global cubitRdmsrSafe
.type cubitRdmsrSafe, %function
cubitRdmsrSafe:
    str     xzr, [x1]
    mov     w0, #1
    ret
.size cubitRdmsrSafe, . - cubitRdmsrSafe

.global __lshrti3
.type __lshrti3, %function
__lshrti3:
    and     w2, w2, #127
    cbz     w2, 2f
    cmp     w2, #64
    b.hs    1f
    lsr     x0, x0, x2
    mov     x3, #64
    sub     x3, x3, x2
    lsl     x3, x1, x3
    orr     x0, x0, x3
    lsr     x1, x1, x2
    ret
1:
    sub     w2, w2, #64
    lsr     x0, x1, x2
    mov     x1, xzr
2:
    ret
.size __lshrti3, . - __lshrti3
