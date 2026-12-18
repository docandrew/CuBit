/*------------------------------------------------------------------------------
 * CuBit UEFI Bootloader (cubit-boot)
 * Copyright (C) 2026 Jon Andrew
 *
 * AArch64 handoff trampoline (copied into an executable EfiLoaderCode page):
 *   x0 = Tramp_Code (EfiLoaderCode, >= 0x4100_0000, executable)
 *   x1 = Tramp_Data (EfiLoaderData, >= 0x4100_0000, RW)
 *
 * Tramp_Data layout (base = x1 / x19):
 *   +0x000 : Entry_Virt      (u64) higher-half kernel ELF entry (0xFFFF_FFFF_8020_xxxx)
 *   +0x008 : Boot_Magic      (u64) CuBit_Boot_Info.Boot_Magic ("CUBITB01")
 *   +0x010 : Boot_Info_Phys  (u64) physical address of CuBit_Boot_Info.Raw_Block
 *   +0x018 : Boot_Info_Bytes (u64) byte size of CuBit_Boot_Info.Raw_Block
 *   +0x020 : TTBR0_Phys      (u64) physical address of TTBR0_EL1 L0 page
 *   +0x028 : TTBR1_Phys      (u64) physical address of TTBR1_EL1 L0 page
 *   +0x030 : PT_Bytes        (u64) byte size of bootstrap page tables (5 * 4096)
 *   +0x038 : MAIR_EL1        (u64) 0x0000_0000_0000_FF00
 *   +0x040 : TCR_EL1         (u64) base TCR_EL1 (IPS populated from PARange)
 *   +0x048 : Segment_Count   (u64, 1..8)
 *   +0x050 : Segments[8], each 32 bytes (Src_Phys, Dst_Phys, File_Size, Mem_Size)
 *   +0xFF0 : temporary trampoline stack top
 *----------------------------------------------------------------------------*/

.section .text, "ax", %progbits

.global jump_to_trampoline
.type jump_to_trampoline, %function
jump_to_trampoline:
    /* AAPCS64: x0 = Tramp_Code, x1 = Tramp_Data */
    br  x0

.balign 16
.global trampoline_start
.global trampoline_end

trampoline_start:
    msr daifset, #15            /* mask D, A, I, F */
    mov x19, x1                 /* x19 = Tramp_Data physical base */
    add sp, x19, #0xFF0         /* temporary stack in Tramp_Data */

    /* Compute D-cache line size in x20 = 4 << CTR_EL0.DminLine[19:16] */
    mrs  x9, ctr_el0
    ubfx x9, x9, #16, #4
    mov  x20, #4
    lsl  x20, x20, x9

    /* 1. Relocate all staged ELF PT_LOAD segments into their physical targets
     *    and clean D-cache to PoC so segments survive MMU disable / EL drop. */
    ldr  x11, [x19, #0x048]     /* x11 = Segment_Count */
    add  x12, x19, #0x050       /* x12 = &Segments[0] */

.L_seg_loop:
    cbz  x11, .L_seg_done
    ldr  x0, [x12, #0x00]       /* Src_Phys */
    ldr  x1, [x12, #0x08]       /* Dst_Phys */
    ldr  x2, [x12, #0x10]       /* File_Size */
    ldr  x3, [x12, #0x18]       /* Mem_Size */
    mov  x13, x1                /* save Dst_Phys for cache clean */
    mov  x14, x3                /* save Mem_Size for cache clean */
    sub  x4, x3, x2             /* BSS bytes = Mem_Size - File_Size */

    /* Copy File_Size bytes (8-byte fast path when aligned) */
    cbz  x2, .L_copy_done
    orr  x5, x0, x1
    tst  x5, #7
    b.ne .L_copy_byte
.L_copy_qword:
    cmp  x2, #8
    b.lo .L_copy_byte
    ldr  x6, [x0], #8
    str  x6, [x1], #8
    sub  x2, x2, #8
    b    .L_copy_qword
.L_copy_byte:
    cbz  x2, .L_copy_done
    ldrb w6, [x0], #1
    strb w6, [x1], #1
    sub  x2, x2, #1
    b    .L_copy_byte
.L_copy_done:

    /* Zero Mem_Size - File_Size bytes */
    cbz  x4, .L_zero_done
    tst  x1, #7
    b.ne .L_zero_byte
.L_zero_qword:
    cmp  x4, #8
    b.lo .L_zero_byte
    str  xzr, [x1], #8
    sub  x4, x4, #8
    b    .L_zero_qword
.L_zero_byte:
    cbz  x4, .L_zero_done
    strb wzr, [x1], #1
    sub  x4, x4, #1
    b    .L_zero_byte
.L_zero_done:

    mov  x0, x13
    mov  x1, x14
    bl   .L_clean_dcache_poc

    add  x12, x12, #32
    sub  x11, x11, #1
    b    .L_seg_loop

.L_seg_done:
    /* Clean Boot_Info, bootstrap page tables, Tramp_Data, and Tramp_Code to PoC
     * so EL1 fetches from DRAM (with MMU/caches off) see our copied trampoline. */
    ldr  x0, [x19, #0x010]
    ldr  x1, [x19, #0x018]
    bl   .L_clean_dcache_poc

    ldr  x0, [x19, #0x020]
    ldr  x1, [x19, #0x030]
    bl   .L_clean_dcache_poc

    mov  x0, x19
    mov  x1, #4096
    bl   .L_clean_dcache_poc

    adr  x0, trampoline_start
    mov  x1, #4096
    bl   .L_clean_dcache_poc

    dsb  sy
    ic   iallu
    dsb  sy
    isb

    /* 2. Drop EL2 -> EL1h if UEFI left us in EL2; otherwise ensure MMU/caches
     *    from UEFI EL1 are cleanly disabled before swapping TTBR0/TTBR1. */
    mrs  x9, CurrentEL
    lsr  x9, x9, #2
    cmp  x9, #2
    b.ne .L_check_el1_mmu

    mov  x9, #(1 << 31)         /* HCR_EL2.RW = 1 (EL1 is AArch64) */
    msr  hcr_el2, x9
    msr  hstr_el2, xzr          /* do not trap CP15/sysregs from EL1 */
    msr  mdcr_el2, xzr          /* do not trap debug/PMU from EL1 */
    msr  vttbr_el2, xzr         /* stage-2 disabled */
    mrs  x9, midr_el1
    msr  vpidr_el2, x9          /* expose real MIDR_EL1 to EL1 */
    mrs  x9, mpidr_el1
    msr  vmpidr_el2, x9         /* expose real MPIDR_EL1 to EL1 */
    movz x9, #0x33FF            /* CPTR_EL2 RES1 + TZ=1, TFP=0 (no FP/SVE trap) */
    msr  cptr_el2, x9
    mrs  x9, id_aa64pfr0_el1
    ubfx x9, x9, #24, #4        /* GIC CPU interface system registers present? */
    cbz  x9, .L_no_gic_sre_el2
    mrs  x9, S3_4_C12_C9_5      /* ICC_SRE_EL2 */
    orr  x9, x9, #1             /* SRE (bit 0) */
    orr  x9, x9, #8             /* Enable (bit 3) */
    msr  S3_4_C12_C9_5, x9
    isb
.L_no_gic_sre_el2:
    mov  x9, #3                 /* CNTHCTL_EL2: EL1PCTEN | EL1PCEN */
    msr  cnthctl_el2, x9
    msr  cntvoff_el2, xzr       /* CNTVOFF_EL2 = 0 */
    movz x9, #0x0800
    movk x9, #0x30D0, lsl #16   /* SCTLR_EL1 RES1, M=0 C=0 I=0 */
    msr  sctlr_el1, x9
    mov  x9, #0x3C5             /* SPSR_EL2: EL1h (0x5) | DAIF (0x3C0) */
    msr  spsr_el2, x9
    adr  x9, .L_el1_ready
    msr  elr_el2, x9
    isb
    eret

.L_check_el1_mmu:
    mrs  x9, sctlr_el1
    movz x10, #0x1005           /* M (0) | C (2) | I (12) */
    tst  x9, x10
    b.eq .L_el1_ready
    bic  x9, x9, x10
    msr  sctlr_el1, x9
    isb
    tlbi vmalle1
    dsb  sy
    isb

.L_el1_ready:
    add  sp, x19, #0xFF0        /* restore stack on SP_EL1 */

    /* 3. Configure EL1 FP/SIMD access + VMSAv8-64 translation registers */
    movz x9, #0x30, lsl #16     /* CPACR_EL1.FPEN = 0b11 (bits [21:20]) */
    msr  cpacr_el1, x9
    isb

    ldr  x9, [x19, #0x038]      /* MAIR_EL1 */
    msr  mair_el1, x9

    ldr  x9, [x19, #0x040]      /* TCR_EL1 base */
    mrs  x10, id_aa64mmfr0_el1
    and  x10, x10, #0xF         /* PARange [3:0] */
    cmp  x10, #5
    b.le 1f
    mov  x10, #5                /* cap IPS at 48-bit (0b101) */
1:
    bfi  x9, x10, #32, #3
    msr  tcr_el1, x9

    ldr  x9, [x19, #0x020]      /* TTBR0_EL1 */
    msr  ttbr0_el1, x9
    ldr  x9, [x19, #0x028]      /* TTBR1_EL1 */
    msr  ttbr1_el1, x9

    dsb  ish
    isb
    tlbi vmalle1
    dsb  ish
    isb

    /* 4. Enable EL1 MMU + D-cache + I-cache (M | C | I + RES1 = 0x30D0_1805) */
    movz x9, #0x1805
    movk x9, #0x30D0, lsl #16
    msr  sctlr_el1, x9
    isb
    ic   iallu
    dsb  ish
    isb

    /* 5. Enter higher-half AArch64 kernel (AAPCS64):
     *      x0 = CuBit_Boot_Info.Boot_Magic
     *      x1 = Boot_Info_Phys
     */
    ldr  x0, [x19, #0x008]
    ldr  x1, [x19, #0x010]
    ldr  x2, [x19, #0x000]
    br   x2

/* Helper: clean & invalidate D-cache to PoC for [x0, x0 + x1).
 * Expects x20 = D-cache line size. Clobbers x0, x1, x2. */
.L_clean_dcache_poc:
    cbz  x1, 2f
    add  x1, x0, x1
    sub  x2, x20, #1
    bic  x0, x0, x2
1:
    dc   civac, x0
    add  x0, x0, x20
    cmp  x0, x1
    b.lo 1b
2:
    ret

trampoline_end:

.section .note.GNU-stack, "", %progbits
