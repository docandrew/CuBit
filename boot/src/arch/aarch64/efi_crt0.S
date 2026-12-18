/*------------------------------------------------------------------------------
 * CuBit UEFI Bootloader (cubit-boot)
 * Copyright (C) 2026 Jon Andrew
 *
 * AArch64 UEFI CRT0 entry, AAPCS64 protocol call trampolines, PL011 UART
 * serial output, cache maintenance, freestanding memory helpers, and embedded
 * Ed25519 trust anchor slots.
 *----------------------------------------------------------------------------*/

.section .bss
.balign 16
boot_stack_bottom:
    .space 262144           /* 256 KiB private stack (some UEFI firmwares have small stacks) */
boot_stack_top:

.section .text.entry, "ax", %progbits
.global efi_entry
.type efi_entry, %function
.extern adainit
.extern cubit_boot_main

efi_entry:
    /* UEFI AArch64 enters in AAPCS64:
     *   x0 = EFI_HANDLE ImageHandle
     *   x1 = EFI_SYSTEM_TABLE *SystemTable
     */
    stp x29, x30, [sp, #-48]!
    mov x29, sp
    stp x19, x20, [sp, #16]
    str x21, [sp, #32]

    mov x19, x0             /* preserve ImageHandle across adainit */
    mov x20, x1             /* preserve SystemTable across adainit */
    mov x21, sp             /* preserve firmware SP */

    adrp x9, boot_stack_top
    add  x9, x9, :lo12:boot_stack_top
    mov  sp, x9
    mov  x29, xzr

    bl  adainit

    mov x0, x19             /* arg1 = ImageHandle */
    mov x1, x20             /* arg2 = SystemTable */
    bl  cubit_boot_main

    mov sp, x21             /* restore firmware SP */
    ldr x21, [sp, #32]
    ldp x19, x20, [sp, #16]
    ldp x29, x30, [sp], #48
    ret

.section .text, "ax", %progbits

/*------------------------------------------------------------------------------
 * UEFI protocol call trampolines (AAPCS64 -> AAPCS64)
 *   x0 = Target function pointer
 *   x1..x6 = A1..A6
 *----------------------------------------------------------------------------*/
.global efi_call1
.type efi_call1, %function
efi_call1:
    mov x9, x0
    mov x0, x1
    br  x9

.global efi_call2
.type efi_call2, %function
efi_call2:
    mov x9, x0
    mov x0, x1
    mov x1, x2
    br  x9

.global efi_call3
.type efi_call3, %function
efi_call3:
    mov x9, x0
    mov x0, x1
    mov x1, x2
    mov x2, x3
    br  x9

.global efi_call4
.type efi_call4, %function
efi_call4:
    mov x9, x0
    mov x0, x1
    mov x1, x2
    mov x2, x3
    mov x3, x4
    br  x9

.global efi_call5
.type efi_call5, %function
efi_call5:
    mov x9, x0
    mov x0, x1
    mov x1, x2
    mov x2, x3
    mov x3, x4
    mov x4, x5
    br  x9

.global efi_call6
.type efi_call6, %function
efi_call6:
    mov x9, x0
    mov x0, x1
    mov x1, x2
    mov x2, x3
    mov x3, x4
    mov x4, x5
    mov x5, x6
    br  x9

/*------------------------------------------------------------------------------
 * Runtime-configured PL011 / SBSA UART output for serial logging when GOP owns
 * the display. Base address is populated from ACPI SPCR (0 = disabled, safe
 * no-op on platforms where 0x0900_0000 is DRAM, e.g. Raspberry Pi 5).
 * Waits while UARTFR.TXFF (bit 5, +0x18) is set, then writes byte to UARTDR.
 *----------------------------------------------------------------------------*/
.section .data, "aw", %progbits
.balign 8
.global cubit_boot_pl011_base
cubit_boot_pl011_base:
    .quad 0

.section .text, "ax", %progbits
.global serial_putc
.type serial_putc, %function
serial_putc:
    adrp x1, cubit_boot_pl011_base
    add  x1, x1, :lo12:cubit_boot_pl011_base
    ldr  x1, [x1]
    cbz  x1, 3f                 /* UART disabled until discovered via ACPI SPCR */
    movz w3, #0x0001, lsl #16   /* 65536 poll iterations */
1:
    ldr  w2, [x1, #0x18]        /* UARTFR */
    tst  w2, #0x20              /* TXFF */
    b.eq 2f
    subs w3, w3, #1
    b.ne 1b
    ret
2:
    and  w0, w0, #0xFF
    str  w0, [x1, #0x00]        /* UARTDR */
3:
    ret

/*------------------------------------------------------------------------------
 * I/D-cache maintenance for relocated executable trampoline page:
 *   x0 = Base address, x1 = Length in bytes
 *----------------------------------------------------------------------------*/
.global flush_icache_range
.type flush_icache_range, %function
flush_icache_range:
    cbz  x1, 3f
    mrs  x2, ctr_el0
    ubfx x3, x2, #16, #4
    mov  x4, #4
    lsl  x4, x4, x3             /* D-cache line size */
    and  x3, x2, #0xF
    mov  x5, #4
    lsl  x5, x5, x3             /* I-cache line size */
    add  x6, x0, x1             /* end */
    sub  x7, x4, #1
    bic  x7, x0, x7             /* align down */
1:
    dc   civac, x7
    add  x7, x7, x4
    cmp  x7, x6
    b.lo 1b
    dsb  ish

    sub  x7, x5, #1
    bic  x7, x0, x7
2:
    ic   ivau, x7
    add  x7, x7, x5
    cmp  x7, x6
    b.lo 2b
    dsb  ish
    isb
3:
    ret

/*------------------------------------------------------------------------------
 * Minimal freestanding memory routines (AAPCS64) for GCC/GNAT -O2
 *----------------------------------------------------------------------------*/
.global memcpy
.type memcpy, %function
memcpy:
    mov  x3, x0
    cbz  x2, 2f
1:
    ldrb w4, [x1], #1
    strb w4, [x3], #1
    subs x2, x2, #1
    b.ne 1b
2:
    ret

.global memmove
.type memmove, %function
memmove:
    cbz  x2, 4f
    cmp  x0, x1
    b.eq 4f
    b.hi 2f
    mov  x3, x0
1:
    ldrb w4, [x1], #1
    strb w4, [x3], #1
    subs x2, x2, #1
    b.ne 1b
    ret
2:
    add  x3, x0, x2
    add  x1, x1, x2
3:
    ldrb w4, [x1, #-1]!
    strb w4, [x3, #-1]!
    subs x2, x2, #1
    b.ne 3b
4:
    ret

.global memset
.type memset, %function
memset:
    mov  x3, x0
    cbz  x2, 2f
    and  w1, w1, #0xFF
1:
    strb w1, [x3], #1
    subs x2, x2, #1
    b.ne 1b
2:
    ret

.global memcmp
.type memcmp, %function
memcmp:
    cbz  x2, 3f
1:
    ldrb w3, [x0], #1
    ldrb w4, [x1], #1
    subs w5, w3, w4
    b.ne 2f
    subs x2, x2, #1
    b.ne 1b
3:
    mov  w0, #0
    ret
2:
    mov  w0, w5
    ret

/*------------------------------------------------------------------------------
 * Authenticode-protected embedded Ed25519 Boot Trust Anchor slots (BOOT-001).
 * Identical binary layout to efi_crt0.asm.
 *----------------------------------------------------------------------------*/
.section .rodata, "a", %progbits
.balign 8
.global cubit_boot_embedded_anchor
cubit_boot_embedded_anchor:
    .ascii "CBANCH01"           /* +0x00: 8-byte leading magic */
    .hword 1                    /* +0x08: Version = 1 */
    .hword 0                    /* +0x0A: Algorithm (0=none, 1=Ed25519) */
    .hword 0                    /* +0x0C: Key_Bytes (0 or 32) */
    .hword 0                    /* +0x0E: Flags (bit 0 = Enrolled) */
    .quad  0                    /* +0x10: Key_ID */
    .zero  32                   /* +0x18: Ed25519 public key (32 bytes) */
    .ascii "ENDANCH1"           /* +0x38: 8-byte trailing sentinel */

.balign 8
.global cubit_boot_next_anchor
cubit_boot_next_anchor:
    .ascii "CBANCH02"           /* +0x00: 8-byte leading magic */
    .hword 1                    /* +0x08: Version = 1 */
    .hword 0                    /* +0x0A: Algorithm (0=none, 1=Ed25519) */
    .hword 0                    /* +0x0C: Key_Bytes (0 or 32) */
    .hword 0                    /* +0x0E: Flags (bit 0 = Enrolled) */
    .quad  0                    /* +0x10: Key_ID */
    .zero  32                   /* +0x18: Ed25519 rotation public key */
    .ascii "ENDANCH2"           /* +0x38: 8-byte trailing sentinel */

.section .note.GNU-stack, "", %progbits
