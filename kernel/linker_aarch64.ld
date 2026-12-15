/*
 * CuBit AArch64 Kernel Linker Script
 *
 * Physical RAM base:      RAM_BASE    = 0x40000000 (QEMU virt RAM)
 * Physical load address:  KERNEL_PHYS = 0x40200000
 * Higher-half base:       KERNEL_BASE = 0xFFFFFFFF80000000 (maps RAM_BASE)
 * Kernel virtual base:    0xFFFFFFFF80200000
 */
OUTPUT_FORMAT("elf64-littleaarch64")
OUTPUT_ARCH(aarch64)
ENTRY(start)

RAM_BASE    = 0x40000000;
KERNEL_PHYS = 0x40200000;
KERNEL_BASE = 0xFFFFFFFF80000000;
KERNEL_VIRT = KERNEL_BASE + (KERNEL_PHYS - RAM_BASE);
VMA_TO_LMA  = KERNEL_BASE - RAM_BASE;

SECTIONS
{
    . = KERNEL_VIRT;

    KERNEL_START_VIRT = .;

    .text : AT(KERNEL_PHYS)
    {
        stext = .;
        build-aarch64/boot.o (.text .text.*)
        *(.text .text.*)
        stext_ap = .;
        *(.text_ap_entry)
        etext_ap = .;
    }

    . = ALIGN(4K);
    etext = .;

    .rodata : AT(ADDR(.rodata) - VMA_TO_LMA)
    {
        srodata = .;
        *(.rodata .rodata.*)
        *(.data.rel.ro .data.rel.ro.*)
    }

    .note.gnu.build-id : AT(ADDR(.note.gnu.build-id) - VMA_TO_LMA)
    {
        KEEP(*(.note.gnu.build-id))
    }

    .note.cubit.hotswap : AT(ADDR(.note.cubit.hotswap) - VMA_TO_LMA) ALIGN(4) SUBALIGN(4)
    {
        KEEP(*(.note.cubit.hotswap))
    }

    . = ALIGN(4K);
    erodata = .;

    .data : AT(ADDR(.data) - VMA_TO_LMA)
    {
        sdata = .;
        *(.data .data.*)
        *(.got .got.*)
    }

    . = ALIGN(4K);
    edata = .;

    .bss : AT(ADDR(.bss) - VMA_TO_LMA)
    {
        sbss = .;
        . = ALIGN(4K);
        sboot_reclaim = .;
        *(.bss.boot_reclaim)
        . = ALIGN(4K);
        eboot_reclaim = .;
        *(COMMON)
        *(.bss .bss.*)
        . = ALIGN(16);
        boot_stack = .;
        . += 65536;
        . = ALIGN(16);
        boot_stack_top = .;
        ebss = .;
    }

    . = ALIGN(4K);
    KERNEL_END_VIRT = .;

    /DISCARD/ :
    {
        *(.eh_frame)
        *(.note.GNU-stack)
    }
}
