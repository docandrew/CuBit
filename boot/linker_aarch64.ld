/* CuBit UEFI AArch64 bootloader linker script (PIE ELF64 -> ELF2PE -> PE32+ EFI_APPLICATION) */
OUTPUT_FORMAT("elf64-littleaarch64")
OUTPUT_ARCH(aarch64)
ENTRY(efi_entry)

PHDRS
{
    text    PT_LOAD FLAGS(5); /* PF_R | PF_X */
    rodata  PT_LOAD FLAGS(4); /* PF_R */
    data    PT_LOAD FLAGS(6); /* PF_R | PF_W */
    dynamic PT_DYNAMIC FLAGS(4);
}

SECTIONS
{
    /* Leave first 4 KiB (0x0 .. 0x1000) for PE32+ headers emitted by elf2pe. */
    . = 0x1000;

    .text ALIGN(0x1000) : {
        *(.text.entry)
        *(.text .text.*)
        *(.plt .plt.*)
    } :text

    . = ALIGN(0x1000);
    .rodata ALIGN(0x1000) : {
        *(.rodata .rodata.*)
    } :rodata

    . = ALIGN(0x1000);
    .data ALIGN(0x1000) : {
        *(.data.rel.ro .data.rel.ro.*)
        *(.got .got.*)
        *(.data .data.*)
    } :data

    .dynamic : {
        *(.dynamic)
    } :data :dynamic

    .bss : {
        *(.bss .bss.* COMMON)
    } :data

    .rela.dyn : {
        *(.rela.dyn)
        *(.rela.*)
    }

    /DISCARD/ : {
        *(.eh_frame)
        *(.eh_frame_hdr)
        *(.note.*)
        *(.comment)
        *(.interp)
        *(.gnu.hash)
        *(.hash)
        *(.dynsym)
        *(.dynstr)
    }
}
