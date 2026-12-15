;------------------------------------------------------------------------------
; CuBit OS
; Copyright (C) 2020-2026 Jon Andrew
;
; AP processors start here at physical 0x7000 once sent INIT-SIPI-SIPI in
; 16-bit real mode. This trampoline transitions 16-bit -> 32-bit -> 64-bit
; long mode entirely within 0x7000..0x7FFF using the fixed-offset mailbox:
;   0x7008 (dd): ap_cr3_phys   - PML4 physical address (< 4 GiB, defaults to
;                                link-time p4_table; patched by a relocated
;                                hot-swapped kernel before sending SIPI)
;   0x7010 (dq): ap_setup_virt - 64-bit higher-half virtual address of setup_ap
;                                (defaults to link-time setup_ap; patched by a
;                                relocated hot-swapped kernel before SIPI)
; Because only ap_cr3_phys is loaded in 32-bit mode and the jump to setup_ap is
; full 64-bit virtual, relocated kernels work at ANY 64-bit physical address.
;------------------------------------------------------------------------------

%include "cubit.inc"

global ap_start
global ap_cr3_phys
global ap_setup_virt

extern p4_table
extern setup_ap

BITS 16

; Linked at physical 0x7000 (below 64 KiB for real-mode SIPI vector 0x07).
section .text_ap_entry

ap_start:
    jmp short ap_real
    align 8, nop

; Fixed-offset ABI mailbox at 0x7008 and 0x7010:
ap_cr3_phys:
    dd (p4_table - KERNEL_BASE)
    dd 0
ap_setup_virt:
    dq setup_ap

ap_real:
    cli

    ; Zero out the segment registers
    xor ax, ax
    mov ds, ax
    mov es, ax
    mov ss, ax

    ; Load 32-bit protected-mode GDT
    lgdt [ap_gdt_pointer]

    ; Enable protection + WP
    mov eax, cr0
    or eax, 0x0000_0001             ; PE
    or eax, 1 << 16                 ; WP: ring 0 honours read-only pages
    mov cr0, eax

    ; Far jump to 32-bit protected mode
    jmp ap_gdt_code:ap_protected

BITS 32

align 4
ap_protected:
    mov ax, ap_gdt_data
    mov ds, ax
    mov es, ax
    mov ss, ax

    xor ax, ax
    mov fs, ax
    mov gs, ax

    mov esp, ap_stack_top

    ; Load PML4 physical address (< 4 GiB) from mailbox
    mov eax, dword [ap_cr3_phys]
    mov cr3, eax

    ; FSGSBASE when present (CPUID 7.0 EBX bit 0)
    xor eax, eax
    cpuid
    cmp eax, 7
    jb .ap_no_fsgsbase
    mov eax, 7
    xor ecx, ecx
    cpuid
    and ebx, 1
    shl ebx, 16
    jmp .ap_set_cr4
.ap_no_fsgsbase:
    xor ebx, ebx
.ap_set_cr4:
    mov eax, cr4
    or eax, (1 << 5) | (1 << 9) | (1 << 10)  ; PAE | OSFXSR | OSXMMEXCPT
    or eax, ebx                              ; FSGSBASE when present
    mov cr4, eax

    ; XSAVE and AVX when present
    mov eax, 1
    cpuid
    test ecx, 1 << 26
    jz .ap_no_xsave
    mov ebx, ecx
    mov eax, cr4
    or eax, 1 << 18                 ; OSXSAVE
    mov cr4, eax
    mov eax, 3                      ; XCR0: x87 | SSE
    test ebx, 1 << 28               ; AVX
    jz .ap_set_xcr0
    or eax, 4                       ; XCR0: AVX
.ap_set_xcr0:
    xor edx, edx
    xor ecx, ecx
    xsetbv
.ap_no_xsave:

    ; Enable SYSCALL, Long Mode, and NXE in EFER
    mov ecx, 0xC0000080
    rdmsr
    or eax, (1 << 0) | (1 << 8) | (1 << 11)
    wrmsr

    ; Enable paging, WP, MP; clear EM
    mov eax, cr0
    or eax, (1 << 31) | (1 << 16) | (1 << 1)
    and eax, ~(1 << 2)
    mov cr0, eax

    ; Load 64-bit GDT (identity-mapped at 0x7xxx) and enter 64-bit long mode
    lgdt [ap_gdt64_pointer]
    jmp ap_gdt64_code:ap_long_trampoline

BITS 64

align 16
ap_long_trampoline:
    mov rax, qword [rel ap_setup_virt]
    jmp rax

align 16
ap_stack_bottom:
    times 32 db 0
ap_stack_top:

align 16
ap_gdt:
ap_gdt_nulldesc: equ $ - ap_gdt
    dq 0
ap_gdt_code: equ $ - ap_gdt         ; base 0, limit 0xFFFF_FFFF (32-bit code)
    dw 0xFFFF
    dw 0x0000
    db 0x00
    db 0x9A
    db 0xCF
    db 0x00
ap_gdt_data: equ $ - ap_gdt         ; base 0, limit 0xFFFF_FFFF (32-bit data)
    dw 0xFFFF
    dw 0x0000
    db 0x00
    db 0x92
    db 0xCF
    db 0x00

ap_gdt_pointer:
    dw $ - ap_gdt - 1
    dd ap_gdt

align 16
ap_gdt64:
ap_gdt64_nulldesc: equ $ - ap_gdt64
    dq 0
ap_gdt64_code: equ $ - ap_gdt64
    dq (1<<43) | (1<<44) | (1<<47) | (1<<53)
ap_gdt64_data: equ $ - ap_gdt64
    dq (1<<44) | (1<<47)
ap_gdt64_end:

ap_gdt64_pointer:
    dw ap_gdt64_end - ap_gdt64 - 1
    dq ap_gdt64
