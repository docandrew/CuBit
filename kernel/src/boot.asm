;------------------------------------------------------------------------------
; CuBitOS
; Copyright (C) 2019-2026 Jon Andrew
;
; Pure 64-bit UEFI kernel entry (direct long mode from cubit-boot, ZERO 32-bit
; BSP jump and ZERO Multiboot1/2 headers), plus 32-bit -> 64-bit SMP AP entry
; (Application Processors still wake in 16-bit real mode via INIT-SIPI-SIPI).
;
; CPU features are enabled here only when present (FSGSBASE, XSAVE, AVX), so
; any x86-64 CPU reaches kmain, which refuses one without x86-64-v3 in one
; line (CPU_Baseline).
;------------------------------------------------------------------------------

%include "cubit.inc"

global start
global p4_table
global boot_ap_entry
global cubit_kernel_phys_delta

; Ada initialization routines (elaboration)
extern adainit

; Entry into our Ada code for the BSP
extern kmain

; Entry into our Ada code for subsequent CPUs (APs)
extern apEnter

; Ada code sets these before sending SIPI to each AP.
extern startingCPU
extern ap_startup_stage

; Must match CuBit_Boot_Info.Boot_Magic, Hot_Swap_Magic, and Raw_Block_Bytes
CUBIT_BOOT_MAGIC       equ 0x4355424954423031
CUBIT_HOTSWAP_MAGIC    equ 0x4355424954483031
CUBIT_BOOT_INFO_BYTES  equ 18080
BOOTSTRAP_PHYS_LIMIT   equ 0x40000000
HOTSWAP_STACK_BYTES    equ 32768

section .text

;==============================================================================
; BSP Entry Point — Direct 64-bit Long Mode (higher-half virtual address)
;   Cold boot:
;     RDI = CuBit_Boot_Info.Boot_Magic ("CUBITB01")
;     RSI = physical address of CuBit_Boot_Info.Raw_Block (< 1 GiB, 8B aligned)
;   Hot-swap resume:
;     RDI = CuBit_Boot_Info.Hot_Swap_Magic ("CUBITH01")
;     RSI = physical address of CuBit_Kernel_State capsule (8B aligned)
;     RDX = Kernel_Phys_Delta (New_Phys_Base - 0x10_0000, 4 KiB aligned)
;==============================================================================
BITS 64
align 16
start:
    cli
    cld

    ; Admit magic and pointer alignment BEFORE any loader/capsule memory read.
    mov rax, CUBIT_BOOT_MAGIC
    cmp rdi, rax
    je .cold_boot_admit

    mov rax, CUBIT_HOTSWAP_MAGIC
    cmp rdi, rax
    jne invalid_boot_entry

    ; Hot-swap entry: require non-null 8-byte aligned capsule and 4K-aligned delta.
    test rsi, rsi
    jz invalid_boot_entry
    test rsi, 7
    jnz invalid_boot_entry
    test rdx, 0xFFF
    jnz invalid_boot_entry

    ; Preserve SysV arguments across CPU setup and Ada elaboration, and publish
    ; Kernel_Phys_Delta BEFORE adainit so Virtmem.K2P/P2K and Mem_mgr's
    ; elaboration-time kernel section ranges see the relocated physical base.
    mov r12, rdi
    mov r13, rsi
    mov [rel cubit_kernel_phys_delta], rdx

    ; Stay on the trampoline's transition CR3 (which already maps KERNEL_BASE
    ; onto New_Phys_Base + linear map) and switch to our own 64-bit GDT and
    ; private hot-swap bootstrap stack inside .bss (never touching 8..16 MiB).
    lgdt [rel gdt64_pointer_virt]
    lea rax, [rel .hotswap_cs_reloaded]
    push gdt64_code
    push rax
    db 0x48, 0xCB               ; retfq -> 64-bit CS = gdt64_code

.hotswap_cs_reloaded:
    xor ax, ax
    mov ss, ax
    mov ds, ax
    mov es, ax
    mov fs, ax
    mov gs, ax

    lea rsp, [rel hotswap_boot_stack_top]
    jmp .bsp_enable_cpu

.cold_boot_admit:
    test rsi, rsi
    jz invalid_boot_entry
    test rsi, 7
    jnz invalid_boot_entry
    mov rax, (BOOTSTRAP_PHYS_LIMIT - CUBIT_BOOT_INFO_BYTES)
    cmp rsi, rax
    ja invalid_boot_entry

    ; Preserve SysV boot arguments in callee-saved registers across CPU setup
    ; and Ada elaboration. Cold boot always runs at link-time physical base.
    mov r12, rdi
    mov r13, rsi
    mov qword [rel cubit_kernel_phys_delta], 0

    ; Switch CR3 immediately onto the kernel's own static bootstrap page tables
    ; (identical 0..1 GiB identity + linear + higher-half mapping) so the
    ; bootloader's temporary PML4 is no longer referenced.
    lea rax, [rel p4_table]
    mov rcx, KERNEL_BASE
    sub rax, rcx
    mov cr3, rax

    ; Load the kernel's own 64-bit GDT and reload CS = gdt64_code.
    lgdt [rel gdt64_pointer_virt]
    lea rax, [rel .bsp_cs_reloaded]
    push gdt64_code
    push rax
    db 0x48, 0xCB               ; retfq -> 64-bit CS = gdt64_code

.bsp_cs_reloaded:
    xor ax, ax
    mov ss, ax
    mov ds, ax
    mov es, ax
    mov fs, ax
    mov gs, ax

    ; Establish BSP kernel stack (16-byte aligned) and stack canary.
    mov rsp, qword (STACK_TOP)
    mov rax, qword (STACK_TOP - PER_CPU_STACK_SIZE + SEC_STACK_SIZE)
    mov rbx, 0xBAD_CA11_D37EC7ED
    mov [rax], rbx

.bsp_enable_cpu:

    ; Enable PAE, SSE, OSXMMEXCPT, and FSGSBASE (when supported by CPUID 7.0).
    xor eax, eax
    cpuid
    cmp eax, 7
    jb .bsp_no_fsgsbase
    mov eax, 7
    xor ecx, ecx
    cpuid
    and ebx, 1                  ; FSGSBASE
    shl ebx, 16                 ; CR4.FSGSBASE (bit 16)
    jmp .bsp_set_cr4
.bsp_no_fsgsbase:
    xor ebx, ebx
.bsp_set_cr4:
    mov rax, cr4
    or rax, (1 << 5) | (1 << 9) | (1 << 10)
    or rax, rbx
    mov cr4, rax

    ; Enable XSAVE and AVX (when supported by CPUID 1.0).
    mov eax, 1
    cpuid
    test ecx, 1 << 26           ; XSAVE
    jz .bsp_no_xsave
    mov ebx, ecx
    mov rax, cr4
    or rax, 1 << 18             ; CR4.OSXSAVE
    mov cr4, rax
    mov eax, 3                  ; XCR0: x87 | SSE
    test ebx, 1 << 28           ; AVX
    jz .bsp_set_xcr0
    or eax, 4                   ; XCR0: AVX
.bsp_set_xcr0:
    xor edx, edx
    xor ecx, ecx
    xsetbv
.bsp_no_xsave:

    ; Ensure EFER.SCE | EFER.NXE are active (LME/LMA already active).
    mov ecx, 0xC0000080
    rdmsr
    or eax, (1 << 0) | (1 << 11)
    wrmsr

    ; Ensure CR0.WP | CR0.MP and clear CR0.EM (PG/PE already active).
    mov rax, cr0
    or rax, (1 << 16) | (1 << 1)
    and rax, ~(1 << 2)
    mov cr0, rax

    ; Elaborate kernel Ada units, then enter kmain(magic, bootInfoPhysical).
    mov rax, qword adainit
    call rax

    mov rdi, r12
    mov rsi, r13
    mov rax, qword kmain
    call rax

hang:
    cli
    hlt
    jmp hang

invalid_boot_entry:
    ; QEMU debugcon breadcrumb; no RAM read, serial setup or Ada runtime needed.
    mov al, 'C'
    out 0xe9, al
    mov al, 'B'
    out 0xe9, al
    mov al, '!'
    out 0xe9, al
    cli
.halt:
    hlt
    jmp .halt

;==============================================================================
; AP Entry Point — 32-bit Protected Mode -> 64-bit Long Mode
; Called from boot_ap.asm after each AP wakes in 16-bit real mode via SIPI.
;==============================================================================
BITS 32
align 16
boot_ap_entry:
    mov eax, (p4_table - KERNEL_BASE)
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
    or eax, 1 << 5              ; PAE
    or eax, 1 << 9              ; OSFXSR
    or eax, 1 << 10             ; OSXMMEXCPT
    or eax, ebx                 ; FSGSBASE when present
    mov cr4, eax

    ; XSAVE and AVX when present
    mov eax, 1
    cpuid
    test ecx, 1 << 26
    jz .ap_no_xsave
    mov ebx, ecx
    mov eax, cr4
    or eax, 1 << 18             ; OSXSAVE
    mov cr4, eax
    mov eax, 3                  ; XCR0: x87 | SSE
    test ebx, 1 << 28           ; AVX
    jz .ap_set_xcr0
    or eax, 4                   ; XCR0: AVX
.ap_set_xcr0:
    xor edx, edx
    xor ecx, ecx
    xsetbv
.ap_no_xsave:

    ; Enable SYSCALL, Long Mode, and NXE in EFER
    mov ecx, 0xC0000080
    rdmsr
    or eax, 1 << 0
    or eax, 1 << 8
    or eax, 1 << 11
    wrmsr

    ; Enable paging, WP, MP; clear EM
    mov eax, cr0
    or eax, 1 << 31
    or eax, 1 << 16
    or eax, 1 << 1
    and eax, ~(1 << 2)
    mov cr0, eax

    lgdt [dword (gdt64_pointer - KERNEL_BASE)]
    jmp gdt64_code:(ap_trampoline - KERNEL_BASE)

BITS 64
align 16
ap_trampoline:
    mov rax, qword setup_ap
    jmp rax

setup_ap:
    xor ax, ax
    mov ss, ax
    mov ds, ax
    mov es, ax
    mov fs, ax
    mov gs, ax

    mov dword [ap_startup_stage - KERNEL_BASE], 1 ; reached 64-bit trampoline
    mov ebx, dword [(startingCPU - KERNEL_BASE)]  ; Ada Unsigned_32, zero extend

    mov rax, PER_CPU_STACK_SIZE
    mul rbx
    mov rcx, rax
    mov rax, qword (STACK_TOP)
    sub rax, rcx
    mov rsp, rax
    sub rax, (PER_CPU_STACK_SIZE - SEC_STACK_SIZE)
    mov rcx, 0xBAD_CA11_D37EC7ED
    mov [rax], rcx

    mov rdi, rbx
    call apEnter
    jmp hang

;==============================================================================
; Initial 64-bit GDT (kernel segments only; PerCPUData installs full GDT+TSS)
;==============================================================================
align 16
gdt64:
gdt64_nulldesc: equ $ - gdt64
    dq 0
gdt64_code: equ $ - gdt64
    dq (1<<43) | (1<<44) | (1<<47) | (1<<53)
gdt64_data: equ $ - gdt64
    dq (1<<44) | (1<<47)
gdt64_end:

; Physical-address GDTR for 32-bit AP entry
gdt64_pointer:
    dw gdt64_end - gdt64 - 1
    dq (gdt64 - KERNEL_BASE)

; Virtual-address GDTR for 64-bit higher-half BSP entry
gdt64_pointer_virt:
    dw gdt64_end - gdt64 - 1
    dq gdt64

;==============================================================================
; Bootstrap Page Tables (0..1 GiB via 2 MiB huge pages)
;   0x0000_0000_0000_0000 - 0x0000_0000_4000_0000 (identity-mapped)
;   0xFFFF_8000_0000_0000 - 0xFFFF_8000_4000_0000 (linear-mapped)
;   0xFFFF_FFFF_8000_0000 - 0xFFFF_FFFF_C000_0000 (kernel higher-half)
;==============================================================================
align 4096
p4_table:
    dq ((boot_p3_table - KERNEL_BASE) + 0x3)
    times 255 dq 0
    dq ((boot_p3_table - KERNEL_BASE) + 0x3)
    times 254 dq 0
    dq ((boot_p3_table - KERNEL_BASE) + 0x3)

align 4096
boot_p3_table:
    dq ((boot_p2_table - KERNEL_BASE) + 0x3)
    times 509 dq 0
    dq ((boot_p2_table - KERNEL_BASE) + 0x3)
    dq 0

align 4096
boot_p2_table:
    %assign i 0
    %rep 512
    dq (i + 0x83)
    %assign i (i + 0x200000)
    %endrep

section .data
align 8
; Physical relocation delta from link-time KERNEL_PHYS (0x10_0000).
; Imported by Virtmem.Kernel_Phys_Delta so Ada elaboration never overwrites it.
cubit_kernel_phys_delta:
    dq 0

section .bss
align 16
hotswap_boot_stack:
    resb HOTSWAP_STACK_BYTES
hotswap_boot_stack_top:
