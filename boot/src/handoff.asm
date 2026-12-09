;------------------------------------------------------------------------------
; CuBit UEFI Bootloader (cubit-boot)
; Copyright (C) 2026 Jon Andrew
;
; Strict W^X, self-contained 64-bit -> 32-bit Multiboot2 handoff trampoline.
;   RDI = Tramp_Code (EfiLoaderCode, < 1 GiB, >= 16 MiB, pure RX at runtime)
;   RSI = Tramp_Data (EfiLoaderData, < 1 GiB, >= 16 MiB, pure RW at runtime)
;
; Tramp_Data layout (base = RSI):
;   +0x000 : Entry_Phys    (u64)
;   +0x008 : MB2_Info_Phys (u64)
;   +0x010 : Segment_Count (u64, 1..8)
;   +0x018 : Segments[8], each 32 bytes (Src_Phys, Dst_Phys, File_Size, Mem_Size)
;   +0x180 : 32-bit flat GDT (3 entries = 24 bytes: null, code 0x08, data 0x10)
;   +0x1A0 : GDTR (dw 23; dq Tramp_Data + 0x180)
;   +0xFF0 : temporary trampoline stack top
;------------------------------------------------------------------------------
BITS 64
default rel

section .text

global jump_to_trampoline
jump_to_trampoline:
    ; SysV ABI: rdi = Tramp_Code, rsi = Tramp_Data
    jmp rdi

align 16
global trampoline_start
global trampoline_end

trampoline_start:
    cli
    cld
    mov r15, rsi                    ; r15 = Tramp_Data (< 1 GiB)
    lea rsp, [r15 + 0xFF0]          ; private writable stack in Tramp_Data

    ; 1. Relocate all staged ELF PT_LOAD segments into their physical targets
    mov r12, [r15 + 0x010]          ; r12 = Segment_Count
    lea r13, [r15 + 0x018]          ; r13 = &Segments[0]
.seg_loop:
    test r12, r12
    jz .seg_done

    mov rsi, [r13 + 0x00]           ; Src_Phys
    mov rdi, [r13 + 0x08]           ; Dst_Phys
    mov rcx, [r13 + 0x10]           ; File_Size
    mov rbx, [r13 + 0x18]           ; Mem_Size
    sub rbx, rcx                    ; rbx = BSS bytes to zero

    rep movsb                       ; copy File_Size bytes

    mov rcx, rbx
    xor eax, eax
    rep stosb                       ; zero Mem_Size - File_Size bytes

    add r13, 32
    dec r12
    jmp .seg_loop

.seg_done:
    ; 2. Load 32-bit flat GDT from Tramp_Data + 0x1A0 (zero writes to RX code!)
    lgdt [r15 + 0x1A0]

    ; 3. Far return into 32-bit compatibility mode (CS = 0x08)
    mov edi, r15d                   ; edi = Tramp_Data (< 1 GiB)
    lea rax, [rel tramp_compat32]
    push 0x08
    push rax
    db 0x48, 0xCB                   ; retfq (REX.W + RETF -> 32-bit compat CS=0x08)

BITS 32
tramp_compat32:
    mov ax, 0x10
    mov ds, ax
    mov es, ax
    mov fs, ax
    mov gs, ax
    mov ss, ax

    ; Disable paging (CR0.PG = 0) -> leaves IA-32e mode
    mov eax, cr0
    and eax, 0x7FFFFFFF
    mov cr0, eax

    ; Disable Long Mode Enable (EFER.LME = 0)
    mov ecx, 0xC0000080
    rdmsr
    and eax, ~(1 << 8)
    wrmsr

    ; Disable PAE (CR4.PAE = 0)
    mov eax, cr4
    and eax, ~(1 << 5)
    mov cr4, eax

    ; Load Multiboot2 entry registers from Tramp_Data and jump to cubit_kernel
    mov edx, [edi + 0x000]          ; Entry_Phys
    mov ebx, [edi + 0x008]          ; MB2_Info_Phys
    mov eax, 0x36D76289             ; MULTIBOOT2_BOOTLOADER_MAGIC
    jmp edx

trampoline_end:
