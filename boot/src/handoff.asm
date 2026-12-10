;------------------------------------------------------------------------------
; CuBit UEFI Bootloader (cubit-boot)
; Copyright (C) 2026 Jon Andrew
;
; Strict W^X, pure 64-bit long-mode handoff trampoline (ZERO 32-bit drop).
;   RDI = Tramp_Code (EfiLoaderCode, < 1 GiB, >= 16 MiB, pure RX at runtime)
;   RSI = Tramp_Data (EfiLoaderData, < 1 GiB, >= 16 MiB, pure RW at runtime)
;
; Tramp_Data layout (base = RSI):
;   +0x000 : Entry_Virt     (u64) higher-half kernel ELF entry (0xFFFF_FFFF_80...)
;   +0x008 : Boot_Magic     (u64) CuBit_Boot_Info.Boot_Magic ("CUBITB01")
;   +0x010 : Boot_Info_Phys (u64) physical address of CuBit_Boot_Info.Raw_Block
;   +0x018 : PML4_Phys      (u64) 3-page bootstrap PML4 (identity + linear + kernel)
;   +0x020 : Segment_Count  (u64, 1..8)
;   +0x028 : Segments[8], each 32 bytes (Src_Phys, Dst_Phys, File_Size, Mem_Size)
;   +0x180 : 64-bit flat GDT (3 entries = 24 bytes: null, code64 0x08, data64 0x10)
;   +0x1A0 : 64-bit GDTR (dw 23; dq Tramp_Data + 0x180)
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
    ;    (still under UEFI's identity-mapped page tables, where conventional
    ;    memory is writable).
    mov r12, [r15 + 0x020]          ; r12 = Segment_Count
    lea r13, [r15 + 0x028]          ; r13 = &Segments[0]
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
    ; 2. Ensure EFER.SCE (SYSCALL) and EFER.NXE (No-Execute) are set while
    ;    keeping EFER.LME/LMA active (never leave 64-bit long mode).
    mov ecx, 0xC0000080
    rdmsr
    or eax, (1 << 0) | (1 << 11)
    wrmsr

    ; 3. Load clean 64-bit GDT from Tramp_Data + 0x1A0 and reload CS = 0x08
    ;    in 64-bit mode via retfq (never touches Boot Services memory again).
    lgdt [r15 + 0x1A0]
    lea rax, [rel .reload_cs]
    push 0x08
    push rax
    db 0x48, 0xCB                   ; retfq (REX.W + RETF -> 64-bit CS=0x08)

.reload_cs:
    mov ax, 0x10
    mov ss, ax
    mov ds, ax
    mov es, ax
    xor ax, ax
    mov fs, ax
    mov gs, ax

    ; 4. Switch CR3 to our bootstrap PML4 (0..1 GiB identity + linear + higher-half,
    ;    NX=0). Tramp_Code and Tramp_Data (< 1 GiB) stay identity-mapped across
    ;    this write, and the kernel's higher-half entry becomes immediately
    ;    executable even on UEFI firmware with strict DXE NX protection.
    mov rax, [r15 + 0x018]          ; PML4_Phys
    mov cr3, rax

    ; 5. Jump directly into the kernel's 64-bit higher-half entry point (SysV ABI).
    mov rdi, [r15 + 0x008]          ; arg1 = CuBit_Boot_Info.Boot_Magic
    mov rsi, [r15 + 0x010]          ; arg2 = Boot_Info_Phys
    mov rax, [r15 + 0x000]          ; Entry_Virt (0xFFFF_FFFF_8010_xxxx)
    jmp rax

trampoline_end:
