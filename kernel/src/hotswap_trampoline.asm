;------------------------------------------------------------------------------
; CuBitOS
; Copyright (C) 2026 Jon Andrew
;
; Strict W^X, pure 64-bit long-mode kernel hot-swap cutover & Layer-1
; abort-back trampoline (docs/hot-swap-kernel.md sections 7 & 8).
;
; Copied at runtime into a dedicated RX physical page mapped at
; HOTSWAP_TRAMP_CODE_VIRT (0xFFFF_FE00_0000_0000, P4[508]) in BOTH the old
; kernelP4 and the new kernel's transition PML4, paired with a separate RW NX
; data page at HOTSWAP_TRAMP_DATA_VIRT (0xFFFF_FE00_0000_1000).
;
; Tramp_Data layout (base = RDI = 0xFFFF_FE00_0000_1000):
;   +0x000 : New_CR3               (u64) transition PML4 physical address
;   +0x008 : New_Entry_Virt        (u64) new kernel ELF higher-half start
;   +0x010 : Handoff_Magic         (u64) "CUBITH01" (0x4355424954483031)
;   +0x018 : Capsule_Phys          (u64) CuBit_Kernel_State physical address
;   +0x020 : Kernel_Phys_Delta     (u64) New_Phys_Base - 0x0010_0000
;   +0x028 : Old_CR3               (u64) old kernelP4 physical address (Layer 1)
;   +0x030 : Old_Abort_RIP         (u64) old kernel abort-back target
;   +0x038 : Old_Abort_RSP         (u64) old kernel saved RSP
;   +0x040 : Old_GDTR              (10B) old kernel GDTR (limit + base)
;   +0x050 : Old_IDTR              (10B) old kernel IDTR (limit + base)
;   +0x060 : Old_GS_BASE           (u64) old kernel IA32_GS_BASE (PerCPUData)
;   +0x068 : New_Kernel_P4_Phys    (u64) final new kernelP4 (AP rendezvous)
;   +0x070 : AP_Resume_Entry_Virt  (u64) kmain.apHotSwapResume (AP rendezvous)
;   +0x078 : AP_Release_Epoch      (u64) atomic release flag for parked APs
;   +0x080 : Tramp_GDT             (24B) null(0x00), code64(0x08), data64(0x10)
;   +0x0A0 : Tramp_GDTR            (10B) dw 23; dq Tramp_Data + 0x080
;   +0xFF0 : temporary trampoline stack top
;------------------------------------------------------------------------------
BITS 64
default rel

section .text

global hotswap_trampoline_start
global hotswap_trampoline_abort
global hotswap_trampoline_end
global hotswap_invoke_and_catch
global hotswap_call_abort

;==============================================================================
; Old-kernel call wrapper (lives in normal kernel .text, NOT copied to tramp):
;   RDI = Tramp_Code_Virt (0xFFFF_FE00_0000_0000)
;   RSI = Tramp_Data_Virt (0xFFFF_FE00_0000_1000)
; Saves callee-saved state + GDTR/IDTR/GS_BASE/RSP/return RIP into Tramp_Data
; so Layer-1 pre-resume abort-back returns cleanly to the Ada caller!
;==============================================================================
align 16
hotswap_invoke_and_catch:
    pushfq
    push rbp
    push rbx
    push r12
    push r13
    push r14
    push r15

    ; Save old kernel GDTR, IDTR, GS_BASE, RSP, and abort-back landing RIP.
    sgdt [rsi + 0x040]
    sidt [rsi + 0x050]
    mov ecx, 0xC0000101             ; IA32_GS_BASE
    rdmsr
    mov [rsi + 0x060], eax
    mov [rsi + 0x064], edx
    mov [rsi + 0x038], rsp          ; Old_Abort_RSP
    lea rax, [rel .abort_landed]
    mov [rsi + 0x030], rax          ; Old_Abort_RIP

    ; Jump into RX Tramp_Code with RDI = Tramp_Data_Virt.
    mov rax, rdi                    ; Tramp_Code_Virt
    mov rdi, rsi                    ; arg1 = Tramp_Data_Virt
    jmp rax

.abort_landed:
    ; Returned from new kernel Phase-A abort-back with Old_CR3/GDT/IDT/GS_BASE!
    pop r15
    pop r14
    pop r13
    pop r12
    pop rbx
    pop rbp
    popfq
    ret

;==============================================================================
; New-kernel Phase-A abort-back helper (lives in new kernel .text):
;   RDI = Tramp_Abort_Virt (Tramp_Code_Virt + abort_offset)
;   RSI = Tramp_Data_Virt  (0xFFFF_FE00_0000_1000)
;==============================================================================
align 16
hotswap_call_abort:
    mov rax, rdi
    mov rdi, rsi
    jmp rax

;==============================================================================
; Forward Cutover Entry (offset +0 inside Tramp_Code RX page)
;   RDI = Tramp_Data virtual address (0xFFFF_FE00_0000_1000)
;==============================================================================
align 16
hotswap_trampoline_start:
    cli
    cld
    mov r15, rdi                    ; r15 = Tramp_Data_Virt
    lea rsp, [r15 + 0xFF0]          ; private trampoline stack

    ; Load clean 64-bit GDT from Tramp_Data + 0x0A0 and reload CS = 0x08.
    lgdt [r15 + 0x0A0]
    lea rax, [rel .cutover_cs]
    push 0x08
    push rax
    db 0x48, 0xCB                   ; retfq -> 64-bit CS = 0x08

.cutover_cs:
    xor ax, ax
    mov ss, ax
    mov ds, ax
    mov es, ax
    mov fs, ax
    mov gs, ax

    ; Switch CR3 to the new kernel's transition PML4.
    ; Tramp_Code (RX) and Tramp_Data (RW) stay at identical VAs across switch.
    mov rax, [r15 + 0x000]          ; New_CR3
    mov cr3, rax

    ; Jump directly to the new kernel's 64-bit higher-half entry (boot.asm:start).
    mov rdi, [r15 + 0x010]          ; arg1 = CUBIT_HOTSWAP_MAGIC ("CUBITH01")
    mov rsi, [r15 + 0x018]          ; arg2 = Capsule_Phys
    mov rdx, [r15 + 0x020]          ; arg3 = Kernel_Phys_Delta
    mov rax, [r15 + 0x008]          ; New_Entry_Virt
    jmp rax

;==============================================================================
; Layer-1 Pre-Resume Abort-Back Entry
;   RDI = Tramp_Data virtual address (0xFFFF_FE00_0000_1000)
; Called by the new kernel during Phase A if capsule/invariant checks fail
; before mutating any shared physical structure. Restores old kernel CR3/GDT/RSP.
;==============================================================================
align 16
hotswap_trampoline_abort:
    cli
    cld
    mov r15, rdi
    lea rsp, [r15 + 0xFF0]

    ; Restore old kernelP4 (Tramp_Code & Tramp_Data still mapped at same VAs).
    mov rax, [r15 + 0x028]          ; Old_CR3
    mov cr3, rax

    ; Restore old kernel GDT (kernel CS = 0x08) and saved RSP, then return.
    lgdt [r15 + 0x040]              ; Old_GDTR
    lea rax, [rel .abort_cs]
    push 0x08
    push rax
    db 0x48, 0xCB                   ; retfq -> old kernel CS = 0x08

.abort_cs:
    xor ax, ax
    mov ss, ax
    mov ds, ax
    mov es, ax
    mov fs, ax
    mov gs, ax

    ; Restore old kernel IDT and IA32_GS_BASE (mov gs, ax cleared GS_BASE!).
    lidt [r15 + 0x050]              ; Old_IDTR
    mov ecx, 0xC0000101             ; IA32_GS_BASE
    mov eax, [r15 + 0x060]          ; low 32 bits
    mov edx, [r15 + 0x064]          ; high 32 bits
    wrmsr

    mov rsp, [r15 + 0x038]          ; Old_Abort_RSP
    mov rax, [r15 + 0x030]          ; Old_Abort_RIP
    jmp rax

hotswap_trampoline_end:
