;------------------------------------------------------------------------------
; CuBit UEFI Bootloader (cubit-boot)
; Copyright (C) 2026 Jon Andrew
;
; Minimal MS-x64 <-> SysV-x64 ABI bridge for pure Ada/SPARK UEFI execution,
; plus freestanding memcpy/memset/memmove/memcmp. Compiled with yasm -felf64
; and linked into a PIE ELF64 packed into PE32+ by tools/elf2pe.
;------------------------------------------------------------------------------
BITS 64
default rel

section .text.entry
global efi_entry
extern adainit
extern cubit_boot_main

efi_entry:
    ; UEFI enters in MS x64 ABI:
    ;   rcx = EFI_HANDLE ImageHandle
    ;   rdx = EFI_SYSTEM_TABLE *SystemTable
    ;   rsp = 8 (mod 16)
    push rbx
    push rbp
    push rdi
    push rsi
    push r12
    push r13
    push r14
    push r15
    sub rsp, 8              ; align rsp to 0 (mod 16)

    mov r12, rcx            ; preserve ImageHandle across adainit
    mov r13, rdx            ; preserve SystemTable across adainit

    call adainit

    mov rdi, r12            ; SysV arg1 = ImageHandle
    mov rsi, r13            ; SysV arg2 = SystemTable
    call cubit_boot_main

    add rsp, 8
    pop r15
    pop r14
    pop r13
    pop r12
    pop rsi
    pop rdi
    pop rbp
    pop rbx
    ret

section .text

;------------------------------------------------------------------------------
; SysV -> MS x64 UEFI protocol call trampolines
;
; SysV inputs:
;   rdi = Target function pointer
;   rsi = a1  -> MS rcx
;   rdx = a2  -> MS rdx
;   rcx = a3  -> MS r8
;   r8  = a4  -> MS r9
;   r9  = a5  -> MS [rsp + 32]
;   [rsp + 8] = a6 -> MS [rsp + 40]
;------------------------------------------------------------------------------
global efi_call1
efi_call1:
    sub rsp, 40             ; 32-byte shadow space + 8-byte alignment
    mov rax, rdi
    mov rcx, rsi
    call rax
    add rsp, 40
    ret

global efi_call2
efi_call2:
    sub rsp, 40
    mov rax, rdi
    mov rcx, rsi
    ; rdx already holds a2
    call rax
    add rsp, 40
    ret

global efi_call3
efi_call3:
    sub rsp, 40
    mov rax, rdi
    mov r8, rcx             ; a3 -> r8
    mov rcx, rsi            ; a1 -> rcx
    ; rdx already holds a2
    call rax
    add rsp, 40
    ret

global efi_call4
efi_call4:
    sub rsp, 40
    mov rax, rdi
    mov r9, r8              ; a4 -> r9
    mov r8, rcx             ; a3 -> r8
    mov rcx, rsi            ; a1 -> rcx
    ; rdx already holds a2
    call rax
    add rsp, 40
    ret

global efi_call5
efi_call5:
    sub rsp, 56             ; 32 shadow + 16 stack args + 8 align
    mov [rsp + 32], r9      ; a5 -> stack slot 5
    mov rax, rdi
    mov r9, r8              ; a4 -> r9
    mov r8, rcx             ; a3 -> r8
    mov rcx, rsi            ; a1 -> rcx
    ; rdx already holds a2
    call rax
    add rsp, 56
    ret

global efi_call6
efi_call6:
    mov r10, [rsp + 8]      ; a6 from caller stack before adjusting rsp
    sub rsp, 56
    mov [rsp + 32], r9      ; a5 -> stack slot 5
    mov [rsp + 40], r10     ; a6 -> stack slot 6
    mov rax, rdi
    mov r9, r8              ; a4 -> r9
    mov r8, rcx             ; a3 -> r8
    mov rcx, rsi            ; a1 -> rcx
    ; rdx already holds a2
    call rax
    add rsp, 56
    ret

;------------------------------------------------------------------------------
; Minimal freestanding memory routines (SysV x64 ABI) for GCC/GNAT -O2
;------------------------------------------------------------------------------
global memcpy
memcpy:
    mov rax, rdi
    mov rcx, rdx
    cld
    rep movsb
    ret

global memmove
memmove:
    mov rax, rdi
    mov rcx, rdx
    test rcx, rcx
    jz .done
    cmp rdi, rsi
    jbe .fwd
    lea rdi, [rdi + rcx - 1]
    lea rsi, [rsi + rcx - 1]
    std
    rep movsb
    cld
    ret
.fwd:
    cld
    rep movsb
.done:
    ret

global memset
memset:
    mov r8, rdi
    mov eax, esi
    mov rcx, rdx
    cld
    rep stosb
    mov rax, r8
    ret

global memcmp
memcmp:
    xor eax, eax
    test rdx, rdx
    jz .done
    mov rcx, rdx
    cld
    repe cmpsb
    je .done
    movzx eax, byte [rdi - 1]
    movzx ecx, byte [rsi - 1]
    sub eax, ecx
.done:
    ret

; Hardware-safe COM1 (0x3F8) output for serial logging when GOP owns the display.
; Returns immediately if no 16550 UART is present (LSR=0xFF on modern laptops).
global serial_putc
global com1_putc
serial_putc:
com1_putc:
    mov dx, 0x3FD           ; Line Status Register
    in al, dx
    cmp al, 0xFF
    je .ret                 ; No physical COM1 UART present
    mov ecx, 4096
.wait:
    in al, dx
    test al, 0x20           ; Transmit Holding Register Empty
    jnz .send
    dec ecx
    jnz .wait
    ret
.send:
    mov dx, 0x3F8
    mov eax, edi
    out dx, al
.ret:
    ret

;------------------------------------------------------------------------------
; Authenticode-protected embedded Ed25519 Boot Trust Anchor slot (BOOT-001).
; Lives in PE32+ .rodata (covered by sbsign Authenticode hash). Stamped via
; tools/cubit_secureboot.py stamp-anchor BEFORE Authenticode signing so the
; Ed25519 manifest & kernel-upgrade root key is cryptographically bound to
; UEFI Secure Boot (PK/KEK/db) and cannot be substituted on the FAT32 ESP.
;------------------------------------------------------------------------------
section .rodata
align 8
global cubit_boot_embedded_anchor
cubit_boot_embedded_anchor:
    db "CBANCH01"               ; +0x00: 8-byte leading magic
    dw 1                        ; +0x08: Version = 1
    dw 0                        ; +0x0A: Algorithm (0=none, 1=Ed25519)
    dw 0                        ; +0x0C: Key_Bytes (0 or 32)
    dw 0                        ; +0x0E: Flags (bit 0 = Enrolled)
    dq 0                        ; +0x10: Key_ID (LE first 8 B of SHA-384(PK))
    times 32 db 0               ; +0x18: Ed25519 public key (32 bytes)
    db "ENDANCH1"               ; +0x38: 8-byte trailing sentinel

; Secondary rotation anchor slot (BOOT-001.13): allows zero-downtime key
; rotation across cold boot and live hot-swaps before revoking old keys via dbx.
align 8
global cubit_boot_next_anchor
cubit_boot_next_anchor:
    db "CBANCH02"               ; +0x00: 8-byte leading magic
    dw 1                        ; +0x08: Version = 1
    dw 0                        ; +0x0A: Algorithm (0=none, 1=Ed25519)
    dw 0                        ; +0x0C: Key_Bytes (0 or 32)
    dw 0                        ; +0x0E: Flags (bit 0 = Enrolled)
    dq 0                        ; +0x10: Key_ID (LE first 8 B of SHA-384(PK))
    times 32 db 0               ; +0x18: Ed25519 rotation public key (32 bytes)
    db "ENDANCH2"               ; +0x38: 8-byte trailing sentinel
