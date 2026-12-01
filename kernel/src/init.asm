;------------------------------------------------------------------------------
; CuBitOS
; Copyright (C) 2020 Jon Andrew
;
; First user process
;------------------------------------------------------------------------------
%include "cubit.inc"

BITS 64

startInit:
exit:
    mov rdi, 0
    mov rax, SYSCALL_EXIT
    syscall
    jmp exit
