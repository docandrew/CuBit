/* SPDX-License-Identifier: MIT OR Apache-2.0 */
# CuBit program entry (CAP-003, docs/declaration-checking.md section 3).
#
# The one _start every CuBit program has, in GNU as Intel syntax: the
# Ada and freestanding C start code (userspace/c/crt0.S), the libc's
# (userspace/libc/crt/crt1.S) and the Rust std runtime's (moto-rt-cubit)
# include this file, and so do Rust programs without std. Nothing else
# defines _start; tools/check_declarations.py refuses any other copy.
#
# Boot modules (devmgr) enter with RDI = launch block length, RSI = 0
# (mapped read-only by the kernel at CUBIT_LAUNCH_BLOCK_ADDRESS).
# Spawned children (IPC revision 2, M3) enter with RDI = 0 and RSI =
# child's own self-recv handle: _start receives Batch 0 (Envelope_Label,
# 0x1321) carrying a read-only CAP_MEMORY handle for the launch envelope,
# maps and adopts it, stores its VA in __cubit_launch_block_address and
# its byte length in __cubit_launch_block_length, and ACKs the launcher.
# Any pre-bootstrap one-way messages arriving before Envelope_Label are
# queued in __cubit_bootstrap_deferred_* for CuBit.Bootstrap_Client.
#
# The constants below are the Ada declarations', checked to agree by
# tools/check_declarations.py.
# No braces anywhere in this file: Rust's global_asm reads it as a template.

    # CuBit.Launch_Block.Block_Address (kernel Process_Launch).
    .set CUBIT_LAUNCH_BLOCK_ADDRESS, 0x00005A0000000000
    # CuBit.Launch_Envelopes.Magic ("CUBITLB1" as a little-endian word).
    .set CUBIT_ENVELOPE_MAGIC, 0x31424C5449425543
    # CuBit.Launch_Envelopes.Trailer_Bytes: the table bytes and the magic.
    .set CUBIT_TRAILER_BYTES, 16
    .set CUBIT_TABLE_LENGTH_AT, 16
    .set CUBIT_MAGIC_AT, 8
    # CuBit.Startup_Tables.Maximum_Table_Bytes.
    .set CUBIT_MAXIMUM_TABLE_BYTES, 3216
    # The table is padded to a word.
    .set CUBIT_WORD_BYTES, 8

    # IPC revision 2 (M3) bootstrap envelope constants (contiguous 1..14 ABI).
    .set CUBIT_SYSCALL_CALL_ENDPOINT, 1
    .set CUBIT_SYSCALL_REPLY_RECV, 3
    .set CUBIT_ENVELOPE_LABEL, 0x1321
    .set CUBIT_MO_MAP_LABEL, 0x1003
    .set CUBIT_MO_ADOPT_LABEL, 0x1006
    .set CUBIT_MO_MAP_READ, 1
    .set CUBIT_MO_DONE, 1
    .set CUBIT_XFER_WORDS_AT, 3240
    .set CUBIT_FRAME_BYTES, 3760
    .set CUBIT_MAX_DEFERRED, 8

    .pushsection .data.cubit_launch,"aw",@progbits
    .balign 8
    .global __cubit_launch_block_address
__cubit_launch_block_address:
    .quad CUBIT_LAUNCH_BLOCK_ADDRESS
    .global __cubit_launch_block_length
__cubit_launch_block_length:
    .quad 0
    .global __cubit_launch_arguments_length
__cubit_launch_arguments_length:
    .quad 0
    .global __cubit_self_recv_handle
__cubit_self_recv_handle:
    .quad 0
    .global __cubit_bootstrap_deferred_count
__cubit_bootstrap_deferred_count:
    .quad 0
    .global __cubit_bootstrap_deferred_from
__cubit_bootstrap_deferred_from:
    .zero 64
    .global __cubit_bootstrap_deferred_msgs
__cubit_bootstrap_deferred_msgs:
    .zero 448
    .global __cubit_bootstrap_resolved_state
__cubit_bootstrap_resolved_state:
    .quad 0
    .global __cubit_bootstrap_resolved_count
__cubit_bootstrap_resolved_count:
    .quad 0
    .global __cubit_bootstrap_resolved_words
__cubit_bootstrap_resolved_words:
    .zero 320
    .popsection

    .weak __cubit_startup_check

    .pushsection .text._start,"ax",@progbits
    .global _start
    .type _start,@function
_start:
    mov rbx, rsp
    xor ebp, ebp
    and rsp, -16
    cld
    mov qword ptr [rip + __cubit_self_recv_handle], rsi
    # Boot-mapped modules enter with RDI > 0; raw test spawns with RDI = 0, RSI = 0.
    test rdi, rdi
    jnz 1f
    test rsi, rsi
    jz 1f

    # Spawned child with bootstrap envelope (RDI = 0, RSI = self-recv):
    # Stack frame: [rsp+0..55] req, [rsp+56..111] ack, [rsp+112..3751] xfer_list.
    mov r13, rsi
    sub rsp, CUBIT_FRAME_BYTES
0:
    xor eax, eax
    mov qword ptr [rsp + 112], rax
    mov qword ptr [rsp + 120], 1
    mov qword ptr [rsp + 128], rax
    mov qword ptr [rsp + 136], rax
    mov qword ptr [rsp + 144], rax
    mov qword ptr [rsp + 152], rax
    mov qword ptr [rsp + 160], rax
    mov eax, CUBIT_SYSCALL_REPLY_RECV
    xor edi, edi
    xor esi, esi
    xor edx, edx
    mov r10, r13
    mov r8, rsp
    lea r9, [rsp + 112]
    mov r12, -1
    syscall
    cmp rax, -5
    jae 8f
    mov ecx, dword ptr [rsp]
    cmp ecx, CUBIT_ENVELOPE_LABEL
    jne 7f
    cmp qword ptr [rsp + 8], 0
    jne 7f

    # Matched Batch 0 (Envelope_Label): r14 = envelope length in bytes.
    mov r14, qword ptr [rsp + 16]
    test r14, r14
    jz 6f
    cmp qword ptr [rsp + 136], 1
    jne 5f
    mov r15, qword ptr [rsp + CUBIT_XFER_WORDS_AT]
    # Map_Label (0x1003, length=2, Mode=Map_Read(1), Binding=0) on mem handle.
    movabs rax, 0x0000000200001003
    mov qword ptr [rsp + 56], rax
    xor eax, eax
    mov qword ptr [rsp + 64], rax
    mov qword ptr [rsp + 72], CUBIT_MO_MAP_READ
    mov qword ptr [rsp + 80], rax
    mov qword ptr [rsp + 88], rax
    mov qword ptr [rsp + 96], rax
    mov qword ptr [rsp + 104], rax
    mov eax, CUBIT_SYSCALL_CALL_ENDPOINT
    mov rdi, r15
    lea rsi, [rsp + 56]
    xor edx, edx
    mov r10, -1
    syscall
    cmp qword ptr [rsp + 72], CUBIT_MO_DONE
    jne 5f
    mov rax, qword ptr [rsp + 80]
    mov qword ptr [rip + __cubit_launch_block_address], rax
    # Best-effort Adopt_Label (0x1006, length=0) so frames charge the child.
    mov qword ptr [rsp + 56], CUBIT_MO_ADOPT_LABEL
    xor eax, eax
    mov qword ptr [rsp + 64], rax
    mov qword ptr [rsp + 72], rax
    mov qword ptr [rsp + 80], rax
    mov qword ptr [rsp + 88], rax
    mov qword ptr [rsp + 96], rax
    mov qword ptr [rsp + 104], rax
    mov eax, CUBIT_SYSCALL_CALL_ENDPOINT
    mov rdi, r15
    lea rsi, [rsp + 56]
    xor edx, edx
    mov r10, -1
    syscall
    jmp 6f
5:
    xor r14d, r14d
6:
    # ACK Envelope_Label so the launcher proceeds to capability batches or returns.
    mov qword ptr [rsp + 56], CUBIT_ENVELOPE_LABEL
    xor eax, eax
    mov qword ptr [rsp + 64], rax
    mov qword ptr [rsp + 72], rax
    mov qword ptr [rsp + 80], rax
    mov qword ptr [rsp + 88], rax
    mov qword ptr [rsp + 96], rax
    mov qword ptr [rsp + 104], rax
    mov eax, CUBIT_SYSCALL_REPLY_RECV
    mov edi, 1
    lea rsi, [rsp + 56]
    xor edx, edx
    xor r10d, r10d
    xor r8d, r8d
    xor r9d, r9d
    xor r12d, r12d
    syscall
    mov rdi, r14
    jmp 9f

7:
    # Pre-bootstrap one-way message: stash for CuBit.Bootstrap_Client if room.
    cmp qword ptr [rsp + 136], 0
    jne 0b
    mov rcx, qword ptr [rip + __cubit_bootstrap_deferred_count]
    cmp rcx, CUBIT_MAX_DEFERRED
    jae 0b
    lea rdx, [rip + __cubit_bootstrap_deferred_from]
    mov qword ptr [rdx + rcx * 8], rax
    imul rdx, rcx, 56
    lea rsi, [rip + __cubit_bootstrap_deferred_msgs]
    add rsi, rdx
    mov rax, qword ptr [rsp]
    mov qword ptr [rsi], rax
    mov rax, qword ptr [rsp + 8]
    mov qword ptr [rsi + 8], rax
    mov rax, qword ptr [rsp + 16]
    mov qword ptr [rsi + 16], rax
    mov rax, qword ptr [rsp + 24]
    mov qword ptr [rsi + 24], rax
    mov rax, qword ptr [rsp + 32]
    mov qword ptr [rsi + 32], rax
    mov rax, qword ptr [rsp + 40]
    mov qword ptr [rsi + 40], rax
    mov rax, qword ptr [rsp + 48]
    mov qword ptr [rsi + 48], rax
    inc rcx
    mov qword ptr [rip + __cubit_bootstrap_deferred_count], rcx
    jmp 0b

8:
    xor edi, edi
9:
    add rsp, CUBIT_FRAME_BYTES

1:
    mov qword ptr [rip + __cubit_launch_block_length], rdi
    # The payload's length: the whole block unless a valid trailer says less.
    mov rax, rdi
    cmp rdi, CUBIT_TRAILER_BYTES
    jb 2f
    mov rcx, qword ptr [rip + __cubit_launch_block_address]
    add rcx, rdi
    movabs rdx, CUBIT_ENVELOPE_MAGIC
    cmp rdx, qword ptr [rcx - CUBIT_MAGIC_AT]
    jne 2f
    mov rdx, qword ptr [rcx - CUBIT_TABLE_LENGTH_AT]
    cmp rdx, CUBIT_MAXIMUM_TABLE_BYTES
    ja 2f
    add rdx, CUBIT_WORD_BYTES - 1
    and rdx, -CUBIT_WORD_BYTES
    add rdx, CUBIT_TRAILER_BYTES
    cmp rdx, rdi
    ja 2f
    mov rax, rdi
    sub rax, rdx
2:
    mov qword ptr [rip + __cubit_launch_arguments_length], rax
    # The program's startup check, when its generated bindings define one
    # (Rust and C: ccl-manifest --rust-output, --c-output); Ada programs
    # check in their Startup package's elaboration instead.
    lea rax, [rip + __cubit_startup_check]
    test rax, rax
    jz 3f
    call rax
3:
    mov rdi, rbx
    mov rsi, qword ptr [rip + __cubit_launch_arguments_length]
    call __cubit_language_start
    ud2
    .size _start, . - _start
    .popsection

    .pushsection .note.GNU-stack,"",@progbits
    .popsection
