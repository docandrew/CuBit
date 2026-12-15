// CuBit program entry for AArch64 (CAP-003, docs/declaration-checking.md section 3).
//
// The one _start every AArch64 CuBit program has: Ada and freestanding C
// start code (userspace/c/crt0_aarch64.S), libc (userspace/libc/crt/crt1_aarch64.S),
// and Rust programs include this file. Nothing else defines _start;
// tools/check_declarations.py refuses any other copy.
//
// Boot modules (devmgr) enter with x0 = launch block length, x1 = 0
// (mapped read-only by the kernel at CUBIT_LAUNCH_BLOCK_ADDRESS).
// Spawned children (IPC revision 2, M3) enter with x0 = 0 and x1 =
// child's own self-recv handle: _start receives Batch 0 (Envelope_Label,
// 0x1321) carrying a read-only CAP_MEMORY handle for the launch envelope,
// maps and adopts it, stores its VA in __cubit_launch_block_address and
// its byte length in __cubit_launch_block_length, and ACKs the launcher.
// Any pre-bootstrap one-way messages arriving before Envelope_Label are
// queued in __cubit_bootstrap_deferred_* for CuBit.Bootstrap_Client.
//
// The constants below are the Ada declarations', checked to agree by
// tools/check_declarations.py.
// No braces anywhere in this file: Rust's global_asm reads it as a template.

    // CuBit.Launch_Block.Block_Address (kernel Process_Launch).
    .set CUBIT_LAUNCH_BLOCK_ADDRESS, 0x00005A0000000000
    // CuBit.Launch_Envelopes.Magic ("CUBITLB1" as a little-endian word).
    .set CUBIT_ENVELOPE_MAGIC, 0x31424C5449425543
    // CuBit.Launch_Envelopes.Trailer_Bytes: the table bytes and the magic.
    .set CUBIT_TRAILER_BYTES, 16
    .set CUBIT_TABLE_LENGTH_AT, 16
    .set CUBIT_MAGIC_AT, 8
    // CuBit.Startup_Tables.Maximum_Table_Bytes.
    .set CUBIT_MAXIMUM_TABLE_BYTES, 3216
    // The table is padded to a word.
    .set CUBIT_WORD_BYTES, 8

    // IPC revision 2 (M3) bootstrap envelope constants (contiguous 1..14 ABI).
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
    .type _start,%function
_start:
    mov     x19, sp
    mov     x29, xzr
    mov     x30, xzr
    mov     x9, sp
    and     sp, x9, #-16

    adrp    x9, __cubit_self_recv_handle
    add     x9, x9, :lo12:__cubit_self_recv_handle
    str     x1, [x9]

    // Boot-mapped modules enter with x0 > 0; raw test spawns with x0 = 0, x1 = 0.
    cbnz    x0, 1f
    cbz     x1, 1f

    // Spawned child with bootstrap envelope (x0 = 0, x1 = self-recv):
    // Stack frame: [sp+0..55] req, [sp+56..111] ack, [sp+112..3751] xfer_list.
    mov     x20, x1
    sub     sp, sp, #CUBIT_FRAME_BYTES
0:
    mov     x9, #1
    str     xzr, [sp, #112]
    str     x9,  [sp, #120]
    stp     xzr, xzr, [sp, #128]
    stp     xzr, xzr, [sp, #144]
    str     xzr, [sp, #160]

    mov     x8, #CUBIT_SYSCALL_REPLY_RECV
    mov     x0, xzr
    mov     x1, xzr
    mov     x2, xzr
    mov     x3, x20
    mov     x4, sp
    add     x5, sp, #112
    mov     x6, #-1
    svc     #0
    cmn     x0, #5
    b.hs    8f

    ldr     w9, [sp]
    movz    w10, #CUBIT_ENVELOPE_LABEL
    cmp     w9, w10
    b.ne    7f
    ldr     x9, [sp, #8]
    cbnz    x9, 7f

    // Matched Batch 0 (Envelope_Label): x21 = envelope length in bytes.
    ldr     x21, [sp, #16]
    cbz     x21, 6f
    ldr     x9, [sp, #136]
    cmp     x9, #1
    b.ne    5f
    ldr     x22, [sp, #CUBIT_XFER_WORDS_AT]

    // Map_Label (0x1003, length=2, Mode=Map_Read(1), Binding=0) on mem handle.
    movz    x9, #CUBIT_MO_MAP_LABEL
    movk    x9, #2, lsl #32
    str     x9, [sp, #56]
    str     xzr, [sp, #64]
    mov     x9, #CUBIT_MO_MAP_READ
    str     x9, [sp, #72]
    stp     xzr, xzr, [sp, #80]
    stp     xzr, xzr, [sp, #96]

    mov     x8, #CUBIT_SYSCALL_CALL_ENDPOINT
    mov     x0, x22
    add     x1, sp, #56
    mov     x2, xzr
    mov     x3, #-1
    mov     x4, xzr
    mov     x5, xzr
    mov     x6, xzr
    svc     #0

    ldr     x9, [sp, #72]
    cmp     x9, #CUBIT_MO_DONE
    b.ne    5f
    ldr     x9, [sp, #80]
    adrp    x10, __cubit_launch_block_address
    add     x10, x10, :lo12:__cubit_launch_block_address
    str     x9, [x10]

    // Best-effort Adopt_Label (0x1006, length=0) so frames charge the child.
    movz    x9, #CUBIT_MO_ADOPT_LABEL
    str     x9, [sp, #56]
    str     xzr, [sp, #64]
    stp     xzr, xzr, [sp, #72]
    stp     xzr, xzr, [sp, #88]
    str     xzr, [sp, #104]

    mov     x8, #CUBIT_SYSCALL_CALL_ENDPOINT
    mov     x0, x22
    add     x1, sp, #56
    mov     x2, xzr
    mov     x3, #-1
    mov     x4, xzr
    mov     x5, xzr
    mov     x6, xzr
    svc     #0
    b       6f

5:
    mov     x21, xzr
6:
    // ACK Envelope_Label so the launcher proceeds to capability batches or returns.
    movz    x9, #CUBIT_ENVELOPE_LABEL
    str     x9, [sp, #56]
    str     xzr, [sp, #64]
    stp     xzr, xzr, [sp, #72]
    stp     xzr, xzr, [sp, #88]
    str     xzr, [sp, #104]

    mov     x8, #CUBIT_SYSCALL_REPLY_RECV
    mov     x0, #1
    add     x1, sp, #56
    mov     x2, xzr
    mov     x3, xzr
    mov     x4, xzr
    mov     x5, xzr
    mov     x6, xzr
    svc     #0
    mov     x0, x21
    b       9f

7:
    // Pre-bootstrap one-way message: stash for CuBit.Bootstrap_Client if room.
    ldr     x9, [sp, #136]
    cbnz    x9, 0b
    adrp    x9, __cubit_bootstrap_deferred_count
    add     x9, x9, :lo12:__cubit_bootstrap_deferred_count
    ldr     x10, [x9]
    cmp     x10, #CUBIT_MAX_DEFERRED
    b.hs    0b
    adrp    x11, __cubit_bootstrap_deferred_from
    add     x11, x11, :lo12:__cubit_bootstrap_deferred_from
    str     x0, [x11, x10, lsl #3]
    mov     x11, #56
    mul     x11, x10, x11
    adrp    x12, __cubit_bootstrap_deferred_msgs
    add     x12, x12, :lo12:__cubit_bootstrap_deferred_msgs
    add     x12, x12, x11
    ldp     x13, x14, [sp, #0]
    stp     x13, x14, [x12, #0]
    ldp     x13, x14, [sp, #16]
    stp     x13, x14, [x12, #16]
    ldp     x13, x14, [sp, #32]
    stp     x13, x14, [x12, #32]
    ldr     x13, [sp, #48]
    str     x13, [x12, #48]
    add     x10, x10, #1
    str     x10, [x9]
    b       0b

8:
    mov     x0, xzr
9:
    add     sp, sp, #CUBIT_FRAME_BYTES

1:
    adrp    x9, __cubit_launch_block_length
    add     x9, x9, :lo12:__cubit_launch_block_length
    str     x0, [x9]

    // The payload's length: the whole block unless a valid trailer says less.
    mov     x9, x0
    cmp     x0, #CUBIT_TRAILER_BYTES
    b.lo    2f

    adrp    x10, __cubit_launch_block_address
    add     x10, x10, :lo12:__cubit_launch_block_address
    ldr     x10, [x10]
    add     x10, x10, x0

    movz    x11, #0x5543
    movk    x11, #0x4942, lsl #16
    movk    x11, #0x4C54, lsl #32
    movk    x11, #0x3142, lsl #48
    ldur    x12, [x10, #-CUBIT_MAGIC_AT]
    cmp     x11, x12
    b.ne    2f

    ldur    x12, [x10, #-CUBIT_TABLE_LENGTH_AT]
    movz    x11, #CUBIT_MAXIMUM_TABLE_BYTES
    cmp     x12, x11
    b.hi    2f
    add     x12, x12, #(CUBIT_WORD_BYTES - 1)
    and     x12, x12, #-CUBIT_WORD_BYTES
    add     x12, x12, #CUBIT_TRAILER_BYTES
    cmp     x12, x0
    b.hi    2f
    sub     x9, x0, x12

2:
    adrp    x10, __cubit_launch_arguments_length
    add     x10, x10, :lo12:__cubit_launch_arguments_length
    str     x9, [x10]

    // The program's startup check, when its generated bindings define one.
    ldr     x10, .Lcubit_startup_check_addr
    cbz     x10, 3f
    blr     x10
3:
    mov     x0, x19
    adrp    x10, __cubit_launch_arguments_length
    add     x10, x10, :lo12:__cubit_launch_arguments_length
    ldr     x1, [x10]
    bl      __cubit_language_start
    brk     #0

    .balign 8
.Lcubit_startup_check_addr:
    .quad   __cubit_startup_check
    .size _start, . - _start
    .popsection
