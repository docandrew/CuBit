/*
 * CuBit libc program entry (AArch64): the shared _start
 * (userspace/runtime/start/cubit_start_aarch64.S), which keeps the launch
 * block's lengths and calls __cubit_language_start (the initial stack
 * pointer, the payload's length) with the stack aligned: that is the
 * libc's Ada start itself (CuBit.Libc_Start, userspace/libc/ada).
 */
	.include "cubit_start_aarch64.S"
/*
 * The program's main, which __cubit_language_start calls, may be in an
 * archive (Ladybird's LibMain defines main and calls ladybird_main): the
 * start object names it, as musl's and glibc's crt1 do, so a link takes it
 * from there. The libc's own reference comes too late in the link order.
 */
	.globl main
