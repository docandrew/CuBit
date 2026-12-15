/* CuBit: cancellable system calls. Cancellation is checked before the call
 * (as musl does); a blocked CuBit call is not interrupted by cancellation. */
.text
.global __cp_begin
.hidden __cp_begin
.global __cp_end
.hidden __cp_end
.global __cp_cancel
.hidden __cp_cancel
.hidden __cancel
.hidden __cubit_syscall
.global __syscall_cp_asm
.hidden __syscall_cp_asm
.type   __syscall_cp_asm,@function
__syscall_cp_asm:
	stp x29, x30, [sp, #-16]!
	mov x29, sp
__cp_begin:
	ldr w8, [x0]
	cbnz w8, __cp_cancel
	mov x0, x1               /* nr */
	mov x1, x2               /* u */
	mov x2, x3               /* v */
	mov x3, x4               /* w */
	mov x4, x5               /* x */
	mov x5, x6               /* y */
	mov x6, x7               /* z */
	bl __cubit_syscall
__cp_end:
	ldp x29, x30, [sp], #16
	ret
__cp_cancel:
	ldp x29, x30, [sp], #16
	b __cancel
.size __syscall_cp_asm,.-__syscall_cp_asm
.section .note.GNU-stack,"",%progbits
