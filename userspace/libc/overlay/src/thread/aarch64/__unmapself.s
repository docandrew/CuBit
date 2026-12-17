/* musl supplies the exact owned stack/TLS mapping in x0/x1 after
 * unlinking the detached thread. Release it, then exit without touching
 * either stack or TLS. Both syscalls run on the kernel stack; ERET does
 * not dereference user SP_EL0. The clear-tid word is musl's process-global
 * thread-list lock, outside the released mapping (see clone.s).
 * If release is refused, still exit so the thread-list lock is cleared;
 * retained memory is then reclaimed with the process.
 * First, while the stack and TLS are still this thread's, CuAlloc's thread
 * exit (cualloc_thread_exit: the thread's heap is left for adoption) and
 * the user runtime's (__cubit_secondary_stack_release, weak: only in
 * programs whose Ada uses the secondary stack, which gives back its
 * secondary stack). Signals are blocked; the calls preserve the mapping
 * in x0/x1.
 */
.text
.global __unmapself
.hidden __unmapself
.type   __unmapself,@function
.weak __cubit_secondary_stack_release
__unmapself:
	stp x0, x1, [sp, #-16]!
	bl cualloc_thread_exit
	ldr x8, 2f
	cbz x8, 1f
	blr x8
1:	ldp x0, x1, [sp], #16
	mov x8, #13              /* RELEASE_OWNED_REGION(base, bytes) */
	svc #0
	mov x8, #10              /* THREAD_EXIT */
	svc #0
	brk #0
	.balign 8
2:	.quad __cubit_secondary_stack_release
.size __unmapself,.-__unmapself
.section .note.GNU-stack,"",%progbits
