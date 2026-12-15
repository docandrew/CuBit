/* CuBit: __clone(func, stack, flags, arg, ptid, tls, ctid) over
 * THREAD_CREATE (9): entry, stack, argument, TPIDR_EL0 base, and the word
 * the kernel clears and futex-wakes at thread exit (CLONE_CHILD_CLEARTID).
 * The new thread starts at 1: with func and arg on its stack. Only the
 * thread-creation form musl's pthread_create uses is supported: flags are
 * implied (shared address space, TLS, parent/child tid words). */
.text
.global __clone
.hidden __clone
.type   __clone,@function
__clone:
	stp x19, x20, [sp, #-16]!
	mov x19, x4              /* ptid, kept across the syscall */
	and x1, x1, #-16
	sub x1, x1, #32
	str x0, [x1, #0]         /* func */
	str x3, [x1, #8]         /* arg */
	str xzr, [x1, #16]       /* parent has not published the tid yet */
	str xzr, [x1, #24]
	mov x20, x1              /* startup frame survives syscall */
	adr x0, 1f               /* entry */
	                         /* x1: the new thread's stack pointer */
	mov x2, #0               /* argument: unused, 1: pops its own */
	mov x3, x5               /* TPIDR_EL0 base */
	mov x4, x6               /* exit word */
	mov x8, #9               /* THREAD_CREATE */
	svc #0
	cmn x0, #1
	b.eq 2f
	cbz x19, 3f
	str w0, [x19]            /* CLONE_PARENT_SETTID */
3:	/* Linux CLONE_PARENT_SETTID publishes the id before the child can
	 * execute. CuBit creates a runnable child, so hold it at 1: until
	 * the parent has stored the id. Otherwise an immediate-return worker
	 * can enter musl's thread-list lock with tid zero. Store-release
	 * publishes ptid before this release flag. */
	mov x8, #1
	add x9, x20, #16
	stlr x8, [x9]
	ldp x19, x20, [sp], #16
	ret
2:	mov x0, #-11             /* -EAGAIN */
	ldp x19, x20, [sp], #16
	ret

1:	add x9, sp, #16
10:	ldar x8, [x9]
	cbnz x8, 4f
	yield
	b 10b
4:	mov x29, #0
	ldp x9, x0, [sp], #16    /* func, arg */
	add sp, sp, #16          /* discard publication flag and padding */
	blr x9
	uxtw x0, w0
	mov x8, #10              /* THREAD_EXIT */
	svc #0
	brk #0
.size __clone,.-__clone
.section .note.GNU-stack,"",%progbits
