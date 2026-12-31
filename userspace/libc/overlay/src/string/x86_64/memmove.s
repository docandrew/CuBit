# CuBit fast x86-64 baseline SSE2 memmove (replaces musl std; rep movsb; cld).
.section .note.GNU-stack,"",@progbits
.text
.global memmove
.type memmove,@function
.p2align 4
memmove:
	mov %rdi, %rax
	sub %rsi, %rax
	cmp %rdx, %rax
.hidden __memcpy_fwd
	jae __memcpy_fwd

	# Strict backwards overlap: src < dst < src + n.
	mov %rdi, %rax
	cmp $128, %rdx
	jbe __memcpy_fwd            # <= 128 loads all sources before any store

	# > 128 bytes backwards: save tail 16 bytes (xmm0) and head 64 bytes
	# (xmm4..xmm7) before any store, then copy downward in aligned 64-byte chunks.
	movdqu -16(%rsi, %rdx), %xmm0
	movdqu (%rsi), %xmm4
	movdqu 16(%rsi), %xmm5
	movdqu 32(%rsi), %xmm6
	movdqu 48(%rsi), %xmm7

	lea -1(%rdi, %rdx), %r8
	and $-16, %r8               # aligned dst_end in [dst+n-16, dst+n-1]
	lea (%rdi, %rdx), %rcx
	sub %r8, %rcx               # delta in 1..16
	lea (%rsi, %rdx), %r9
	sub %rcx, %r9               # src_end = src + n - delta
	mov %rdx, %r10
	sub %rcx, %r10              # rem = n - delta (>= 113)
	sub $64, %r10
.p2align 4
.L_bwd_loop64:
	sub $64, %r9
	sub $64, %r8
	movdqu 48(%r9), %xmm1
	movdqu 32(%r9), %xmm2
	movdqu 16(%r9), %xmm3
	movdqu (%r9), %xmm8
	movdqa %xmm1, 48(%r8)
	movdqa %xmm2, 32(%r8)
	movdqa %xmm3, 16(%r8)
	movdqa %xmm8, (%r8)
	sub $64, %r10
	jae .L_bwd_loop64

	movdqu %xmm4, (%rax)
	movdqu %xmm5, 16(%rax)
	movdqu %xmm6, 32(%rax)
	movdqu %xmm7, 48(%rax)
	movdqu %xmm0, -16(%rax, %rdx)
	ret
