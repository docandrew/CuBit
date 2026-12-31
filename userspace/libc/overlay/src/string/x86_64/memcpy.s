# CuBit fast x86-64 baseline SSE2 memcpy (replaces musl rep movsq).
# Overlap-safe for dst <= src (also serves as __memcpy_fwd for memmove).
.section .note.GNU-stack,"",@progbits
.text
.global memcpy
.global __memcpy_fwd
.hidden __memcpy_fwd
.type memcpy,@function
.type __memcpy_fwd,@function
.p2align 4
memcpy:
__memcpy_fwd:
	mov %rdi, %rax
	cmp $16, %rdx
	jbe .L_le16
	cmp $32, %rdx
	jbe .L_17_32
	cmp $64, %rdx
	jbe .L_33_64
	cmp $128, %rdx
	jbe .L_65_128

	# > 128 bytes: load head 16 bytes (xmm0) and tail 64 bytes (xmm4..xmm7)
	# before any store so dst < src overlaps can never clobber either end.
	movdqu (%rsi), %xmm0
	movdqu -64(%rsi, %rdx), %xmm4
	movdqu -48(%rsi, %rdx), %xmm5
	movdqu -32(%rsi, %rdx), %xmm6
	movdqu -16(%rsi, %rdx), %xmm7

	lea 16(%rdi), %r8
	and $-16, %r8
	mov %r8, %rcx
	sub %rdi, %rcx              # delta in 1..16
	lea (%rsi, %rcx), %r9       # src_cur = src + delta
	mov %rdx, %r10
	sub %rcx, %r10              # rem = n - delta (>= 113)
	sub $64, %r10               # loop while rem >= 64
.p2align 4
.L_loop64:
	movdqu (%r9), %xmm1
	movdqu 16(%r9), %xmm2
	movdqu 32(%r9), %xmm3
	movdqu 48(%r9), %xmm8
	movdqa %xmm1, (%r8)
	movdqa %xmm2, 16(%r8)
	movdqa %xmm3, 32(%r8)
	movdqa %xmm8, 48(%r8)
	add $64, %r9
	add $64, %r8
	sub $64, %r10
	jae .L_loop64

	movdqu %xmm4, -64(%rax, %rdx)
	movdqu %xmm5, -48(%rax, %rdx)
	movdqu %xmm6, -32(%rax, %rdx)
	movdqu %xmm7, -16(%rax, %rdx)
	movdqu %xmm0, (%rax)
	ret

.p2align 4
.L_le16:
	cmp $8, %rdx
	jae .L_8_16
	cmp $4, %rdx
	jae .L_4_7
	cmp $2, %rdx
	jae .L_2_3
	test %rdx, %rdx
	jz .L_ret
	movzbl (%rsi), %ecx
	mov %cl, (%rdi)
.L_ret:
	ret
.L_8_16:
	mov (%rsi), %rcx
	mov -8(%rsi, %rdx), %r8
	mov %rcx, (%rdi)
	mov %r8, -8(%rdi, %rdx)
	ret
.L_4_7:
	mov (%rsi), %ecx
	mov -4(%rsi, %rdx), %r8d
	mov %ecx, (%rdi)
	mov %r8d, -4(%rdi, %rdx)
	ret
.L_2_3:
	movzwl (%rsi), %ecx
	movzwl -2(%rsi, %rdx), %r8d
	mov %cx, (%rdi)
	mov %r8w, -2(%rdi, %rdx)
	ret

.p2align 4
.L_17_32:
	movdqu (%rsi), %xmm0
	movdqu -16(%rsi, %rdx), %xmm1
	movdqu %xmm0, (%rdi)
	movdqu %xmm1, -16(%rdi, %rdx)
	ret

.p2align 4
.L_33_64:
	movdqu (%rsi), %xmm0
	movdqu 16(%rsi), %xmm1
	movdqu -32(%rsi, %rdx), %xmm2
	movdqu -16(%rsi, %rdx), %xmm3
	movdqu %xmm0, (%rdi)
	movdqu %xmm1, 16(%rdi)
	movdqu %xmm2, -32(%rdi, %rdx)
	movdqu %xmm3, -16(%rdi, %rdx)
	ret

.p2align 4
.L_65_128:
	movdqu (%rsi), %xmm0
	movdqu 16(%rsi), %xmm1
	movdqu 32(%rsi), %xmm2
	movdqu 48(%rsi), %xmm3
	movdqu -64(%rsi, %rdx), %xmm4
	movdqu -48(%rsi, %rdx), %xmm5
	movdqu -32(%rsi, %rdx), %xmm6
	movdqu -16(%rsi, %rdx), %xmm7
	movdqu %xmm0, (%rdi)
	movdqu %xmm1, 16(%rdi)
	movdqu %xmm2, 32(%rdi)
	movdqu %xmm3, 48(%rdi)
	movdqu %xmm4, -64(%rdi, %rdx)
	movdqu %xmm5, -48(%rdi, %rdx)
	movdqu %xmm6, -32(%rdi, %rdx)
	movdqu %xmm7, -16(%rdi, %rdx)
	ret
