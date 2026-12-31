# CuBit fast x86-64 baseline SSE2 memset (replaces musl rep stosq).
.section .note.GNU-stack,"",@progbits
.text
.global memset
.type memset,@function
.p2align 4
memset:
	mov %rdi, %rax
	movzbl %sil, %ecx
	mov $0x0101010101010101, %r8
	imul %r8, %rcx

	cmp $16, %rdx
	jbe .L_le16

	movq %rcx, %xmm0
	punpcklqdq %xmm0, %xmm0

	cmp $32, %rdx
	jbe .L_17_32
	cmp $64, %rdx
	jbe .L_33_64
	cmp $128, %rdx
	jbe .L_65_128

	# > 128 bytes: write head 16 bytes, align to 16, loop 64 bytes/iter.
	movdqu %xmm0, (%rdi)
	lea 16(%rdi), %r8
	and $-16, %r8
	lea -64(%rdi, %rdx), %r9    # last_64 = dst + n - 64 (> r8)
.p2align 4
.L_loop64:
	movdqa %xmm0, (%r8)
	movdqa %xmm0, 16(%r8)
	movdqa %xmm0, 32(%r8)
	movdqa %xmm0, 48(%r8)
	add $64, %r8
	cmp %r9, %r8
	jb .L_loop64

	movdqu %xmm0, (%r9)
	movdqu %xmm0, 16(%r9)
	movdqu %xmm0, 32(%r9)
	movdqu %xmm0, 48(%r9)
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
	mov %cl, (%rdi)
.L_ret:
	ret
.L_8_16:
	mov %rcx, (%rdi)
	mov %rcx, -8(%rdi, %rdx)
	ret
.L_4_7:
	mov %ecx, (%rdi)
	mov %ecx, -4(%rdi, %rdx)
	ret
.L_2_3:
	mov %cx, (%rdi)
	mov %cx, -2(%rdi, %rdx)
	ret

.p2align 4
.L_17_32:
	movdqu %xmm0, (%rdi)
	movdqu %xmm0, -16(%rdi, %rdx)
	ret

.p2align 4
.L_33_64:
	movdqu %xmm0, (%rdi)
	movdqu %xmm0, 16(%rdi)
	movdqu %xmm0, -32(%rdi, %rdx)
	movdqu %xmm0, -16(%rdi, %rdx)
	ret

.p2align 4
.L_65_128:
	movdqu %xmm0, (%rdi)
	movdqu %xmm0, 16(%rdi)
	movdqu %xmm0, 32(%rdi)
	movdqu %xmm0, 48(%rdi)
	movdqu %xmm0, -64(%rdi, %rdx)
	movdqu %xmm0, -48(%rdi, %rdx)
	movdqu %xmm0, -32(%rdi, %rdx)
	movdqu %xmm0, -16(%rdi, %rdx)
	ret
