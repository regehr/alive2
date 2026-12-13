	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	stp x29, x30, [sp, #-16]!
	mov x29, x0
	add w0, w29, #1
	ldp x29, x30, [sp], #16
	ret
	.size	f, .-f
