	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov d0, x0
	mov x1, #0xfe
	fmov d1, x1
	urshl d0, d0, d1
	fmov x0, d0
	ret
	.size	f, .-f
