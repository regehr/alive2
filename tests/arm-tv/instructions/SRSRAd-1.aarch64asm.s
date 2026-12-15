	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov d0, x0
	fmov d1, x1
	srsra d0, d1, #64
	fmov x0, d0
	ret
	.size	f, .-f
