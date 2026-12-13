	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov d0, x0
	fmov d1, x1
	sqadd d0, d0, d1
	fmov x0, d0
	ret
	.size	f, .-f
