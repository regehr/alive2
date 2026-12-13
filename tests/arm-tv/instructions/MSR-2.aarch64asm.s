	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	msr	fpcr, x0
	ret
	.size	f, .-f
