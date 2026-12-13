	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mrs	x0, fpcr
	ret
	.size	f, .-f
