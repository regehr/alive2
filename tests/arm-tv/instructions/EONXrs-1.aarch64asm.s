	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	eon	x0, x0, x1
	ret
	.size	f, .-f
