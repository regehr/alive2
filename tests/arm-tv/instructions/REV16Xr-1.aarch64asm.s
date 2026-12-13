	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	rev16	x0, x0
	ret
	.size	f, .-f
