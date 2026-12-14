	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	ld1 { v0.b }[3], [x0], #1
	ret
	.size	f, .-f
