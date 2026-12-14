	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	st1 { v0.b }[5], [x0], #1
	ret
	.size	f, .-f
