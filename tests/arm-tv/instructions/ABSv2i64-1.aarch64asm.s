	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	abs v0.2d, v0.2d
	ret
	.size	f, .-f
