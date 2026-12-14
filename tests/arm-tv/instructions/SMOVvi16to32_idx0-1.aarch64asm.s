	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	smov w0, v0.h[0]
	ret
	.size	f, .-f
