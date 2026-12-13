	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uminv h0, v0.4h
	umov w0, v0.h[0]
	ret
	.size	f, .-f
