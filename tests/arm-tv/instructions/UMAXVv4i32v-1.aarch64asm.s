	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umaxv s0, v0.4s
	fmov w0, s0
	ret
	.size	f, .-f
