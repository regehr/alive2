	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	smaxv b0, v0.8b
	umov w0, v0.b[0]
	ret
	.size	f, .-f
