	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov s0, w0
	sqshlu b0, b0, #2
	fmov w0, s0
	ret
	.size	f, .-f
