	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov s0, w0
	fmov s1, w1
	sqsub s0, s0, s1
	fmov w0, s0
	ret
	.size	f, .-f
