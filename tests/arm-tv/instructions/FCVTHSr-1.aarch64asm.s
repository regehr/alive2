	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvt	h0, s0
	ret
	.size	f, .-f
