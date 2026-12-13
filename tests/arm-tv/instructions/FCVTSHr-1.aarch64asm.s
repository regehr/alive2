	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvt	s0, h0
	ret
	.size	f, .-f
