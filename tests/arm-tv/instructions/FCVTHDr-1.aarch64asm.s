	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvt	h0, d0
	ret
	.size	f, .-f
