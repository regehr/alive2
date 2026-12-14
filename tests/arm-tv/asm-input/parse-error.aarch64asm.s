	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	frobnicate	x0
	ret
	.size	f, .-f
