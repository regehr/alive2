	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uqshrn v0.8b, v0.8h, #3
	ret
	.size	f, .-f
