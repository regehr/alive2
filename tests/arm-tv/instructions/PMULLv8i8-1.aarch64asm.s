	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	pmull v0.8h, v0.8b, v1.8b
	ret
	.size	f, .-f
