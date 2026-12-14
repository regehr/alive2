	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	rsubhn2 v0.16b, v1.8h, v2.8h
	ret
	.size	f, .-f
