	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	rsubhn2 v0.8h, v1.4s, v2.4s
	ret
	.size	f, .-f
