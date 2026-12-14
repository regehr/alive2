	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	rsubhn v0.4h, v0.4s, v1.4s
	ret
	.size	f, .-f
