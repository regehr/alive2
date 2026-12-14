	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	shsub v0.8b, v0.8b, v1.8b
	ret
	.size	f, .-f
