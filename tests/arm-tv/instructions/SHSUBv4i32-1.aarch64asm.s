	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	shsub v0.4s, v0.4s, v1.4s
	ret
	.size	f, .-f
