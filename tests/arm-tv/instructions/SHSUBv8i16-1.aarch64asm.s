	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	shsub v0.8h, v0.8h, v1.8h
	ret
	.size	f, .-f
