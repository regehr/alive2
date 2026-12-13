	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqsub v0.4h, v0.4h, v1.4h
	ret
	.size	f, .-f
