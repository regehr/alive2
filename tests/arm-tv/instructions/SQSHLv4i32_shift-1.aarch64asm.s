	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqshl v0.4s, v0.4s, #3
	ret
	.size	f, .-f
