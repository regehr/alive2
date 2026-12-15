	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqshrn v0.4h, v0.4s, #5
	ret
	.size	f, .-f
