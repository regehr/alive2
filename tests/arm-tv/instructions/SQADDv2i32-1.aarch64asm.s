	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqadd v0.2s, v0.2s, v1.2s
	ret
	.size	f, .-f
