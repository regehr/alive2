	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	usra v0.8b, v1.8b, #3
	ret
	.size	f, .-f
