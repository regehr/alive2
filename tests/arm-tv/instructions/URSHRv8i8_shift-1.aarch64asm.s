	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	urshr v0.8b, v0.8b, #3
	ret
	.size	f, .-f
