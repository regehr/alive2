	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uabal v0.2d, v1.2s, v2.2s
	ret
	.size	f, .-f
