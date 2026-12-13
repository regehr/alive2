	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umlal v0.4s, v1.4h, v2.h[1]
	ret
	.size	f, .-f
