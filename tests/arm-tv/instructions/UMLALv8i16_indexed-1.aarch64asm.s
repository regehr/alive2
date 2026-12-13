	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umlal2 v0.4s, v1.8h, v2.h[1]
	ret
	.size	f, .-f
