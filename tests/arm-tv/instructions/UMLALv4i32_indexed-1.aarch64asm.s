	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umlal2 v0.2d, v1.4s, v2.s[1]
	ret
	.size	f, .-f
