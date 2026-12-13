	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umlal v0.2d, v1.2s, v2.s[1]
	ret
	.size	f, .-f
