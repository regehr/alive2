	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umlal2 v0.8h, v1.16b, v2.16b
	ret
	.size	f, .-f
