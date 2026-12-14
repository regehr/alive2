	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	mvni v2.4s, #2
	smlal2 v0.2d, v1.4s, v2.4s
	ret
	.size	f, .-f
