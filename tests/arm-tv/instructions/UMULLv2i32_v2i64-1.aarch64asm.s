	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umull v0.2d, v0.2s, v1.2s
	ret
	.size	f, .-f
