	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqxtn v0.2s, v0.2d
	ret
	.size	f, .-f
