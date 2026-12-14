	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uabdl2 v0.2d, v0.4s, v1.4s
	ret
	.size	f, .-f
