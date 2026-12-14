	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uabdl2 v0.8h, v0.16b, v1.16b
	ret
	.size	f, .-f
