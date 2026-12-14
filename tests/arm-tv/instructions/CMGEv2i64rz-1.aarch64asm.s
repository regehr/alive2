	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmge v0.2d, v0.2d, #0
	ret
	.size	f, .-f
