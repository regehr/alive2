	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmge v0.16b, v0.16b, #0
	ret
	.size	f, .-f
