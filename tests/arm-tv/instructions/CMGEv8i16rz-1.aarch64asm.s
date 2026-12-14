	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmge v0.8h, v0.8h, #0
	ret
	.size	f, .-f
