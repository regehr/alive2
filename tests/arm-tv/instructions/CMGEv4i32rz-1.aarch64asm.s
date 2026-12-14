	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	cmge v0.4s, v0.4s, #0
	ret
	.size	f, .-f
