	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	clz v0.8b, v0.8b
	ret
	.size	f, .-f
