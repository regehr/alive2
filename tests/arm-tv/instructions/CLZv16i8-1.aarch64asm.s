	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	clz v0.16b, v0.16b
	ret
	.size	f, .-f
