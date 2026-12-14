	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	clz v0.2s, v0.2s
	ret
	.size	f, .-f
