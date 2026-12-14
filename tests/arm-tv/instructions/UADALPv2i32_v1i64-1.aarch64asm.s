	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uadalp v0.1d, v1.2s
	ret
	.size	f, .-f
