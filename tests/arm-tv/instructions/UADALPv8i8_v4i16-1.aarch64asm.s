	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uadalp v0.4h, v1.8b
	ret
	.size	f, .-f
