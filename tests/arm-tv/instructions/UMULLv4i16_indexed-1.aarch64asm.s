	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	umull v0.4s, v0.4h, v1.h[1]
	ret
	.size	f, .-f
