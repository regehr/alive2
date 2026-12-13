	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uaba v0.8b, v1.8b, v2.8b
	ret
	.size	f, .-f
