	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sabal v0.8h, v1.8b, v2.8b
	ret
	.size	f, .-f
