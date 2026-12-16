	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	udot	v0.2s, v1.8b, v2.4b[3]
	ret
	.size	f, .-f
