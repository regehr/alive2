	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	uabal v0.4s, v1.4h, v2.4h
	ret
	.size	f, .-f
