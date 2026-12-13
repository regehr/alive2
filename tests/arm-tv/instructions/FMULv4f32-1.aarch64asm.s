	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	v1.4s, #1.0
	fmul	v0.4s, v0.4s, v1.4s
	ret
	.size	f, .-f
