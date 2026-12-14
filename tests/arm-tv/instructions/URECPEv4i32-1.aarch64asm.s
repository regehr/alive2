	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	urecpe v0.4s, v0.4s
	ret
	.size	f, .-f
