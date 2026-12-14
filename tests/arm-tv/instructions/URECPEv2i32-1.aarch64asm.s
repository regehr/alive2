	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	urecpe v0.2s, v0.2s
	ret
	.size	f, .-f
