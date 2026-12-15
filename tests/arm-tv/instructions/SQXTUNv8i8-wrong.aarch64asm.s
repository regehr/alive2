	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqxtun v0.8b, v0.8h
	ret
	.size	f, .-f
