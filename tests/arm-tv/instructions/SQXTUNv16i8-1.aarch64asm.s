	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqxtun2 v0.16b, v1.8h
	ret
	.size	f, .-f
