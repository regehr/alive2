	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sabdl2 v0.4s, v0.8h, v1.8h
	ret
	.size	f, .-f
