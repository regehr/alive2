	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	abs v0.4h, v0.4h
	ret
	.size	f, .-f
