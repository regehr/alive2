	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sshr v0.16b, v0.16b, #8
	ret
	.size	f, .-f
