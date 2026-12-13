	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	and w0, w0, w1, ror #3
	ret
	.size	f, .-f
