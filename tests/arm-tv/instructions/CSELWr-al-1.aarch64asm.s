	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	csel w0, w1, w2, al
	ret
	.size	f, .-f
