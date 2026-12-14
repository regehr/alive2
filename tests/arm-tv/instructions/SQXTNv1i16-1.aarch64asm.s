	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqxtn	h0, s1
	ret
	.size	f, .-f
