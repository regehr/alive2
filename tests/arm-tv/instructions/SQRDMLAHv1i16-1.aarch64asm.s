	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqrdmlah	h0, h1, h2
	ret
	.size	f, .-f
