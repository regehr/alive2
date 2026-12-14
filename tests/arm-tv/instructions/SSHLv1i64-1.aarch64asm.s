	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sshl d0, d0, d1
	ret
	.size	f, .-f
