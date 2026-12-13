	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	d1, #2.0
	fnmsub	d0, d0, d1, d2
	ret
	.size	f, .-f
