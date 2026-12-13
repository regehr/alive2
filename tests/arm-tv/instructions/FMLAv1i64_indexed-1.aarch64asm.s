	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	d2, #2.0
	fmla	d0, d1, v2.d[0]
	ret
	.size	f, .-f
