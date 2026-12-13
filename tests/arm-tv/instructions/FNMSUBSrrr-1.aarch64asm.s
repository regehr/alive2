	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	s1, #3.0
	fnmsub	s0, s0, s1, s2
	ret
	.size	f, .-f
