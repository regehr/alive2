	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	s2, #3.0
	fmla	s0, s1, v2.s[0]
	ret
	.size	f, .-f
