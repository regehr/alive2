	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmaxnm	s0, s0, s1
	ret
	.size	f, .-f
