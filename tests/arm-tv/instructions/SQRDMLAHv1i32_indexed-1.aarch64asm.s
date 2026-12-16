	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	sqrdmlah	s0, s1, v2.s[1]
	ret
	.size	f, .-f
