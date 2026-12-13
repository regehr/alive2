	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov s2, #3.0
	fmadd s0, s0, s2, s1
	ret
	.size	f, .-f
