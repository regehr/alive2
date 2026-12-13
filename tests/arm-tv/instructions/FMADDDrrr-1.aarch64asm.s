	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov d2, #2.0
	fmadd d0, d0, d2, d1
	ret
	.size	f, .-f
