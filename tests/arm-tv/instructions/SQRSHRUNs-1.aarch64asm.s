	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov d0, x0
	sqrshrun s0, d0, #7
	fmov w0, s0
	ret
	.size	f, .-f
