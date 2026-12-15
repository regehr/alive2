	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	x0, v0.d[1]
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
