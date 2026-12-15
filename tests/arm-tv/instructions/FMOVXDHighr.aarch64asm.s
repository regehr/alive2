	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fmov	v0.d[1], x0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
