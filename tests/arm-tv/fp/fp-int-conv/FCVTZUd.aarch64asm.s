	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtzu d0, d0, #40
	fmov x0, d0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
