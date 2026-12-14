	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtzs s0, s0, #5
	fmov w0, s0
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
