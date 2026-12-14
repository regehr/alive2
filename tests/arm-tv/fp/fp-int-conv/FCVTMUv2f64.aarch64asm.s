	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtmu v0.2d, v0.2d
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
