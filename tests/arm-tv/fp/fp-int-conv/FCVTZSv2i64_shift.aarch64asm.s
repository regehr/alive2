	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	fcvtzs v0.2d, v0.2d, #61
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
