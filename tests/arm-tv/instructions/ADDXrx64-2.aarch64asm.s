	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	add	x0, x0, x1, uxtx #3
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
