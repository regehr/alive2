	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	subs	x8, x0, x1, uxtx #3
	cset	w0, le
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
