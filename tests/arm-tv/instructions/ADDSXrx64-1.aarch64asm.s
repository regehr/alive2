	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	adds	x8, x0, x1, sxtx #1
	cset	w0, eq
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
