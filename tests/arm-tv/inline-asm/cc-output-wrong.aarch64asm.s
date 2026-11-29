	.text
	.globl	f
	.p2align	2
	.type	f,@function
f:
	//APP
	cmp	x0, x1
	//NO_APP
	cset	w0, lo
	ret
.Lfunc_end0:
	.size	f, .Lfunc_end0-f
